"""HTTP and browser fetchers for team-site scraping."""

from __future__ import annotations

import asyncio
import logging
import random
import threading
import time
from typing import Any, Dict, Optional, Tuple
from urllib.parse import urlparse

import requests

from ncaa_soccer.config import DEFAULT_USER_AGENT

try:
    import cloudscraper
except ImportError:  # pragma: no cover - optional dependency
    cloudscraper = None

logger = logging.getLogger(__name__)

ROSTER_WAIT_SELECTOR = (
    "li.sidearm-roster-player, li.roster-list-item, li.player-list-item, "
    ".roster-card-item, .roster-card, .s-person-card, table.sidearm-table, "
    ".roster-table-cell-name, table[data-sortby], .roster-view"
)
PROFILE_WAIT_SELECTOR = (
    ".sidearm-roster-player-bio, table.sidearm-table, "
    ".sidearm-roster-player-field-label, "
    '[data-test-id="roster-bio-player-fields-component__ranked-field-label-value"]'
)


class RequestsFetcher:
    """Fetch pages with requests/cloudscraper (no JavaScript rendering)."""

    def __init__(self, session: Optional[requests.Session] = None):
        if session:
            self.session = session
            self._cloud = False
        elif cloudscraper is not None:
            self.session = cloudscraper.create_scraper()
            self._cloud = True
            logger.debug("Using cloudscraper for team-site requests")
        else:
            self.session = requests.Session()
            self._cloud = False
        self.headers = {
            "User-Agent": DEFAULT_USER_AGENT,
            "Accept": "text/html,application/xhtml+xml,application/xml;q=0.9,image/avif,image/webp,image/apng,*/*;q=0.8",
            "Accept-Language": "en-US,en;q=0.9",
            "DNT": "1",
            "Connection": "keep-alive",
            "Upgrade-Insecure-Requests": "1",
        }

    def _request_headers(self, referer: Optional[str]) -> Optional[Dict[str, str]]:
        headers = {} if self._cloud else self.headers.copy()
        if referer:
            headers["Referer"] = referer
            headers["Origin"] = referer
        return headers or None

    def warm(self, domain_base: str) -> None:
        try:
            self.session.get(domain_base, headers=self._request_headers(None),
                             timeout=10, allow_redirects=True)
            time.sleep(0.5)
        except requests.RequestException as exc:
            logger.debug("RequestsFetcher warm-up failed for %s: %s", domain_base, exc)

    def fetch(self, url: str, referer: Optional[str] = None,
              wait_selector: Optional[str] = None, wait_ms: Optional[int] = None,
              timeout: int = 30) -> Tuple[int, Optional[bytes]]:
        try:
            response = self.session.get(
                url,
                headers=self._request_headers(referer),
                timeout=timeout,
                allow_redirects=True,
            )
            return response.status_code, response.content
        except requests.RequestException as exc:
            logger.debug("Request failed for %s: %s", url, exc)
            return 0, None

    def fetch_many(self, items, wait_selector=None, wait_ms=None, concurrency=None):
        results = []
        for item in items:
            url, referer = item if isinstance(item, tuple) else (item, None)
            results.append(self.fetch(url, referer=referer))
        return results

    def close(self) -> None:
        try:
            self.session.close()
        except Exception:
            pass


class BrowserFetcher:
    """Render pages in a shared headless Chromium via Playwright.

    One browser and context are launched on a dedicated asyncio loop in a
    background thread. Pages are fetched concurrently, bounded globally and
    per host. Images, fonts and media are blocked.
    """

    def __init__(self, headless: bool = True, block_assets: bool = True,
                 min_delay: float = 0.3, max_delay: float = 0.8, retries: int = 2,
                 nav_timeout_ms: int = 30000, content_wait_ms: int = 2500,
                 max_concurrency: int = 6, max_per_host: int = 3,
                 executable_path: Optional[str] = None):
        self.min_delay = min_delay
        self.max_delay = max_delay
        self.retries = retries
        self.nav_timeout_ms = nav_timeout_ms
        self.content_wait_ms = content_wait_ms
        self.max_concurrency = max(1, max_concurrency)
        self.max_per_host = max(1, max_per_host)
        self.pages_fetched = 0
        self._host_sems: Dict[str, asyncio.Semaphore] = {}

        self._loop = asyncio.new_event_loop()
        self._thread = threading.Thread(target=self._run_loop, daemon=True)
        self._thread.start()
        self._run(self._async_init(headless, block_assets, executable_path))

    def _run_loop(self) -> None:
        asyncio.set_event_loop(self._loop)
        self._loop.run_forever()

    def _run(self, coro):
        return asyncio.run_coroutine_threadsafe(coro, self._loop).result()

    async def _async_init(self, headless, block_assets, executable_path) -> None:
        from playwright.async_api import async_playwright, TimeoutError as PWTimeout

        self._PWTimeout = PWTimeout
        self._pw = await async_playwright().start()
        launch_kwargs: Dict[str, Any] = {"headless": headless}
        if executable_path:
            launch_kwargs["executable_path"] = executable_path
        try:
            self._browser = await self._pw.chromium.launch(**launch_kwargs)
        except BaseException:
            await self._pw.stop()
            raise
        self._context = await self._browser.new_context(
            user_agent=DEFAULT_USER_AGENT,
            viewport={"width": 1366, "height": 900},
        )
        if block_assets:
            await self._context.route("**/*", self._route)

    @staticmethod
    async def _route(route):
        if route.request.resource_type in ("image", "media", "font"):
            await route.abort()
        else:
            await route.continue_()

    def _host_sem(self, url: str) -> asyncio.Semaphore:
        host = urlparse(url).netloc
        sem = self._host_sems.get(host)
        if sem is None:
            sem = asyncio.Semaphore(self.max_per_host)
            self._host_sems[host] = sem
        return sem

    async def _fetch_one(self, sem, url, referer, wait_selector, wait_ms):
        host_sem = self._host_sem(url)
        async with sem, host_sem:
            if self.max_delay > 0:
                await asyncio.sleep(random.uniform(self.min_delay, self.max_delay))
            last_err = None
            for attempt in range(self.retries + 1):
                page = await self._context.new_page()
                try:
                    extra = {"referer": referer} if referer else {}
                    response = await page.goto(url, wait_until="domcontentloaded",
                                               timeout=self.nav_timeout_ms, **extra)
                    status = response.status if response else 200
                    if wait_selector:
                        try:
                            await page.wait_for_selector(wait_selector, timeout=wait_ms)
                        except self._PWTimeout:
                            pass
                    html = await page.content()
                    self.pages_fetched += 1
                    return status, html
                except Exception as exc:
                    last_err = exc
                    logger.warning(
                        "Browser fetch error (%s/%s) for %s: %s",
                        attempt + 1, self.retries + 1, url, exc,
                    )
                finally:
                    await page.close()
                if attempt < self.retries:
                    await asyncio.sleep(2 ** attempt)
            logger.error("Browser fetch failed for %s: %s", url, last_err)
            return 0, None

    async def _fetch_many(self, items, wait_selector, wait_ms, concurrency):
        sem = asyncio.Semaphore(concurrency)
        tasks = [
            self._fetch_one(sem, url, referer, wait_selector, wait_ms)
            for (url, referer) in items
        ]
        return await asyncio.gather(*tasks)

    def fetch_many(self, items, wait_selector: Optional[str] = None,
                   wait_ms: Optional[int] = None, concurrency: Optional[int] = None):
        norm = [(i if isinstance(i, tuple) else (i, None)) for i in items]
        if not norm:
            return []
        wait_ms = self.content_wait_ms if wait_ms is None else wait_ms
        concurrency = self.max_concurrency if concurrency is None else max(1, concurrency)
        return self._run(self._fetch_many(norm, wait_selector, wait_ms, concurrency))

    def fetch(self, url: str, referer: Optional[str] = None,
              wait_selector: Optional[str] = ROSTER_WAIT_SELECTOR,
              wait_ms: Optional[int] = None) -> Tuple[int, Optional[str]]:
        return self.fetch_many([(url, referer)], wait_selector=wait_selector,
                               wait_ms=wait_ms, concurrency=1)[0]

    def warm(self, domain_base: str) -> None:
        return

    async def _async_close(self) -> None:
        await self._context.close()
        await self._browser.close()
        await self._pw.stop()

    def close(self) -> None:
        try:
            self._run(self._async_close())
        except Exception:
            pass
        try:
            self._loop.call_soon_threadsafe(self._loop.stop)
            self._thread.join(timeout=5)
        except Exception:
            pass


def build_fetcher(mode: str = "auto", **browser_kwargs):
    """Build a fetcher for ``requests``, ``browser``, or ``auto`` mode."""
    if mode == "requests":
        return RequestsFetcher()
    if mode in ("auto", "browser"):
        try:
            return BrowserFetcher(**browser_kwargs)
        except Exception as exc:
            if mode == "browser":
                raise
            logger.warning("Browser unavailable (%s); falling back to requests", exc)
            return RequestsFetcher()
    logger.warning("Unknown fetch mode %r; using auto", mode)
    return build_fetcher("auto", **browser_kwargs)


def browser_fetch(browser, wait_ms: int = 10000):
    """Adapt a browser fetcher to the ``(status, text, url)`` verify interface."""
    def fetch(url):
        status, html = browser.fetch(
            url, wait_selector=ROSTER_WAIT_SELECTOR, wait_ms=wait_ms
        )
        return status, html or "", url

    return fetch
