// --- Offline PWA Cache Patch for Shinylive (v3: Instant Core + External Assets) ---
const OFFLINE_CACHE = "ltat-offline-v3";

const CORE_SHELL = [
  "./",
  "./index.html",
  "./manifest.json",
  "./app.json",
  "./icon-192.png",
  "./icon-512.png",
];

const CACHE_FIRST_HOSTS = new Set([
  "repo.r-wasm.org",
  "webr.r-wasm.org",
  "cdn.jsdelivr.net",
  "cdnjs.cloudflare.com",
  "cdn.sheetjs.com",
  "unpkg.com",
]);

let precacheInFlight = null;
let precacheComplete = false;

async function warmOfflineCache() {
  try {
    const cache = await caches.open(OFFLINE_CACHE);
    const res = await fetch("./precache-manifest.json", { cache: "no-store" });
    if (!res.ok) return;
    const urls = await res.json();

    let allOk = true;
    const BATCH_SIZE = 4;
    for (let i = 0; i < urls.length; i += BATCH_SIZE) {
      const batch = urls.slice(i, i + BATCH_SIZE);
      const results = await Promise.allSettled(
        batch.map(async (url) => {
          const existing = await cache.match(url, { ignoreSearch: true });
          if (existing) return;
          const fileRes = await fetch(url);
          if (fileRes && fileRes.status === 200 && !fileRes.redirected) {
            await cache.put(url, fileRes);
          } else {
            allOk = false;
          }
        })
      );
      if (results.some((r) => r.status === "rejected")) {
        allOk = false;
      }
    }

    if (allOk) {
      precacheComplete = true;
      console.info(`[LTAT PWA] Offline cache ready (${urls.length} static files cached).`);
    }
  } catch (err) {
    console.warn("[LTAT PWA] Background precache interrupted, will retry online:", err);
  } finally {
    precacheInFlight = null;
  }
}

function triggerBackgroundPrecache() {
  if (!precacheComplete && !precacheInFlight) {
    precacheInFlight = warmOfflineCache();
  }
  return precacheInFlight || Promise.resolve();
}

// Cache only the tiny core shell (~30 KB) so install finishes in milliseconds
self.addEventListener("install", (event) => {
  self.skipWaiting();
  event.waitUntil(
    caches.open(OFFLINE_CACHE).then((cache) =>
      Promise.allSettled(
        CORE_SHELL.map(async (url) => {
          const res = await fetch(url, { cache: "reload" });
          if (res && res.status === 200 && !res.redirected) {
            await cache.put(url, res);
          }
        })
      )
    )
  );
});

// Claim open tabs immediately, remove older cache versions, and start background precache
self.addEventListener("activate", (event) => {
  event.waitUntil(
    (async () => {
      await self.clients.claim();
      const keys = await caches.keys();
      await Promise.all(
        keys
          .filter((key) => key.startsWith("ltat-offline-") && key !== OFFLINE_CACHE)
          .map((key) => caches.delete(key))
      );
      triggerBackgroundPrecache();
    })()
  );
});

self.addEventListener("fetch", (event) => {
  if (event.request.method !== "GET") return;
  if (event.request.headers.has("range")) return;

  // Guard against Chromium DevTools quirk (only-if-cached + non-same-origin)
  if (event.request.cache === "only-if-cached" && event.request.mode !== "same-origin") {
    return;
  }

  const url = new URL(event.request.url);

  // Leave Shinylive virtual app routes and SW update checks untouched
  if (url.pathname.includes("/app_") || url.pathname.endsWith("/shinylive-sw.js")) {
    return;
  }

  const isSameOrigin = url.origin === self.location.origin;
  const isExternalAsset =
    !isSameOrigin &&
    (CACHE_FIRST_HOSTS.has(url.hostname) ||
      event.request.destination === "script" ||
      event.request.destination === "style" ||
      event.request.destination === "font");

  if (!isSameOrigin && !isExternalAsset) return;

  // Keep the worker alive until background precaching finishes
  if (isSameOrigin && !precacheComplete) {
    event.waitUntil(triggerBackgroundPrecache());
  }

  let claimed = false;
  const responsePromise = (async () => {
    await Promise.resolve();
    if (!claimed) return;

    const cache = await caches.open(OFFLINE_CACHE);

    // Cache-first for R-WASM packages and external JS/CSS/font libraries (e.g., SheetJS)
    if (isExternalAsset) {
      const cached =
        (await cache.match(event.request)) ||
        (await cache.match(event.request.url));
      if (cached) return cached;

      try {
        const netRes = await fetch(event.request);
        if (netRes && (netRes.status === 200 || netRes.type === "opaque")) {
          cache.put(event.request, netRes.clone()).catch(() => {});
        }
        return netRes;
      } catch {
        return Response.error();
      }
    }

    // Network-first for same-origin app files so updates arrive automatically
    try {
      const netRes = await fetch(event.request);
      if (netRes && netRes.status === 200 && !netRes.redirected) {
        cache.put(event.request, netRes.clone()).catch(() => {});
      }
      return netRes;
    } catch {
      const cached = await cache.match(event.request, { ignoreSearch: true });
      if (cached) return cached;

      if (event.request.mode === "navigate") {
        const shell =
          (await cache.match("./index.html")) || (await cache.match("./"));
        if (shell) return shell;
      }
      return Response.error();
    }
  })();

  try {
    event.respondWith(responsePromise);
    claimed = true;
  } catch {
    // Already handled by Shinylive's built-in fetch listener
  }
});
