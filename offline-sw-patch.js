// --- Offline PWA Cache Patch for Shinylive (v2: Non-Blocking & Safe) ---
const OFFLINE_CACHE = "ltat-offline-v2";

const CACHE_FIRST_HOSTS = new Set([
  "repo.r-wasm.org",
  "webr.r-wasm.org",
  "cdn.jsdelivr.net",
  "cdnjs.cloudflare.com",
]);

let precachePromise = null;

async function warmOfflineCache() {
  try {
    const cache = await caches.open(OFFLINE_CACHE);
    const res = await fetch("./precache-manifest.json", { cache: "no-store" });
    if (!res.ok) return;
    const urls = await res.json();

    const BATCH_SIZE = 4;
    for (let i = 0; i < urls.length; i += BATCH_SIZE) {
      const batch = urls.slice(i, i + BATCH_SIZE);
      await Promise.allSettled(
        batch.map(async (url) => {
          const existing = await cache.match(url, { ignoreSearch: true });
          if (existing) return;
          const fileRes = await fetch(url);
          if (fileRes && fileRes.status === 200) {
            await cache.put(url, fileRes).catch(() => {});
          }
        })
      );
    }
  } catch (err) {
    console.warn("[LTAT PWA] Background precache skipped:", err);
  }
}

function triggerBackgroundPrecache() {
  if (!precachePromise) {
    precachePromise = warmOfflineCache();
  }
  return precachePromise;
}

// Instant install so Shinylive gets its ServiceWorker controller immediately
self.addEventListener("install", () => {
  self.skipWaiting();
});

// Claim open tabs immediately and purge older cache versions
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
  const isCacheFirstHost = CACHE_FIRST_HOSTS.has(url.hostname);

  if (!isSameOrigin && !isCacheFirstHost) return;

  // Quietly cache remaining static files in the background once online
  if (isSameOrigin && !precachePromise) {
    event.waitUntil(triggerBackgroundPrecache());
  }

  let claimed = false;
  const responsePromise = (async () => {
    await Promise.resolve();
    if (!claimed) return;

    const cache = await caches.open(OFFLINE_CACHE);

    // Cache-first for large R-WASM packages and CDN libraries
    if (isCacheFirstHost) {
      const cached = await cache.match(event.request);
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
      if (netRes && netRes.status === 200) {
        cache.put(event.request, netRes.clone()).catch(() => {});
      }
      return netRes;
    } catch {
      const cached = await cache.match(event.request, { ignoreSearch: true });
      if (cached) return cached;

      if (event.request.mode === "navigate") {
        const shell = (await cache.match("./")) || (await cache.match("./index.html"));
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
