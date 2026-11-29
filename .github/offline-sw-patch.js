// --- Offline PWA Cache Patch for Shinylive ---
const OFFLINE_CACHE = "ltat-offline-v1";

const CACHE_FIRST_HOSTS = new Set([
  "repo.r-wasm.org",
  "webr.r-wasm.org",
  "cdn.jsdelivr.net",
  "cdnjs.cloudflare.com",
]);

self.addEventListener("install", (event) => {
  self.skipWaiting();
  event.waitUntil(
    (async () => {
      const cache = await caches.open(OFFLINE_CACHE);
      try {
        const res = await fetch("./precache-manifest.json", { cache: "no-store" });
        if (res.ok) {
          const urls = await res.json();
          await Promise.allSettled(
            urls.map((url) => cache.add(new Request(url, { cache: "reload" })))
          );
        }
      } catch (err) {
        console.warn("[LTAT PWA] Precache skipped:", err);
      }
    })()
  );
});

self.addEventListener("activate", (event) => {
  event.waitUntil(
    (async () => {
      const keys = await caches.keys();
      await Promise.all(
        keys
          .filter((key) => key.startsWith("ltat-offline-") && key !== OFFLINE_CACHE)
          .map((key) => caches.delete(key))
      );
      await self.clients.claim();
    })()
  );
});

self.addEventListener("fetch", (event) => {
  if (event.request.method !== "GET") return;

  const url = new URL(event.request.url);

  // Leave Shinylive virtual app routes and SW update checks untouched
  if (url.pathname.includes("/app_") || url.pathname.endsWith("/shinylive-sw.js")) {
    return;
  }

  const isSameOrigin = url.origin === self.location.origin;
  const isCacheFirstHost = CACHE_FIRST_HOSTS.has(url.hostname);

  if (!isSameOrigin && !isCacheFirstHost) return;

  let claimed = false;
  const responsePromise = (async () => {
    await Promise.resolve();
    if (!claimed) return;

    const cache = await caches.open(OFFLINE_CACHE);

    // Cache-first for large R-WASM packages and CDN libraries
    if (isCacheFirstHost) {
      const cached = await cache.match(event.request);
      if (cached) return cached;

      const netRes = await fetch(event.request);
      if (netRes && (netRes.ok || netRes.type === "opaque")) {
        cache.put(event.request, netRes.clone());
      }
      return netRes;
    }

    // Network-first for same-origin app files so updates arrive automatically
    try {
      const netRes = await fetch(event.request);
      if (netRes && netRes.ok) {
        cache.put(event.request, netRes.clone());
      }
      return netRes;
    } catch {
      const cached = await cache.match(event.request, { ignoreSearch: true });
      if (cached) return cached;

      if (event.request.mode === "navigate") {
        return (await cache.match("./")) || (await cache.match("./index.html"));
      }
      throw new Error("Offline and not cached: " + event.request.url);
    }
  })();

  try {
    event.respondWith(responsePromise);
    claimed = true;
  } catch {
    // Already handled by Shinylive's built-in fetch listener
  }
});
