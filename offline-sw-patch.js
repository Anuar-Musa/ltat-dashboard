// --- Offline PWA Cache Patch for Shinylive (v4: HEAD + Byte-Range VFS Support) ---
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
]);

let precacheInFlight = null;
let precacheComplete = false;

async function warmOfflineCache() {
  if (self.navigator && self.navigator.onLine === false) return;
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
    if (self.navigator && self.navigator.onLine !== false) {
      console.warn("[LTAT PWA] Background precache interrupted, will retry online:", err);
    }
  } finally {
    precacheInFlight = null;
  }
}

function triggerBackgroundPrecache() {
  if (self.navigator && self.navigator.onLine === false) return Promise.resolve();
  if (!precacheComplete && !precacheInFlight) {
    precacheInFlight = warmOfflineCache();
  }
  return precacheInFlight || Promise.resolve();
}

async function ensureFullCached(cache, reqUrl) {
  const existing = await cache.match(reqUrl, { ignoreSearch: true });
  if (existing) return existing;
  try {
    const fullRes = await fetch(reqUrl);
    if (fullRes && fullRes.status === 200 && !fullRes.redirected) {
      await cache.put(reqUrl, fullRes.clone()).catch(() => {});
      return fullRes;
    }
  } catch {
    // Offline or network error
  }
  return null;
}

async function buildHeadFromCached(cached) {
  if (cached.type === "opaque") return cached;
  const buf = await cached.clone().arrayBuffer();
  return new Response(null, {
    status: 200,
    statusText: "OK",
    headers: {
      "Content-Type": cached.headers.get("Content-Type") || "application/octet-stream",
      "Content-Length": String(buf.byteLength),
      "Accept-Ranges": "bytes",
    },
  });
}

async function buildRangeFromCached(cached, rangeHeader) {
  if (cached.type === "opaque") return cached;
  const buf = await cached.clone().arrayBuffer();
  const total = buf.byteLength;

  if (total === 0) {
    return new Response(buf, {
      status: 200,
      statusText: "OK",
      headers: {
        "Content-Type": cached.headers.get("Content-Type") || "application/octet-stream",
        "Content-Length": "0",
        "Accept-Ranges": "bytes",
      },
    });
  }

  const match = /bytes=(\d*)-(\d*)/i.exec(rangeHeader);
  if (!match) return cached;

  let start;
  let end;
  if (match[1] !== "" && match[2] !== "") {
    start = parseInt(match[1], 10);
    end = Math.min(parseInt(match[2], 10), total - 1);
  } else if (match[1] !== "") {
    start = parseInt(match[1], 10);
    end = total - 1;
  } else if (match[2] !== "") {
    const suffix = parseInt(match[2], 10);
    start = Math.max(total - suffix, 0);
    end = total - 1;
  } else {
    return cached;
  }

  if (Number.isNaN(start) || Number.isNaN(end) || start < 0 || start >= total || start > end) {
    return new Response(null, {
      status: 416,
      statusText: "Range Not Satisfiable",
      headers: { "Content-Range": `bytes */${total}` },
    });
  }

  const slice = buf.slice(start, end + 1);
  return new Response(slice, {
    status: 206,
    statusText: "Partial Content",
    headers: {
      "Content-Type": cached.headers.get("Content-Type") || "application/octet-stream",
      "Content-Range": `bytes ${start}-${end}/${total}`,
      "Content-Length": String(slice.byteLength),
      "Accept-Ranges": "bytes",
    },
  });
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

// Claim open tabs immediately, remove older caches, and start background precache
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
  const method = event.request.method;
  if (method !== "GET" && method !== "HEAD") return;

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
  const isSheetJS =
    url.hostname === "cdn.sheetjs.com" && url.pathname.endsWith("/xlsx.full.min.js");
  const isCacheFirstHost = CACHE_FIRST_HOSTS.has(url.hostname);

  if (!isSameOrigin && !isSheetJS && !isCacheFirstHost) return;

  // Keep the worker alive until background precaching finishes when online
  if (isSameOrigin && !precacheComplete && (!self.navigator || self.navigator.onLine !== false)) {
    event.waitUntil(triggerBackgroundPrecache());
  }

  let claimed = false;
  const responsePromise = (async () => {
    await Promise.resolve();
    if (!claimed) return;

    const cache = await caches.open(OFFLINE_CACHE);
    const rangeHeader = event.request.headers.get("range");

    // 1. Handle HEAD requests (used by webR LazyUint8Array.cacheLength for VFS files)
    if (method === "HEAD") {
      if (isCacheFirstHost) {
        const cached = await cache.match(event.request.url);
        if (cached) return buildHeadFromCached(cached);
        try {
          const netRes = await fetch(event.request);
          ensureFullCached(cache, event.request.url);
          return netRes;
        } catch {
          return Response.error();
        }
      }

      try {
        const netRes = await fetch(event.request);
        ensureFullCached(cache, event.request.url);
        return netRes;
      } catch {
        const cached = await cache.match(event.request.url, { ignoreSearch: true });
        if (cached) return buildHeadFromCached(cached);
        return Response.error();
      }
    }

    // 2. Handle byte-Range GET requests (used by webR LazyUint8Array.doXHR for VFS chunks)
    if (rangeHeader) {
      if (isCacheFirstHost) {
        const cached = await cache.match(event.request.url);
        if (cached) return buildRangeFromCached(cached, rangeHeader);
        try {
          const netRes = await fetch(event.request);
          ensureFullCached(cache, event.request.url);
          return netRes;
        } catch {
          return Response.error();
        }
      }

      try {
        const netRes = await fetch(event.request);
        ensureFullCached(cache, event.request.url);
        return netRes;
      } catch {
        const cached = await cache.match(event.request.url, { ignoreSearch: true });
        if (cached) return buildRangeFromCached(cached, rangeHeader);
        return Response.error();
      }
    }

    // 3. Fallback: serve locally bundled SheetJS with explicit CORP header
    if (isSheetJS) {
      let localRes = await cache.match("./xlsx.full.min.js", { ignoreSearch: true });
      if (!localRes) {
        localRes = await ensureFullCached(cache, "./xlsx.full.min.js");
      }
      if (localRes) {
        const body = await localRes.arrayBuffer();
        return new Response(body, {
          status: 200,
          statusText: "OK",
          headers: {
            "Content-Type": "application/javascript; charset=utf-8",
            "Cross-Origin-Resource-Policy": "cross-origin",
            "Access-Control-Allow-Origin": "*",
          },
        });
      }
      return Response.error();
    }

    // 4. Cache-first for large R-WASM packages and CORS-enabled CDNs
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

    // 5. Network-first for same-origin app files (including ./xlsx.full.min.js & VFS files)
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
