// DaviGherbivores offline cache: keeps the app itself on the phone so it opens without signal.
// Records are stored separately by Firebase (on the phone) and sync on their own when there is internet.
const CACHE = "dg-v11";
const LOCAL = ["./", "index.html", "manifest.json", "firebase-config.js", "icon-192.png", "icon-512.png"];
const REMOTE = [
  "https://www.gstatic.com/firebasejs/10.14.1/firebase-app-compat.js",
  "https://www.gstatic.com/firebasejs/10.14.1/firebase-auth-compat.js",
  "https://www.gstatic.com/firebasejs/10.14.1/firebase-firestore-compat.js",
  "https://cdnjs.cloudflare.com/ajax/libs/leaflet/1.9.4/leaflet.min.css",
  "https://cdnjs.cloudflare.com/ajax/libs/leaflet/1.9.4/leaflet.min.js"];

// cache.add() refuses "opaque" answers from other sites, so fetch and put them ourselves
async function store(c, url) {
  try {
    let r = await fetch(url, url.startsWith("http") ? { mode: "cors", cache: "reload" } : { cache: "reload" });
    if (!r.ok && url.startsWith("http")) r = await fetch(url, { mode: "no-cors" });
    if (r && (r.ok || r.type === "opaque")) await c.put(url, r);
  } catch (e) {}
}

self.addEventListener("install", e => {
  e.waitUntil(caches.open(CACHE).then(c => Promise.all([...LOCAL, ...REMOTE].map(u => store(c, u)))).then(() => self.skipWaiting()));
});
self.addEventListener("activate", e => {
  e.waitUntil(caches.keys().then(ks => Promise.all(ks.filter(k => k !== CACHE).map(k => caches.delete(k)))).then(() => self.clients.claim()));
});

// answer from the network, but give up after `ms` (weak signal) and use the saved copy
function netFirst(req, ms) {
  return new Promise(resolve => {
    let done = false;
    const fallback = () => caches.match(req, { ignoreSearch: true })
      .then(r => r || caches.match("index.html"))
      .then(r => r || caches.match("./"))
      .then(r => { if (!done) { done = true; resolve(r || Response.error()); } });
    const timer = setTimeout(fallback, ms);
    fetch(req).then(r => {
      if (r && r.ok) { const c = r.clone(); caches.open(CACHE).then(k => k.put(req, c)); }
      if (!done) { done = true; clearTimeout(timer); resolve(r); }
    }).catch(() => { clearTimeout(timer); fallback(); });
  });
}

self.addEventListener("fetch", e => {
  const req = e.request, url = new URL(req.url);
  if (req.method !== "GET") return;
  // database and sign-in traffic is handled by Firebase itself (it has its own offline storage)
  if (/googleapis\.com$/.test(url.hostname) && !url.hostname.startsWith("fonts.")) return;
  if (url.hostname.endsWith("firebaseapp.com")) return;
  const sameOrigin = url.origin === location.origin;
  const appFile = sameOrigin && (req.mode === "navigate" || /\/(index\.html)?$/.test(url.pathname) || url.pathname.endsWith("firebase-config.js"));
  if (appFile) { e.respondWith(netFirst(req, 3500)); return; }
  if (sameOrigin || url.hostname === "www.gstatic.com" || url.hostname === "cdnjs.cloudflare.com" || url.hostname.startsWith("fonts.")) {
    e.respondWith(caches.match(req, { ignoreSearch: sameOrigin }).then(hit => hit || fetch(req).then(r => {
      if (r && (r.ok || r.type === "opaque")) { const c = r.clone(); caches.open(CACHE).then(k => k.put(req, c)); }
      return r;
    })));
  }
});
