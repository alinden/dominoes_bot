const release = "af628b9c08a83bbd";
const files = ["assets/engine.worker-BuYrz8j9.js","assets/index-B7dykOAI.css","assets/index-DuAun1fS.js","bonefish-192.png","bonefish-512.png","bonefish-icon.svg","bonefish.jpg","bots/bonefish-finish-round-gru.weights","bots/bonefish-finish-round-order.weights","bots/bonefish-gru.weights","bots/jellyfish-late.weights","bots/jellyfish-later.weights","bots/jellyfish-one.weights","bots/jellyfish-opening.weights","engine/dominoes.mjs","engine/dominoes.wasm","engine/immediate/late.weights","engine/immediate/opening.weights","engine/immediate/specialist.weights","engine/immediate/win-probability.txt","engine/late.weights","engine/opening.weights","engine/specialist.weights","engine/win-probability.txt","index.html","manifest.webmanifest"];
const cachePrefix = `bonefish:${self.registration.scope}:`;
const cacheName = cachePrefix + release;
const scope = new URL(self.registration.scope);
const index = new URL('index.html', scope).href;
const assets = new Set(files.map((path) => new URL(path, self.registration.scope).href));

self.addEventListener('install', (event) => {
  event.waitUntil(caches.open(cacheName).then((cache) => cache.addAll(
    [...assets].map((url) => new Request(url, { cache: 'reload' })),
  )));
});

self.addEventListener('message', (event) => {
  if (event.data === 'activate-update') event.waitUntil(self.skipWaiting());
});

self.addEventListener('activate', (event) => {
  event.waitUntil(caches.keys().then((names) => Promise.all(names
    .filter((name) => name.startsWith(cachePrefix) && name !== cacheName)
    .map((name) => caches.delete(name)))));
});

self.addEventListener('fetch', (event) => {
  if (event.request.method !== 'GET') return;
  const url = new URL(event.request.url);
  const home = event.request.mode === 'navigate' && url.origin === scope.origin &&
    (url.pathname === scope.pathname || url.pathname === new URL(index).pathname);
  const key = home ? index : url.href;
  if (!assets.has(key)) return;
  event.respondWith(caches.open(cacheName).then(async (cache) =>
    await cache.match(key) ?? await fetch(event.request)));
});
