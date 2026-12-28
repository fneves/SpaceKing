const CACHE_NAME = 'spaceking-ocaml-v14';
const ASSETS = [
  './',
  './index.html',
  './styles.css',
  './spaceking.js',
  './manifest.webmanifest',
  './icons/icon-180.png',
  './icons/icon-192.png',
  './icons/icon-512.png',
  './assets/player_mk1.png',
  './assets/player_mk2.png',
  './assets/player_mk3.png',
  './assets/rival_vespera.png',
  './assets/rival_aether.png',
  './assets/rival_iron.png',
  './assets/core_picket.png',
  './assets/throne_citadel.png',
  './assets/terrain/asteroid_1.png',
  './assets/terrain/asteroid_2.png',
  './assets/terrain/asteroid_3.png',
  './assets/terrain/nebula_plum.png',
  './assets/terrain/nebula_teal.png',
  './assets/terrain/nebula_amber.png',
  './assets/terrain/anomaly_beacon.png',
  './assets/terrain/core_obelisk.png'
];

self.addEventListener('install', (event) => {
  event.waitUntil(
    caches.open(CACHE_NAME).then((cache) => cache.addAll(ASSETS)).then(() => self.skipWaiting())
  );
});

self.addEventListener('activate', (event) => {
  event.waitUntil(
    caches.keys().then((keys) =>
      Promise.all(keys.filter((k) => k !== CACHE_NAME).map((k) => caches.delete(k)))
    ).then(() => self.clients.claim())
  );
});

self.addEventListener('fetch', (event) => {
  if (event.request.method !== 'GET') return;
  event.respondWith(
    fetch(event.request)
      .then((res) => {
        const copy = res.clone();
        caches.open(CACHE_NAME).then((cache) => cache.put(event.request, copy));
        return res;
      })
      .catch(() => caches.match(event.request))
  );
});
