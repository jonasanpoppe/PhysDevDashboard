// The app's service worker: only so Chrome on a phone offers "Install app"
// (Milestone 2.4: Phone). It stores nothing: a page load goes to the
// network as it would without it, and every other request (scripts,
// figures, the websocket) never passes through it. Registered in app/app.R.
self.addEventListener("install", () => self.skipWaiting());
self.addEventListener("activate", (event) => event.waitUntil(self.clients.claim()));
self.addEventListener("fetch", (event) => {
  if (event.request.mode === "navigate") event.respondWith(fetch(event.request));
});
