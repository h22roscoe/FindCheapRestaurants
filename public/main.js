// Starts the Elm app at the visitor's location, or in Stoke Newington if they
// say no or the browser can't tell.
function start(latitude, longitude, located) {
  Elm.Main.init({
    node: document.getElementById("elm"),
    flags: { latitude, longitude, located },
  });
}

function fallback() {
  start(51.556203, -0.087639, false);
}

if ("geolocation" in navigator) {
  navigator.geolocation.getCurrentPosition(
    (position) => start(position.coords.latitude, position.coords.longitude, true),
    fallback,
    { timeout: 10_000, maximumAge: 5 * 60_000 },
  );
} else {
  fallback();
}

if ("serviceWorker" in navigator) {
  navigator.serviceWorker.register("/sw.js");
}
