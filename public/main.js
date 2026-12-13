// Starts the Elm app at the visitor's location, or in north London if they
// say no or the browser can't tell.
const fallback = [51.556203, -0.087639];

function start(location) {
  Elm.Main.init({ node: document.getElementById("elm"), flags: location });
}

if ("geolocation" in navigator) {
  navigator.geolocation.getCurrentPosition(
    (position) => start([position.coords.latitude, position.coords.longitude]),
    () => start(fallback),
  );
} else {
  start(fallback);
}
