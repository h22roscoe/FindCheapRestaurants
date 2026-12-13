// <places-map>: a Google map of the search area and the places found in it.
// Elm sets its `centre`, `radius` and `places` properties, and it fires
// `centrechange` when someone drags the map somewhere else.

let maps;

function loadMaps() {
  maps ??= fetch("/api/config")
    .then((res) => res.json())
    .then(({ mapsKey, mapId }) => {
      if (!mapsKey) throw new Error("No Maps key on this server");
      return new Promise((resolve, reject) => {
        window.__mapsLoaded = resolve;
        const script = document.createElement("script");
        script.src = `https://maps.googleapis.com/maps/api/js?key=${encodeURIComponent(mapsKey)}&v=weekly&loading=async&callback=__mapsLoaded`;
        script.async = true;
        script.onerror = reject;
        document.head.append(script);
      }).then(async () => ({
        mapId,
        ...(await google.maps.importLibrary("maps")),
        ...(await google.maps.importLibrary("marker")),
      }));
    })
    .catch((error) => {
      maps = undefined; // try again next time
      throw error;
    });
  return maps;
}

const toLatLng = ({ latitude, longitude }) => ({ lat: latitude, lng: longitude });

function pounds(level) {
  return level ? "£".repeat(level) : "";
}

function infoContent(place) {
  const root = document.createElement("div");
  root.className = "map-info";
  const name = document.createElement("a");
  name.href = place.mapsUri;
  name.target = "_blank";
  name.rel = "noopener";
  name.textContent = place.name;
  const details = document.createElement("p");
  const rating = place.rating === null ? "–" : `★ ${place.rating}`;
  details.textContent = [
    `${rating} (${place.userRatingCount})`,
    pounds(place.priceLevel),
    place.cuisine,
  ]
    .filter(Boolean)
    .join(" · ");
  const address = document.createElement("p");
  address.textContent = place.address;
  root.append(name, details, address);
  return root;
}

class PlacesMap extends HTMLElement {
  #centre = { latitude: 0, longitude: 0 };
  #radius = 1000;
  #places = [];
  #placesKey = "";
  #lib;
  #map;
  #circle;
  #info;
  #markers = [];

  set centre(value) {
    this.#centre = value;
    this.#drawArea();
  }

  set radius(value) {
    this.#radius = value;
    this.#drawArea();
  }

  set places(value) {
    // Elm sets this on every render; only redraw when the places change.
    const key = value.map((p) => p.id).join();
    if (key === this.#placesKey) return;
    this.#placesKey = key;
    this.#places = value;
    this.#drawMarkers();
  }

  async connectedCallback() {
    try {
      this.#lib = await loadMaps();
    } catch (error) {
      console.error(error);
      this.textContent = "The map couldn't load.";
      return;
    }
    if (!this.isConnected || this.#map) return;
    const { Map: GoogleMap, Circle, InfoWindow, mapId } = this.#lib;
    this.#map = new GoogleMap(this, {
      center: toLatLng(this.#centre),
      zoom: 14,
      mapId,
      clickableIcons: false,
      streetViewControl: false,
      mapTypeControl: false,
    });
    this.#info = new InfoWindow();
    this.#circle = new Circle({
      map: this.#map,
      clickable: false,
      strokeColor: "#e4572e",
      strokeWeight: 2,
      fillColor: "#e4572e",
      fillOpacity: 0.06,
    });
    this.#map.addListener("dragend", () => {
      const centre = this.#map.getCenter();
      this.dispatchEvent(
        new CustomEvent("centrechange", {
          detail: { latitude: centre.lat(), longitude: centre.lng() },
        }),
      );
    });
    this.#drawArea();
    this.#map.fitBounds(this.#circle.getBounds(), 0);
    this.#drawMarkers();
  }

  #drawArea() {
    this.#circle?.setOptions({ center: toLatLng(this.#centre), radius: this.#radius });
  }

  #drawMarkers() {
    if (!this.#map) return;
    const { AdvancedMarkerElement, PinElement } = this.#lib;
    for (const marker of this.#markers) marker.map = null;
    this.#info.close();
    this.#markers = this.#places.map((place) => {
      const pin = new PinElement({
        background: "#e4572e",
        borderColor: "#b23c19",
        glyphColor: "white",
        scale: 0.9,
      });
      const marker = new AdvancedMarkerElement({
        map: this.#map,
        position: toLatLng(place.location),
        title: place.name,
        content: pin,
        gmpClickable: true,
      });
      marker.addEventListener("gmp-click", () => {
        this.#info.setContent(infoContent(place));
        this.#info.open({ map: this.#map, anchor: marker });
      });
      return marker;
    });
  }
}

customElements.define("places-map", PlacesMap);
