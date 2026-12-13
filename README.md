# Find Cheap Restaurants

Finds good, cheap places to eat near you. Pick a minimum rating, a price range and how far you'll walk, and it lists every restaurant that fits, nearest first, or shows them on a map. Drag the map to search somewhere else.

Live at [findcheaprestaurants.fly.dev](https://findcheaprestaurants.fly.dev).

<p>
  <img src="docs/search.png" width="300" alt="The search filters and the nearest results">
  <img src="docs/best-rated.png" width="300" alt="Results sorted by rating">
  <img src="docs/map.png" width="300" alt="The same results on a map">
</p>

## How it works

The app is written in Elm and runs on a small Bun server, which holds the Google Places key. The map uses the Maps JavaScript API with a second key, which is public and only works on this site.

The server searches with Google's [Places Text Search](https://developers.google.com/maps/documentation/places/web-service/text-search), which can filter by rating and price. Google returns at most 60 results for one search. When an area hits that limit, the server splits it into quarters and searches each one, so a busy area still gets every match. It then drops anything outside the radius.

Each search makes at most 20 requests to Google. Each visitor gets 20 searches an hour, and the server makes at most 100 requests a day in total.

## Running it

You need [Nix](https://nixos.org), or [Bun](https://bun.sh) 1.4.

```sh
nix develop
bun install
echo 'GOOGLE_PLACES_API_KEY=...' > .env
echo 'GOOGLE_MAPS_BROWSER_KEY=...' >> .env
bun run dev
```

Then open http://localhost:3000. The Places key needs the Places API (New) and the browser key needs the Maps JavaScript API, limited to your site's address. Without a browser key everything but the map still works.

Elm and elm-format are installed by `bun install`, so everyone gets the same versions.

```sh
bun run check   # types, lint and formatting
bun test        # tests against a fake Places API
bun run fix     # format everything
```

## Deploying

Pushes to `master` deploy to Fly.io once CI passes. The server keeps rate limits in memory, so it runs on one machine. To set the keys on Fly:

```sh
fly secrets set GOOGLE_PLACES_API_KEY=... GOOGLE_MAPS_BROWSER_KEY=...
```

The map's markers need a map ID. It uses Google's demo ID unless `GOOGLE_MAPS_MAP_ID` is set.

The 2020 version, which called Google from the browser and used Polymer for the map, is tagged [`v2020`](https://github.com/h22roscoe/FindCheapRestaurants/tree/v2020).
