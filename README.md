# Find Cheap Restaurants

Finds good, cheap places to eat near you. Pick a minimum rating, a price range and how far you'll walk, and it lists every restaurant that fits, nearest first.

Live at [findcheaprestaurants.fly.dev](https://findcheaprestaurants.fly.dev).

<p>
  <img src="docs/search.png" width="300" alt="The search filters and the nearest results">
  <img src="docs/best-rated.png" width="300" alt="Results sorted by rating">
</p>

## How it works

The app is written in Elm and runs on a small Bun server, which holds the Google API key.

The server searches with Google's [Places Text Search](https://developers.google.com/maps/documentation/places/web-service/text-search), which can filter by rating and price. Google returns at most 60 results for one search. When an area hits that limit, the server splits it into quarters and searches each one, so a busy area still gets every match. It then drops anything outside the radius.

Each search makes at most 20 requests to Google. Each visitor gets 20 searches an hour, and the server makes at most 100 requests a day in total.

## Running it

You need [Nix](https://nixos.org), or [Bun](https://bun.sh) 1.4.

```sh
nix develop
bun install
echo 'GOOGLE_PLACES_API_KEY=...' > .env
bun run dev
```

Then open http://localhost:3000. The key needs the Places API (New) enabled.

Elm and elm-format are installed by `bun install`, so everyone gets the same versions.

```sh
bun run check   # types, lint and formatting
bun test        # tests against a fake Places API
bun run fix     # format everything
```

## Deploying

Pushes to `master` deploy to Fly.io once CI passes. The server keeps rate limits in memory, so it runs on one machine. To set the key on Fly:

```sh
fly secrets set GOOGLE_PLACES_API_KEY=...
```

The 2020 version, which called Google from the browser and used Polymer for the map, is tagged [`v2020`](https://github.com/h22roscoe/FindCheapRestaurants/tree/v2020).
