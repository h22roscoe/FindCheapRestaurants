import { createApp } from "./app.ts";

const env = (name: string, fallback: number) => Number(process.env[name] ?? fallback);

const handle = createApp({
  apiKey: process.env.GOOGLE_PLACES_API_KEY,
  mapsKey: process.env.GOOGLE_MAPS_BROWSER_KEY,
  mapId: process.env.GOOGLE_MAPS_MAP_ID,
  requestsPerSearch: env("REQUESTS_PER_SEARCH", 20),
  searchesPerHour: env("SEARCHES_PER_HOUR", 20),
  requestsPerDay: env("REQUESTS_PER_DAY", 100),
});

const server = Bun.serve({
  port: env("PORT", 3000),
  fetch: (request, server) =>
    handle(request, request.headers.get("Fly-Client-IP") ?? server.requestIP(request)?.address),
});

if (!process.env.GOOGLE_PLACES_API_KEY)
  console.warn("GOOGLE_PLACES_API_KEY isn't set; search is off");
console.log(`Listening on ${server.url}`);
