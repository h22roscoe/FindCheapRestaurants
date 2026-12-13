import { RateLimit } from "./limits.ts";
import { type Fetch, PlacesError, type Query, search } from "./places.ts";
import { serveStatic } from "./static.ts";

export type Config = {
  apiKey: string | undefined;
  /** The browser key for the Maps JavaScript API. It's public, so the page gets it. */
  mapsKey?: string;
  /** A Google Cloud map ID, which the map's markers need. */
  mapId?: string;
  /** Places requests one search may make. */
  requestsPerSearch: number;
  /** Searches one visitor may make an hour. */
  searchesPerHour: number;
  /** Places requests all visitors together may make a day. */
  requestsPerDay: number;
  fetch?: Fetch;
  now?: () => number;
};

export const MAX_RADIUS = 20_000;

const HOUR = 60 * 60 * 1000;

export function createApp(config: Config) {
  const visitors = new RateLimit(config.searchesPerHour, HOUR, config.now);
  const daily = new RateLimit(config.requestsPerDay, 24 * HOUR, config.now);

  async function searchHandler(url: URL, ip: string): Promise<Response> {
    if (!config.apiKey) return error(503, "Search isn't set up on this server.");
    const query = parseQuery(url.searchParams);
    if (typeof query === "string") return error(400, query);
    const budget = Math.min(config.requestsPerSearch, daily.remaining("all"));
    if (budget <= 0) return error(503, "The search limit for today has been reached.");
    if (!visitors.take(ip)) return error(429, "Too many searches. Try again in a bit.");
    try {
      const result = await search(query, {
        apiKey: config.apiKey,
        maxRequests: budget,
        fetch: config.fetch,
      });
      daily.take("all", result.requests);
      console.log(
        `search: ${result.places.length} places, ${result.requests} requests${result.complete ? "" : ", incomplete"}`,
      );
      return Response.json({ places: result.places, complete: result.complete });
    } catch (e) {
      if (e instanceof PlacesError) {
        console.error(e.message);
        return error(502, "Google Places didn't answer properly.");
      }
      throw e;
    }
  }

  return async function handle(request: Request, ip = "unknown"): Promise<Response> {
    const url = new URL(request.url);
    if (url.pathname === "/health") return new Response("ok");
    if (request.method !== "GET") return new Response("Not found", { status: 404 });
    if (url.pathname === "/api/search") return searchHandler(url, ip);
    if (url.pathname === "/api/config") {
      return Response.json({
        mapsKey: config.mapsKey ?? null,
        mapId: config.mapId ?? "DEMO_MAP_ID",
      });
    }
    return (await serveStatic(url.pathname)) ?? new Response("Not found", { status: 404 });
  };
}

function error(status: number, message: string): Response {
  return Response.json({ error: message }, { status });
}

/** Reads search parameters from the URL, or says what's wrong with them. */
export function parseQuery(params: URLSearchParams): Query | string {
  const num = (name: string, fallback?: number) => {
    const raw = params.get(name);
    return raw === null || raw === "" ? fallback : Number(raw);
  };
  const latitude = num("lat");
  const longitude = num("lng");
  const radius = num("radius", 3000);
  const minRating = num("minRating", 0);
  const minPrice = num("minPrice", 1);
  const maxPrice = num("maxPrice", 4);

  const inRange = (v: number | undefined, lo: number, hi: number): v is number =>
    v !== undefined && Number.isFinite(v) && v >= lo && v <= hi;

  if (!inRange(latitude, -90, 90) || !inRange(longitude, -180, 180)) {
    return "lat and lng must be a location.";
  }
  if (!inRange(radius, 100, MAX_RADIUS)) return `radius must be 100 to ${MAX_RADIUS} metres.`;
  if (!inRange(minRating, 0, 5)) return "minRating must be 0 to 5.";
  if (!inRange(minPrice, 0, 4) || !inRange(maxPrice, 0, 4) || minPrice > maxPrice) {
    return "minPrice and maxPrice must be 0 to 4, lowest first.";
  }
  return {
    centre: { latitude, longitude },
    radius,
    // Google takes ratings in steps of 0.5; round down so nothing is missed.
    minRating: Math.floor(minRating * 2) / 2,
    // Google won't filter on "free", so treat it as the cheapest paid level.
    minPrice: Math.max(1, Math.round(minPrice)),
    maxPrice: Math.max(1, Math.round(maxPrice)),
  };
}
