import { describe, expect, test } from "bun:test";
import { type Config, createApp, parseQuery } from "../src/server/app.ts";
import { fakePlaces, grid } from "./fakePlaces.ts";

const centre = { latitude: 51.556, longitude: -0.0876 };

function app(overrides: Partial<Config> = {}) {
  const handle = createApp({
    apiKey: "test",
    requestsPerSearch: 20,
    searchesPerHour: 20,
    requestsPerDay: 100,
    fetch: fakePlaces(grid(centre, 6, 0.005)).fetch,
    ...overrides,
  });
  return (path: string, ip = "1.2.3.4") => handle(new Request(`http://localhost${path}`), ip);
}

const searchPath = "/api/search?lat=51.556&lng=-0.0876&radius=3000&minRating=4";

describe("static files", () => {
  const get = app();

  test("health", async () => {
    const res = await get("/health");
    expect(await res.text()).toBe("ok");
  });

  test("serves the page at /", async () => {
    const res = await get("/");
    expect(await res.text()).toContain("<title>Find Cheap Restaurants</title>");
  });

  test("serves files from public/", async () => {
    expect((await get("/manifest.webmanifest")).status).toBe(200);
  });

  test("does not serve files outside public/ and dist/", async () => {
    expect((await get("/../package.json")).status).toBe(404);
    expect((await get("/%2e%2e/package.json")).status).toBe(404);
    expect((await get("/nope.txt")).status).toBe(404);
  });
});

describe("/api/search", () => {
  test("returns places", async () => {
    const res = await app()(searchPath);
    expect(res.status).toBe(200);
    const body = await res.json();
    expect(body.complete).toBe(true);
    expect(body.places.length).toBeGreaterThan(0);
    for (const p of body.places) expect(p.rating).toBeGreaterThanOrEqual(4);
  });

  test("rejects bad parameters", async () => {
    const res = await app()("/api/search?lat=91&lng=0");
    expect(res.status).toBe(400);
  });

  test("is off without an API key", async () => {
    const res = await app({ apiKey: undefined })(searchPath);
    expect(res.status).toBe(503);
  });

  test("limits each visitor", async () => {
    const get = app({ searchesPerHour: 2 });
    expect((await get(searchPath)).status).toBe(200);
    expect((await get(searchPath)).status).toBe(200);
    expect((await get(searchPath)).status).toBe(429);
    expect((await get(searchPath, "5.6.7.8")).status).toBe(200);
  });

  test("stops for the day when the daily budget is spent", async () => {
    let now = 0;
    const api = fakePlaces(grid(centre, 20, 0.002));
    const get = app({ requestsPerDay: 6, fetch: api.fetch, now: () => now });
    const first = await (await get(searchPath)).json();
    expect(first.complete).toBe(false);
    expect(api.calls).toHaveLength(6);
    expect((await get(searchPath, "5.6.7.8")).status).toBe(503);
    now += 25 * 60 * 60 * 1000;
    expect((await get(searchPath, "5.6.7.8")).status).toBe(200);
  });

  test("passes on Google errors as a 502", async () => {
    const fetch = async () => new Response("denied", { status: 403 });
    const res = await app({ fetch })(searchPath);
    expect(res.status).toBe(502);
  });
});

describe("/api/config", () => {
  test("gives the page the browser key", async () => {
    const res = await app({ mapsKey: "browser", mapId: "map" })("/api/config");
    expect(await res.json()).toEqual({ mapsKey: "browser", mapId: "map" });
  });

  test("has no key when none is set", async () => {
    const res = await app()("/api/config");
    expect(await res.json()).toEqual({ mapsKey: null, mapId: "DEMO_MAP_ID" });
  });
});

describe("parseQuery", () => {
  const parse = (q: string) => parseQuery(new URLSearchParams(q));

  test("fills in defaults", () => {
    expect(parse("lat=1&lng=2")).toEqual({
      centre: { latitude: 1, longitude: 2 },
      radius: 3000,
      minRating: 0,
      minPrice: 1,
      maxPrice: 4,
    });
  });

  test("rounds the rating down to Google's steps of 0.5", () => {
    expect(parse("lat=1&lng=2&minRating=4.3")).toMatchObject({ minRating: 4 });
  });

  test("treats free as the cheapest paid level", () => {
    expect(parse("lat=1&lng=2&minPrice=0&maxPrice=2")).toMatchObject({ minPrice: 1, maxPrice: 2 });
  });

  test("rejects a missing location, a huge radius and backwards prices", () => {
    expect(parse("lng=2")).toBeTypeOf("string");
    expect(parse("lat=1&lng=2&radius=50000")).toBeTypeOf("string");
    expect(parse("lat=1&lng=2&minPrice=3&maxPrice=1")).toBeTypeOf("string");
    expect(parse("lat=x&lng=2")).toBeTypeOf("string");
  });
});
