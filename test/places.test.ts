import { describe, expect, test } from "bun:test";
import { distance } from "../src/server/geo.ts";
import { type Query, search } from "../src/server/places.ts";
import { fakePlaces, grid } from "./fakePlaces.ts";

const centre = { latitude: 51.556, longitude: -0.0876 };
const query: Query = { centre, radius: 3000, minRating: 0, minPrice: 1, maxPrice: 4 };
const options = { apiKey: "test", maxRequests: 200 };

describe("search", () => {
  test("pages through a quiet area without splitting it", async () => {
    const api = fakePlaces(grid(centre, 6, 0.005)); // 36 places
    const result = await search(query, { ...options, fetch: api.fetch });
    expect(result.places).toHaveLength(36);
    expect(result.requests).toBe(2);
    expect(result.complete).toBe(true);
  });

  test("splits a busy area to get past Google's 60 result cap", async () => {
    const places = grid(centre, 20, 0.002); // 400 places, all inside the radius
    const api = fakePlaces(places);
    const result = await search(query, { ...options, fetch: api.fetch });
    expect(result.places).toHaveLength(400);
    expect(result.complete).toBe(true);
  });

  test("keeps every page of an area to the same filters", async () => {
    const api = fakePlaces(grid(centre, 20, 0.002));
    await search(
      { ...query, minRating: 4, minPrice: 1, maxPrice: 2 },
      { ...options, fetch: api.fetch },
    );
    for (const call of api.calls) {
      expect(call.minRating).toBe(4);
      expect(call.priceLevels).toEqual(["PRICE_LEVEL_INEXPENSIVE", "PRICE_LEVEL_MODERATE"]);
    }
  });

  test("only returns places inside the radius, nearest first", async () => {
    const api = fakePlaces(grid(centre, 20, 0.004)); // spreads past 3 km
    const result = await search(query, { ...options, fetch: api.fetch });
    expect(result.places.length).toBeGreaterThan(0);
    for (const p of result.places) expect(distance(centre, p.location)).toBeLessThanOrEqual(3000);
    const distances = result.places.map((p) => p.distance);
    expect(distances).toEqual([...distances].sort((a, b) => a - b));
  });

  test("stops at the request budget and says so", async () => {
    const api = fakePlaces(grid(centre, 20, 0.002));
    const result = await search(query, { ...options, maxRequests: 5, fetch: api.fetch });
    expect(api.calls).toHaveLength(5);
    expect(result.requests).toBe(5);
    expect(result.complete).toBe(false);
    expect(result.places.length).toBeGreaterThanOrEqual(60);
  });

  test("turns price levels into numbers", async () => {
    const api = fakePlaces([
      { id: "a", location: centre, rating: 4.5, priceLevel: "PRICE_LEVEL_INEXPENSIVE" },
      { id: "b", location: centre, rating: 4.5 },
    ]);
    const result = await search({ ...query, minPrice: 0 }, { ...options, fetch: api.fetch });
    expect(result.places.map((p) => p.priceLevel)).toEqual([1]);
  });

  test("passes on the cuisine and whether it's open", async () => {
    const api = fakePlaces([
      { id: "ab", location: centre, rating: 4.5, priceLevel: "PRICE_LEVEL_INEXPENSIVE" },
      { id: "a0", location: centre, rating: 4.5, priceLevel: "PRICE_LEVEL_INEXPENSIVE" },
    ]);
    const result = await search(query, { ...options, fetch: api.fetch });
    const byId = Object.fromEntries(result.places.map((p) => [p.id, p]));
    expect(byId.ab).toMatchObject({ cuisine: "Restaurant", openNow: true });
    expect(byId.a0?.openNow).toBeNull();
  });

  test("reports API errors", async () => {
    const fetch = async () => new Response("denied", { status: 403 });
    await expect(search(query, { ...options, fetch })).rejects.toThrow("403");
  });
});
