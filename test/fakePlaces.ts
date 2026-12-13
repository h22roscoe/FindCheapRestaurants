import { contains, type LatLng, type Rect } from "../src/server/geo.ts";
import { type Fetch, PRICE_LEVELS } from "../src/server/places.ts";

// A stand-in for Text Search (New) with the same limits: 20 a page, 60 in all.

export type FakePlace = {
  id: string;
  location: LatLng;
  rating: number;
  priceLevel?: (typeof PRICE_LEVELS)[number];
};

/** `n` × `n` restaurants spread evenly over the square around `centre`. */
export function grid(centre: LatLng, n: number, spacing: number): FakePlace[] {
  const places: FakePlace[] = [];
  for (let i = 0; i < n; i++) {
    for (let j = 0; j < n; j++) {
      places.push({
        id: `p${i}-${j}`,
        location: {
          latitude: centre.latitude + (i - (n - 1) / 2) * spacing,
          longitude: centre.longitude + (j - (n - 1) / 2) * spacing,
        },
        rating: 3 + ((i + j) % 5) * 0.5,
        priceLevel: PRICE_LEVELS[1 + ((i * j) % 4)],
      });
    }
  }
  return places;
}

type Body = {
  minRating?: number;
  priceLevels?: string[];
  locationRestriction: { rectangle: Rect };
  pageSize: number;
  pageToken?: string;
};

export function fakePlaces(places: FakePlace[]) {
  const calls: Body[] = [];
  const fetch: Fetch = async (_url, init) => {
    const body = JSON.parse(init.body as string) as Body;
    calls.push(body);
    if (!new Headers(init.headers).get("X-Goog-FieldMask")) {
      return new Response("missing field mask", { status: 400 });
    }
    const matches = places.filter(
      (p) =>
        contains(body.locationRestriction.rectangle, p.location) &&
        p.rating >= (body.minRating ?? 0) &&
        (!body.priceLevels?.length ||
          (p.priceLevel !== undefined && body.priceLevels.includes(p.priceLevel))),
    );
    const offset = body.pageToken ? Number(body.pageToken) : 0;
    const end = Math.min(offset + body.pageSize, matches.length, 60);
    return Response.json({
      places: matches.slice(offset, end).map((p) => ({
        id: p.id,
        displayName: { text: `Restaurant ${p.id}` },
        rating: p.rating,
        userRatingCount: 50,
        priceLevel: p.priceLevel,
        location: p.location,
        shortFormattedAddress: "1 High Street",
        googleMapsUri: `https://maps.google.com/?cid=${p.id}`,
        primaryTypeDisplayName: { text: "Restaurant" },
        currentOpeningHours: p.id.endsWith("0") ? undefined : { openNow: p.id.length % 2 === 0 },
      })),
      nextPageToken: end < Math.min(matches.length, 60) ? String(end) : undefined,
    });
  };
  return { fetch, calls };
}
