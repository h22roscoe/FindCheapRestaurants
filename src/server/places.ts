import { boundingRect, clamp, distance, type LatLng, quarters, type Rect } from "./geo.ts";

// Text Search (New) returns at most 20 places a page and 3 pages, so a busy
// area gets cut off at 60. When that happens we split the area into quarters
// and search each one.

export const PRICE_LEVELS = [
  "PRICE_LEVEL_FREE",
  "PRICE_LEVEL_INEXPENSIVE",
  "PRICE_LEVEL_MODERATE",
  "PRICE_LEVEL_EXPENSIVE",
  "PRICE_LEVEL_VERY_EXPENSIVE",
] as const;

const FIELDS = [
  "places.id",
  "places.displayName",
  "places.rating",
  "places.userRatingCount",
  "places.priceLevel",
  "places.location",
  "places.shortFormattedAddress",
  "places.googleMapsUri",
  "places.primaryTypeDisplayName",
  "places.currentOpeningHours.openNow",
  "nextPageToken",
].join(",");

export type Query = {
  centre: LatLng;
  /** Metres. */
  radius: number;
  minRating: number;
  /** 1 (inexpensive) to 4 (very expensive). */
  minPrice: number;
  maxPrice: number;
};

export type Place = {
  id: string;
  name: string;
  rating: number | null;
  userRatingCount: number;
  priceLevel: number | null;
  address: string;
  location: LatLng;
  mapsUri: string;
  /** What kind of place it is, like "Turkish Restaurant". */
  cuisine: string;
  /** Null when Google doesn't know the opening hours. */
  openNow: boolean | null;
  /** Metres from the centre of the search. */
  distance: number;
};

export type SearchResult = {
  places: Place[];
  /** False when the request budget ran out before every area was searched. */
  complete: boolean;
  requests: number;
};

type ApiPlace = {
  id: string;
  displayName?: { text: string };
  rating?: number;
  userRatingCount?: number;
  priceLevel?: (typeof PRICE_LEVELS)[number];
  location: LatLng;
  shortFormattedAddress?: string;
  googleMapsUri?: string;
  primaryTypeDisplayName?: { text: string };
  currentOpeningHours?: { openNow?: boolean };
};

type ApiResponse = { places?: ApiPlace[]; nextPageToken?: string };

export type Fetch = (url: string, init: RequestInit) => Promise<Response>;

export class PlacesError extends Error {}

const ENDPOINT = "https://places.googleapis.com/v1/places:searchText";
const MAX_PAGES = 3;
const PAGE_SIZE = 20;

export async function search(
  query: Query,
  options: { apiKey: string; maxRequests: number; fetch?: Fetch },
): Promise<SearchResult> {
  const doFetch = options.fetch ?? fetch;
  const found = new Map<string, ApiPlace>();
  let requests = 0;

  const priceLevels = PRICE_LEVELS.slice(query.minPrice, query.maxPrice + 1);

  async function page(rect: Rect, pageToken?: string): Promise<ApiResponse> {
    requests++;
    const res = await doFetch(ENDPOINT, {
      method: "POST",
      headers: {
        "Content-Type": "application/json",
        "X-Goog-Api-Key": options.apiKey,
        "X-Goog-FieldMask": FIELDS,
      },
      body: JSON.stringify({
        textQuery: "restaurant",
        includedType: "restaurant",
        strictTypeFiltering: true,
        minRating: query.minRating,
        priceLevels,
        locationRestriction: { rectangle: rect },
        pageSize: PAGE_SIZE,
        pageToken,
      }),
    });
    if (!res.ok) throw new PlacesError(`Places API returned ${res.status}: ${await res.text()}`);
    return (await res.json()) as ApiResponse;
  }

  /**
   * Searches one area. Returns true if Google cut the results off, which it
   * does without saying so: the last page simply has no next page token.
   */
  async function area(rect: Rect): Promise<boolean> {
    let token: string | undefined;
    let count = 0;
    for (let i = 0; i < MAX_PAGES; i++) {
      if (requests >= options.maxRequests) return true;
      const res = await page(rect, token);
      for (const p of res.places ?? []) found.set(p.id, p);
      count += res.places?.length ?? 0;
      token = res.nextPageToken;
      if (!token) break;
    }
    return count >= MAX_PAGES * PAGE_SIZE;
  }

  // Breadth first, so if the budget runs out the gaps are spread evenly.
  const queue = [boundingRect(query.centre, query.radius)];
  let complete = true;
  while (queue.length > 0) {
    const rect = queue.shift() as Rect;
    if (requests >= options.maxRequests) {
      complete = false;
      break;
    }
    if (await area(rect)) {
      for (const q of quarters(rect)) {
        if (distance(query.centre, clamp(q, query.centre)) <= query.radius) queue.push(q);
      }
    }
  }

  const places = [...found.values()]
    .map((p) => toPlace(p, query.centre))
    .filter((p) => p.distance <= query.radius)
    .sort((a, b) => a.distance - b.distance);
  return { places, complete, requests };
}

function toPlace(p: ApiPlace, centre: LatLng): Place {
  return {
    id: p.id,
    name: p.displayName?.text ?? "",
    rating: p.rating ?? null,
    userRatingCount: p.userRatingCount ?? 0,
    priceLevel: p.priceLevel ? PRICE_LEVELS.indexOf(p.priceLevel) : null,
    address: p.shortFormattedAddress ?? "",
    location: p.location,
    mapsUri: p.googleMapsUri ?? "",
    cuisine: p.primaryTypeDisplayName?.text ?? "",
    openNow: p.currentOpeningHours?.openNow ?? null,
    distance: Math.round(distance(centre, p.location)),
  };
}
