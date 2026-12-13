export type LatLng = { latitude: number; longitude: number };
export type Rect = { low: LatLng; high: LatLng };

const metresPerDegree = 111_320;

/** The smallest rectangle that holds a circle of `radius` metres. */
export function boundingRect(centre: LatLng, radius: number): Rect {
  const dLat = radius / metresPerDegree;
  const dLng = radius / (metresPerDegree * Math.cos((centre.latitude * Math.PI) / 180));
  return {
    low: { latitude: centre.latitude - dLat, longitude: centre.longitude - dLng },
    high: { latitude: centre.latitude + dLat, longitude: centre.longitude + dLng },
  };
}

export function quarters({ low, high }: Rect): Rect[] {
  const mid = {
    latitude: (low.latitude + high.latitude) / 2,
    longitude: (low.longitude + high.longitude) / 2,
  };
  return [
    { low, high: mid },
    {
      low: { latitude: low.latitude, longitude: mid.longitude },
      high: { latitude: mid.latitude, longitude: high.longitude },
    },
    {
      low: { latitude: mid.latitude, longitude: low.longitude },
      high: { latitude: high.latitude, longitude: mid.longitude },
    },
    { low: mid, high },
  ];
}

export function contains({ low, high }: Rect, p: LatLng): boolean {
  return (
    p.latitude >= low.latitude &&
    p.latitude <= high.latitude &&
    p.longitude >= low.longitude &&
    p.longitude <= high.longitude
  );
}

/** Distance in metres. */
export function distance(a: LatLng, b: LatLng): number {
  const rad = Math.PI / 180;
  const dLat = (b.latitude - a.latitude) * rad;
  const dLng = (b.longitude - a.longitude) * rad;
  const h =
    Math.sin(dLat / 2) ** 2 +
    Math.cos(a.latitude * rad) * Math.cos(b.latitude * rad) * Math.sin(dLng / 2) ** 2;
  return 2 * 6_371_000 * Math.asin(Math.sqrt(h));
}

/** The point in `rect` closest to `p`. */
export function clamp({ low, high }: Rect, p: LatLng): LatLng {
  return {
    latitude: Math.min(Math.max(p.latitude, low.latitude), high.latitude),
    longitude: Math.min(Math.max(p.longitude, low.longitude), high.longitude),
  };
}
