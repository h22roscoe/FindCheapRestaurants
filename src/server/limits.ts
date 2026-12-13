/** Allows `max` uses per key in any `windowMs`. */
export class RateLimit {
  private uses = new Map<string, number[]>();

  constructor(
    private max: number,
    private windowMs: number,
    private now: () => number = Date.now,
  ) {}

  take(key: string, amount = 1): boolean {
    const since = this.now() - this.windowMs;
    const recent = (this.uses.get(key) ?? []).filter((t) => t > since);
    if (recent.length + amount > this.max) {
      this.uses.set(key, recent);
      return false;
    }
    for (let i = 0; i < amount; i++) recent.push(this.now());
    this.uses.set(key, recent);
    return true;
  }

  remaining(key: string): number {
    const since = this.now() - this.windowMs;
    return this.max - (this.uses.get(key) ?? []).filter((t) => t > since).length;
  }
}
