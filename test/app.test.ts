import { expect, test } from "bun:test";
import { handle } from "../src/server/app.ts";

const get = (path: string) => handle(new Request(`http://localhost${path}`));

test("health", async () => {
  const res = await get("/health");
  expect(res.status).toBe(200);
  expect(await res.text()).toBe("ok");
});

test("serves the page at /", async () => {
  const res = await get("/");
  expect(res.status).toBe(200);
  expect(await res.text()).toContain("<title>Find Cheap Restaurants</title>");
});

test("serves files from public/", async () => {
  const res = await get("/manifest.webmanifest");
  expect(res.status).toBe(200);
});

test("does not serve files outside public/ and dist/", async () => {
  expect((await get("/../package.json")).status).toBe(404);
  expect((await get("/%2e%2e/package.json")).status).toBe(404);
  expect((await get("/nope.txt")).status).toBe(404);
});
