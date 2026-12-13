import { serveStatic } from "./static.ts";

export async function handle(request: Request): Promise<Response> {
  const url = new URL(request.url);
  if (url.pathname === "/health") return new Response("ok");
  if (request.method === "GET") {
    const file = await serveStatic(url.pathname);
    if (file) return file;
  }
  return new Response("Not found", { status: 404 });
}
