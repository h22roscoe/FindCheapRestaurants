import { join, normalize } from "node:path";

const root = join(import.meta.dir, "../..");

// public/ holds the page and icons; dist/ holds the compiled Elm app.
const dirs = [join(root, "public"), join(root, "dist")];

export async function serveStatic(pathname: string): Promise<Response | undefined> {
  const path = normalize(pathname === "/" ? "/index.html" : pathname);
  if (path.includes("..")) return undefined;
  for (const dir of dirs) {
    const file = Bun.file(join(dir, path));
    if (await file.exists()) return new Response(file);
  }
  return undefined;
}
