FROM oven/bun:1.4.5-slim AS build

WORKDIR /app
COPY package.json bun.lock ./
RUN bun install --frozen-lockfile
COPY elm.json ./
COPY src/client src/client
RUN bun run build

FROM oven/bun:1.4.5-slim

WORKDIR /app
COPY src/server src/server
COPY public public
COPY --from=build /app/dist dist

USER bun
ENV PORT=8080 NODE_ENV=production
EXPOSE 8080
CMD ["bun", "src/server/main.ts"]
