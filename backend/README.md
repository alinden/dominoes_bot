# Rated puzzles

The GitHub Pages frontend calls a Netlify Function which stores rated puzzles,
anonymous players, and first attempts in Postgres. The browser holds a random
guest credential in local storage. Clearing site data or switching browsers
creates a separate rating. The API verifies the move transcript against the
published puzzle version. The client has the solution to support instant
feedback, so this is a practice rating, without a competitive leaderboard.

Players and puzzles start at 1500 with rating deviation 350 and volatility
0.06. Each first attempt is one Glicko-2 update on both sides, with a solve
counting as a player win. A rating is provisional at deviation 120 or higher.
Player deviation grows during inactivity, at one additional rating period
per idle day after the first day. Puzzle deviation stays steady without
attempts. A retry of the same puzzle version counts as practice.

## Neon setup

Use a Bonefish database on a development branch first. Use the direct URL
to apply the migration and the pooled URL for the API and seed script.
Keep both in local environment variables or a private shell env file.

```sh
psql "$DATABASE_URL_UNPOOLED" -X -v ON_ERROR_STOP=1 -f backend/migrations/001_rated_puzzles.sql
npm --prefix backend ci
npm --prefix backend run seed
```

The seed script inserts the current catalog from the repository. It skips
existing puzzle versions so re-running it preserves ratings and attempts.

## Netlify setup

Run `netlify dev` from the repository root with the pooled `DATABASE_URL` and
`PUZZLE_ORIGINS=http://localhost:5173` in the environment. In another terminal,
run the existing Vite development server with the local API URL.

```sh
VITE_PUZZLE_API_URL=http://localhost:8888/.netlify/functions/puzzle-api npm --prefix web run dev
```

Make sure the frontend origin in `PUZZLE_ORIGINS` exactly matches the URL you
open, including its port. Multiple origins can be comma-separated.

For production, create a Netlify project for the API using this repository's
`netlify.toml`. Set the pooled `DATABASE_URL` in Netlify's Functions environment
and set `PUZZLE_ORIGINS=https://bonefishdominoes.com`. Apply the migration and
seed on the production branch before enabling the API. Build the GitHub Pages
frontend with `VITE_PUZZLE_API_URL` set to the deployed function URL. This URL
is public. Database connection strings belong only in the backend environment.
Without an API URL, the frontend uses its offline practice catalog.

The frontend sends simple POST requests with text bodies for puzzle loads and
attempt submissions. This keeps guest credentials out of URLs and avoids
a CORS preflight for each request. Offline play is practice and does not
submit ratings when connectivity returns.
