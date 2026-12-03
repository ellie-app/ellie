# Ellie: AWS → Cloudflare migration plan

Status: draft plan. Phases 1 and 2 (dependency upgrades) are done; the hosting phases are not started and the hosting
target is being reconsidered.

## 1. Summary

Move ellie-app.com off AWS (CloudFormation + CodePipeline/CodeBuild/CodeDeploy + EC2 ASG + ALB + CloudFront + Route 53 + SSM) onto Cloudflare:

- **Worker** at the edge: routing, static assets, compiled embed delivery, cron.
- **Cloudflare Containers** run the existing Phoenix app (upgraded) plus the native `elm` / `elm-format` binaries.
- **R2**: compiled embeds and the legacy-revision archive.
- **Managed Postgres** outside Cloudflare (Neon, Supabase, or PlanetScale Postgres). The schema depends on Postgres features D1 lacks.
- **GitHub Actions + `wrangler deploy`** replace the AWS pipeline. All existing IaC is deleted, not ported.

The dependency upgrade happens first and stands on its own. The current stack (Elixir 1.7 / OTP 21, Phoenix 1.3, Ecto 2, Distillery, Node 9, webpack 4) cannot be built on any maintained base image. Hosting is blocked on that work either way.

## 2. Why not a pure Workers app

| Constraint | Evidence | Consequence |
| --- | --- | --- |
| Backend is BEAM (Phoenix + Absinthe) | `mix.exs` | Workers can't run it. It needs a container, or a full TypeScript rewrite. |
| Compilation shells out to native Haskell binaries (`elm`, `elm-format`, `elm-package` 0.18) | `lib/elm/platform/local_19.ex`, `local_18.ex`, `lib/ellie/tasks/binstall.ex` | Needs a Linux process and a writable filesystem: Containers. |
| Per-user workspace state lives in memory and on local disk | `Ellie.Adapters.Workspace.Local` (GenServer + `.local_tmp/workspaces`) | The socket and `/r/workspace` must reach the same instance. AWS handled this with ALB sticky cookies (`templates/infra.yml` TargetGroup stickiness). |
| Embed builds live in an Agent and on local disk | `Ellie.Adapters.Embed.Local` | Breaks across instances and on container sleep (ephemeral disk). Move them to R2. |
| Postgres-specific schema: composite types (`elm_name`, `elm_version`, `elm_package`), arrays of composites, `pg_trgm` GIN indexes, plpgsql `id_generator()` | `priv/repo/migrations/*` | Keep Postgres. D1/SQLite would mean rewriting search, ID generation, and every custom Ecto type. |

A Workers-native rewrite is covered in §11 as a later option. It isn't needed to leave AWS.

## 3. Current AWS footprint → Cloudflare replacement

| AWS today | Purpose | Cloudflare / replacement |
| --- | --- | --- |
| Route 53 hosted zone | DNS for ellie-app.com | Cloudflare DNS (move nameservers) |
| ALB + HTTP→HTTPS listener + sticky target group | Ingress, TLS, stickiness | Worker route on `ellie-app.com/*`, "Always Use HTTPS", shard routing in the Worker |
| CloudFront (`CDN_DOMAIN_NAME`, `static_url`) | Static asset CDN | Workers Static Assets on the same origin. `static_url` goes away. |
| EC2 ASG (2–4 × t3.micro, Amazon Linux, systemd unit) | App hosts | Cloudflare Containers, named shard instances |
| CodePipeline / CodeBuild (`buildspec.yml`, `scripts/build`) / CodeDeploy (`appspec.yml`, `scripts/*`) | CI/CD | GitHub Actions: test → build image → migrate → `wrangler deploy` |
| SSM Parameter Store (fetched by `aws` CLI in `rel/config/prod.exs`) | Secrets | Worker secrets passed to the container as env vars, read in `config/runtime.exs` |
| `DATABASE_URL` (Postgres, location unknown: see Phase 0) | Data | Managed Postgres with `pg_trgm` and plpgsql |
| S3 behind `d10mybsezhhof0.cloudfront.net/revisions` | Legacy 0.18 revisions, lazily mirrored into Postgres | One-time backfill into Postgres, archive copy in R2, then delete the lazy-mirror code path |
| Quantum `global: true` jobs | Search reload, cleanup | Cron Trigger for search reload. Local cleanup stays in-process. Drop the Sentry log cleanup. |
| `www.` redirect plug, cookie-clearing plug | Edge behavior | Cloudflare redirect rule (or the Worker). Keep the cookie plug until stale cookies are gone. |

## 4. Target architecture

```mermaid
flowchart LR
  B[Browser] --> W[Worker ellie]
  W -->|/assets/*| SA[Static Assets]
  W -->|/r/embed/:id| R2[(R2 ellie-embeds)]
  W -->|token-hashed: /api/sockets, /r/workspace| C0[Container shard-0]
  W -->|token-hashed| C1[Container shard-1]
  W -->|everything else| C0
  CR[Cron Trigger] --> W
  C0 --> PG[(Managed Postgres)]
  C1 --> PG
  C0 -->|upload embed.js| R2
  C1 -->|upload embed.js| R2
  C0 --> PKG[package.elm-lang.org]
  C1 --> PKG
```

### Routing rules (Worker)

| Path | Handler | Notes |
| --- | --- | --- |
| `/assets/*` | Static Assets | `_headers` sets `Access-Control-Allow-Origin: *`. Hashed filenames get `immutable` caching. Unknown hashed asset → 404 (matches `PageController.assets_fallback`). |
| `/r/embed/:id` | R2 `embeds/v1/<id>/embed.js` | `cache-control: public, max-age=600`, `etag: W/<id>`. On a miss, proxy to a container (it returns 404 as today). |
| `/api/sockets/websocket?token=T` | `shard(hash(T))` | Phoenix JS sends `params.token` as a query param (`assets/src/Network/Absinthe/Socket.js`). |
| `/api/sockets/websocket` (no token, embed page) | any shard | `run_embed` and the `embed` subscription share one socket. Output goes to R2, so any shard works. |
| `/r/workspace?token=T` | `shard(hash(T))` | Same hash as the socket, so it reaches the instance holding the build. |
| `/api` (HTTP GraphQL), `/oembed`, `/healthz`, HTML routes | any shard | Stateless apart from Postgres. |
| `www.*` | 301 to apex | Moved out of `EllieWeb.Plugs.Redirect`: behind the Worker, `conn.scheme` is `http`. |

Shard key: FNV-1a of the raw token string, modulo `SHARD_COUNT`. The Worker doesn't need to verify the Phoenix token; it only needs a stable key. Changing `SHARD_COUNT` remaps live workspaces. Clients then hit a cold workspace and `attach_to_workspace` rebuilds it, which is the same effect as an ASG instance replacement today.

## 5. Phases

```mermaid
flowchart LR
  P0[0 Discovery] --> P1[1 Backend deps]
  P0 --> P2[2 Frontend build]
  P1 --> P3[3 Container image]
  P2 --> P3
  P1 --> P4[4 State changes]
  P3 --> P5[5 Worker + wrangler]
  P4 --> P5
  P5 --> P6[6 Data + DNS cutover]
  P6 --> P7[7 Decommission AWS]
```

### Phase 0: Discovery and decisions (blocking)

- [ ] Find where production Postgres runs (the SSM `/<app>-<env>/DATABASE_URL`). Record version, size, row counts for `revisions`, `redirects`, `searchable_packages`, and installed extensions.
- [ ] Confirm ownership of the legacy bucket behind `d10mybsezhhof0.cloudfront.net` and count its objects.
- [ ] Export the current SSM parameters: `SECRET_KEY_BASE`, `DATABASE_URL`, `SENTRY_DSN`, `SENTRY_API_KEY`. **`SECRET_KEY_BASE` must be carried over unchanged.** Workspace tokens are `Phoenix.Token`s with `max_age: :infinity`, held in users' localStorage.
- [ ] Check whether Elm 0.18 still works end to end. The `elm-platform` 0.18.0-exp GitHub asset still exists, but 0.18 package installs from package.elm-lang.org may no longer resolve. This decides whether legacy 0.18 embeds keep compiling (see §9).
- [ ] Pull traffic numbers (requests per day, concurrent sockets, compiles per hour) from ALB/CloudWatch to size shards.
- [ ] Choose a Postgres provider (§9).

### Phase 1: Backend dependency modernization (done)

Goal: the app builds and passes smoke tests on current Elixir/OTP with no AWS assumptions. This phase is valuable even before the hosting move.

| Dependency | Now | Target | Notes |
| --- | --- | --- | --- |
| Elixir / OTP | 1.7.2 / 21 | 1.20.x / newest OTP it supports | `.tool-versions`, `mix.exs` `elixir: "~> 1.20"`. `use Mix.Config` → `import Config`. |
| phoenix | ~> 1.3.2 | ~> 1.8 | `transport/3` in the socket → `socket "/api/sockets", Socket, websocket: [timeout: 45_000]` in the endpoint. `Supervisor.Spec` → child specs. `Phoenix.PubSub` 2 child `{Phoenix.PubSub, name: Ellie.PubSub}`. |
| cowboy 1 | ~> 1.0 | bandit ~> 1.15 | Phoenix 1.8 default adapter. |
| phoenix_html | ~> 2.10 | ~> 4.4, plus `phoenix_view ~> 2.0` | Keeps `use Phoenix.View` + `.eex` templates with minimal churn. |
| phoenix_ecto / Ecto 2 / postgrex | 3.2 / 2.x / any | phoenix_ecto 4.7, ecto_sql 3.15, postgrex 0.23 | `use Ecto.Repo, otp_app: :ellie, adapter: Ecto.Adapters.Postgres`. Custom types (`Elm.Ecto.*`, `PrettyId`, …) switch to `use Ecto.Type` (adds `embed_as/1`, `equal?/2`). Composite and array types are unchanged on the Postgres side. |
| absinthe / absinthe_plug / absinthe_phoenix | 1.4.13 / 1.4.4 / 1.4.3 | 1.12 / 1.6 / 2.1 | `Absinthe.Subscription` child `{Absinthe.Subscription, EllieWeb.Endpoint}`. Custom scalars must handle `%Absinthe.Blueprint.Input.Null{}`. Schema dump: `mix absinthe.schema.json --schema EllieWeb.Graphql.Schema priv/graphql/schema.json`. Diff the generated `schema.json` against the old one: elm-graphql codegen must produce the same Elm API. |
| dataloader | ~> 1.0.0 | ~> 2.1 | Used only in `graphql/loaders/ecto.ex`. |
| poison | ~> 3.1 | jason ~> 1.4 | Endpoint `json_decoder`, `Data.Json*`, platform parsers. |
| httpoison | ~> 1.1 | req ~> 0.7 | `Elm.Platform.Local` (search, docs), legacy mirror. Req's `aws_sigv4` option also covers the R2 uploads in Phase 4. |
| porcelain + goon (32-bit `goon_linux_386`) | 2.0.3 (unmaintained since 2019) | remove | `System.cmd/3` with `cd:`. Stdin users: `elm init` → write `elm.json` directly (`Local19.default_project/0` already exists, unused). `elm install` → `sh -c "yes \| elm install …"`. `elm-format --stdin` → temp file or `ExCmd` if streaming is wanted. Drops the multilib and goon download. |
| distillery | ~> 2.0.10 | remove → `mix release` | Delete `rel/`. Migrations via an `Ellie.Release.migrate/0` module (the standard Phoenix release pattern), replacing `Ellie.Tasks.Migrate` and the Distillery config provider. |
| quantum | ~> 2.2 (`global: true`) | ~> 3.5, local jobs only | `global` was removed in 3.x. Keep `CleanupWorkspaces` per instance. Search reload moves to Cron (Phase 4). `CleanupEmbeds` goes away with R2. |
| sentry | ~> 6.2.1 | ~> 14 | `Sentry.LoggerHandler` replaces `:error_logger.add_report_handler`. Delete `CleanupLogs`: it deletes issues via `SENTRY_API_KEY`, and Sentry retention already covers that. |
| phoenix_markdown | ~> 1.0 | remove | Only the terms/privacy pages use it. Render those `.md` files to static HTML once. |
| timex, sweet_xml | present | remove | No references in `lib/`, `config/`, or `test/`. |
| murmur | ~> 1.0 | ~> 2.0 | Workspace ETag hash. Check that `hash_x64_128/1` is unchanged. |
| combine | ~> 0.10 | keep | Already latest. |
| phoenix_live_reload | dev | ~> 1.7 | |

Other Phase 1 work:

- `config/runtime.exs` reads `DATABASE_URL`, `SECRET_KEY_BASE`, `SENTRY_DSN`, `PHX_HOST`, `PORT`, and the R2 credentials from env. Delete `rel/config/prod.exs` (shells out to `aws ssm`). Remove `static_url`.
- Remove the startup `Task` that runs `Search.reload/0` on every boot. With scale-to-zero containers it would run on every cold start.
- `Elm` supervisor and `Ellie` application: convert to child specs.
- Local dev: `compose.yaml` with `postgres:17` replaces "install Postgres 9.6 + `createuser -s postgres`". Update `README.md`, `Makefile`, and `scripts/bootstrap`.
- Smoke suite (new, used again in Phases 5 and 6): a script that runs authenticate → open socket → `attachToWorkspace` → `compile` → GET `/r/workspace` → `createRevision` → load `/embed/:id` → `runEmbed` → GET `/r/embed/:id` → `packageSearch` → `formatCode` → GET `/oembed?url=…` → old-style `/:project/:n` redirect. Point it at any base URL.
- Token compatibility test: verify a token signed by the current production build (Phoenix 1.3) with the upgraded `EllieWeb.Token.verify/1`. If the format changed, add a fallback verifier.

### Phase 2: Frontend build modernization (done)

| Item | Now | Target | Notes |
| --- | --- | --- | --- |
| Node | 9.7.1 (`.nvmrc`) | 24 LTS | webpack 4 doesn't run on modern Node without the OpenSSL legacy flag. |
| Bundler | webpack 4 + 10 loaders/plugins | Vite (+ `vite-plugin-elm`) | Done: the placeholders are replaced in the compiled Elm output by a Vite `postprocess` hook. Output goes to `priv/static` with a Phoenix-format `manifest.json`. |
| `phoenix` (JS) | 1.3.0 | match server (1.8.x) | Needed for the V2 socket serializer. `@absinthe/socket` 0.2.1 is still the latest. |
| `@dillonkearns/elm-graphql` CLI | ^3.2.0 + vendored `assets/vendor/Graphql` | keep 3.x in this migration | 4.x changes the generated API and needs the vendored lib replaced. Do it as a separate change. |
| CodeMirror | `github:tbash/CodeMirror#prebuild` fork | `codemirror@5` from npm | npm 5.x ships prebuilt `lib/`, which is what the fork existed for. CodeMirror 6 is a rewrite: out of scope. |
| `opbeat-js` | 3.1.4 | remove | Opbeat was shut down. Optionally replace with `@sentry/browser`. Remove `Ellie/Opbeat.{elm,js}` and the `OPBEAT_*` defines. |
| `sw-toolbox`, `Pages/Editor/ServiceWorker.js` | present | remove | Nothing registers it (no `serviceWorker.register` in `src/`). Dead code. |
| `@webcomponents/custom-elements`, `newless`, Babel ES5 | present | remove | Target evergreen browsers. Native custom elements need no ES5 class shim. |
| `jszip` | 3.1.5 | ^3.10 | |
| `elm` (npm) | ^0.19.1-3 | pin `0.19.1-5` | The editor's own `elm.json` stays on 0.19.1. Moving it to 0.19.2/0.19.3 (released 2026) is a separate decision (§9). |
| `elm-format` | ^0.8.2 | 0.8.8 | Also update the server-side elm-format binary pinned in the image. |

The HTML shells (`editor.html.eex`, `embed.html.eex`) currently read `static_url` and the digest manifest. Phoenix keeps rendering them in this migration and reads the Vite manifest bundled into the image. Moving the shells to the Worker is §11.

### Phase 3: Container image

Multi-stage `Dockerfile` at the repo root, `linux/amd64`:

1. **builder**: `hexpm/elixir:<1.20.x>-erlang-<otp>-debian-<codename>`: `mix deps.get --only prod`, `mix compile`, `mix release`.
2. **assets**: `node:24`: `npm ci && npm run graphql && npm run build`. The GraphQL codegen needs `priv/graphql/schema.json` from the builder stage.
3. **tools**: download and verify pinned `elm` 0.19.1, `elm-format` 0.8.x, and (if kept) the 0.18 `elm-platform` + `elm-format` 0.7. Build `libsysconfcpus` from source. Pre-warm `ELM_HOME` by compiling a throwaway project that depends on the most-used packages (elm/core, browser, html, json, http, svg, time, url, random, rtfeldman/elm-css, …). Container disk is wiped on every sleep, so without this the first compile on each cold start re-downloads packages.
4. **runtime**: `debian:<codename>-slim` + `ca-certificates`, `libstdc++`, `libncurses` (for elm), the release, `/opt/elm/bin`, and the warm `ELM_HOME`. `Local18`/`Local19` `base_path/0` currently hard-code `priv/bin/<version>`. Make it configurable (`config :ellie, Elm, bin_dir: …`). `HOME`, `ELM_HOME`, and the workspace root point at a writable dir. `RELEASE_DISTRIBUTION=none`: no clustering, and the hard-coded Distillery cookies go away.

`binstall` (mix task, release command, CodeDeploy hook) goes away. Binaries live in the image.

Done when `docker run` with a local Postgres passes the Phase 1 smoke suite.

### Phase 4: State changes for multi-instance, ephemeral hosting

1. **Embeds → R2.** `Ellie.Adapters.Embed.R2` replaces `Embed.Local`:
   - `compile/1` first checks R2 for `embeds/v1/<id>/embed.js` (→ `{:finished, nil}`) or `embeds/v1/<id>/error.json` (→ `{:finished, error}`). Otherwise it compiles in a temp dir, uploads, then publishes the subscription event.
   - Keep the in-process `:working` map, so a shard doesn't start a second compile of the same revision.
   - `result/1` is no longer used by HTTP: the Worker serves `/r/embed/:id` straight from R2. Drop `CleanupEmbeds` and the `Agent`.
   - Revisions are immutable, so each embed compiles once ever instead of once per instance per 30 minutes.
   - Upload path: R2's S3 API via Req `aws_sigv4`, with a bucket-scoped token. Alternative with no credentials: the container's Durable Object intercepts outbound HTTP (`ctx.container.interceptOutboundHttp`) and writes through an R2 binding.
2. **Search reload → Cron Trigger.** The Worker's `scheduled` handler (every 15 min) calls `POST /internal/jobs/reload-search` on `shard-0` with a shared-secret header. Add that route and its auth plug.
3. **Legacy revisions.** Run a one-time backfill that walks the legacy bucket and inserts every revision + redirect through the existing `mirror_from_s3` logic. Copy the raw JSON into R2 `legacy-revisions/` as an archive. Then delete `mirror_from_s3`, `legacy_revisions_endpoint`, and `strip_utf`. The old-URL redirect becomes a pure DB lookup.
4. **Workspaces** stay in memory and on local disk on their shard. `CleanupWorkspaces` stays a local Quantum job.
5. **Package docs cache** (`:dets` in `priv/docs_table`): keep it as an ephemeral local cache, but move it out of the release's `priv/` to the same writable data dir as workspaces. It refills from package.elm-lang.org after each cold start.

### Phase 5: Worker and wrangler config

New `cloudflare/` directory (TypeScript, its own `package.json`, `wrangler.jsonc`). Sketch, to be checked against the current Containers API at implementation time (it is still changing, e.g. the `durable_object` scheduling policy):

```jsonc
{
  "name": "ellie",
  "main": "src/index.ts",
  "compatibility_date": "2026-12-01",
  "assets": { "directory": "../dist", "binding": "ASSETS", "run_worker_first": true },
  "containers": [
    { "class_name": "EllieApp", "image": "../Dockerfile", "instance_type": "basic", "max_instances": 4 }
  ],
  "durable_objects": { "bindings": [{ "name": "APP", "class_name": "EllieApp" }] },
  "migrations": [{ "tag": "v1", "new_sqlite_classes": ["EllieApp"] }],
  "r2_buckets": [{ "binding": "EMBEDS", "bucket_name": "ellie-embeds" }],
  "triggers": { "crons": ["*/15 * * * *"] },
  "vars": { "SHARD_COUNT": "2", "PHX_HOST": "ellie-app.com" },
  "routes": [{ "pattern": "ellie-app.com/*", "zone_name": "ellie-app.com" }, { "pattern": "www.ellie-app.com/*", "zone_name": "ellie-app.com" }],
  "observability": { "enabled": true }
}
```

```ts
import { Container, getContainer } from "@cloudflare/containers";

export class EllieApp extends Container<Env> {
  defaultPort = 4000;
  sleepAfter = "30m";
  enableInternet = true; // DB, package.elm-lang.org, Sentry, R2
  constructor(ctx: DurableObjectState, env: Env) {
    super(ctx, env);
    this.envVars = {
      PORT: "4000", PHX_HOST: env.PHX_HOST, SECRET_KEY_BASE: env.SECRET_KEY_BASE,
      DATABASE_URL: env.DATABASE_URL, SENTRY_DSN: env.SENTRY_DSN,
      R2_ACCESS_KEY_ID: env.R2_ACCESS_KEY_ID, R2_SECRET_ACCESS_KEY: env.R2_SECRET_ACCESS_KEY,
      INTERNAL_JOB_SECRET: env.INTERNAL_JOB_SECRET,
    };
  }
}
// fetch(): apply the §4 routing table: ASSETS for /assets/*, EMBEDS for /r/embed/:id,
//   getContainer(env.APP, `shard-${fnv1a(token) % SHARD_COUNT}`) for token-bearing paths,
//   shard-0 (or a request-hashed shard) for the rest.
// scheduled(): POST /internal/jobs/reload-search on shard-0.
```

- Secrets via `wrangler secret put` (`SECRET_KEY_BASE`, `DATABASE_URL`, `SENTRY_DSN`, R2 keys, `INTERNAL_JOB_SECRET`).
- Container readiness: the `Container` class waits for `defaultPort`. Keep `/healthz` for manual checks.
- `wrangler dev` runs the container locally through Docker. Run the smoke suite against it.
- Sizing: start with `basic` (¼ vCPU, 1 GiB, 4 GB disk), comparable to the t3.micro baseline today. Move to `standard-1` or a custom type if compile p95 regresses. Pool size × shard count must stay under the provider's connection limit (current prod `pool_size: 5`).

### Phase 6: Data migration and cutover

1. Provision Postgres. Enable `pg_trgm` (plpgsql is built in). Run migrations from CI, or `pg_restore` the schema with the data.
2. Dry run: `pg_dump -Fc` from current prod → restore to the new DB → run the smoke suite against a `*.workers.dev` or staging hostname that points at it.
3. Lower the Route 53 TTLs. Add the zone to Cloudflare and import the records. Keep the Cloudflare records DNS-only (grey cloud) toward the ALB at first, so the nameserver change itself changes nothing.
4. Switch nameservers to Cloudflare and wait for propagation. Still served by AWS.
5. Cutover window (revisions are append-only, so a short write freeze is enough):
   - Scale the ASG to 0, or block `createRevision`.
   - Final `pg_dump` → restore. Alternatively, copy only rows where `revisions.id > max(id)` from the dry run, plus `redirects`.
   - Attach the Worker routes to `ellie-app.com/*` and `www.ellie-app.com/*`, then run the smoke suite against prod.
6. Rollback: detach the Worker routes and point DNS back at the ALB. Revisions created after cutover then need copying back. Keep AWS intact for ~2 weeks.

### Phase 7: Decommission and cleanup

- Delete `templates/`, `scripts/cfn`, `scripts/{build,unpack,postunpack,stop,start,migrate,healthz,binstall}`, `appspec.yml`, `buildspec.yml`, `rel/`, and the `release`/`image` Makefile targets. Rewrite the README "Production" section for wrangler + GitHub Actions.
- Run `scripts/cfn destroy` (both stacks, S3 artifact bucket versions, log groups), the old Postgres, the legacy-revision bucket and CloudFront distribution (after the R2 archive is verified), the SSM parameters, and the Route 53 zone.
- GitHub Actions on push to `master` / tags: `mix test` → `npm run build` → run migrations against `DATABASE_URL` (CI secret) → `wrangler deploy` (builds and pushes the image to Cloudflare's registry). A deploy restarts container instances and drops open sockets. The client reconnects and re-attaches, same as an ASG rolling update today.

## 6. Cost sketch

Estimated from published Containers pricing (Dec 2026). Not measured.

| Item | Monthly |
| --- | --- |
| Workers Paid plan | $5 |
| `basic` instance, always on (1 GiB, 4 GB disk, ~20% of ¼ vCPU) | ≈ $9–10 each |
| `standard-1` instance, always on (4 GiB, 8 GB disk) | ≈ $30 each |
| R2 (embeds + archive, low GB) | ≈ $0–1 |
| Managed Postgres | provider-dependent (≈ $0–25 at this size) |

With `sleepAfter`, idle shards cost nothing. A cold start costs BEAM boot plus the first DB connection (seconds).

## 7. Risks

| Risk | Impact | Mitigation |
| --- | --- | --- |
| Phoenix.Token format differs between Phoenix 1.3 and 1.8 | Every returning user's stored token fails verification | Phase 1 compatibility test. If it fails, add a fallback verifier or have the client re-`authenticate` on a socket connect error (check current client behavior). |
| Absinthe 1.4 → 1.12 changes the introspection output | Elm codegen changes and the frontend breaks to compile | Diff `schema.json`. Adjust the schema (nullability, scalar names) to keep the generated Elm API identical. |
| Elm 0.18 package installs are dead upstream | Legacy 0.18 embeds can't compile | Phase 0 check. Fallback options in §9. |
| Long-lived WebSockets vs. container `sleepAfter` / rollouts | Sockets dropped mid-session | Check in `wrangler dev` and staging that a proxied socket keeps the instance alive. Heartbeat is 30s, timeout 45s. |
| Shard placement is global, not per-user | Higher latency for users far from where a shard started | Acceptable at Ellie's scale. Revisit with location hints or per-region shard names if needed. |
| Cold `ELM_HOME` after sleep | Slow first compile per instance | Warm cache baked into the image (Phase 3). |
| `elm` RTS sees the wrong CPU count inside the microVM | Slow or thrashing compiles | Keep `sysconfcpus --num 1` as today. |

## 8. Out of scope

- Supporting the Elm 0.19.2 / 0.19.3 compilers in the editor (new feature, touches `Elm.Platform.Local`, `Elm.Version` matching, and the UI version picker).
- elm-graphql 4.x, CodeMirror 6.
- Rewriting the backend in TypeScript (§11).

## 9. Decisions needed (proposed defaults)

| Decision | Default | Alternatives |
| --- | --- | --- |
| Postgres provider | **Neon** (serverless Postgres, `pg_trgm` supported, branchable for staging) | Supabase; PlanetScale Postgres; keep the existing DB if it is already outside AWS |
| Elm 0.18 legacy embeds | Keep if the Phase 0 check passes. Otherwise precompile all 0.18 embeds once from the AWS hosts into R2 before shutdown, then drop 0.18 from the image. | Show a "legacy revision, open to upgrade" message instead of compiling |
| Shard count / size | 2 × `basic` | 1 × `standard-1`, or a custom instance type |
| Error reporting | Keep Sentry (server and browser) | Workers Logs / observability only |
| Where HTML shells render | Phoenix (in container) | Worker + HTMLRewriter (§11) |

## 10. Order of work and acceptance

| Phase | Done when |
| --- | --- |
| 0 | The §9 decisions are recorded. DB location, size, and legacy bucket are known. Secrets are exported. |
| 1 | `mix test` is green on Elixir 1.20. The smoke suite passes locally against compose Postgres. The token compat test passes. |
| 2 | `npm run build` on Node 24 produces `dist/assets/*` + manifest. The editor and embed work locally. |
| 3 | The image runs standalone and passes the smoke suite. Image size is under the `basic` disk (4 GB). |
| 4 | Embed compile writes to R2, a second shard serves the cached result, and the legacy backfill row counts match the bucket. |
| 5 | `wrangler dev` and a staging hostname pass the smoke suite, including socket + `/r/workspace` stickiness with `SHARD_COUNT=2`. |
| 6 | Prod on Cloudflare passes the smoke suite. Error rate and compile latency are at or below the AWS baseline for 1 week. |
| 7 | No AWS resources remain. The AWS-only files are deleted from the repo. |

## 11. Later: moving more onto Workers

Once on Cloudflare, these pieces can leave the container one at a time. Each step shrinks what the container does, down to a pure compile sandbox:

1. **HTML shells + oEmbed in the Worker.** Serve `editor.html` / `embed.html` from static assets and inject the oEmbed `<link>` with HTMLRewriter. Page loads then never wake a container.
2. **Read-only GraphQL (`revision`, `packageSearch`, `packages`) in the Worker** via Hyperdrive → Postgres, with edge caching for immutable revisions.
3. **Sockets in Durable Objects, one per workspace.** A DO holds the subscription socket and calls a stateless compile container (`getContainer(env.COMPILER, workspaceId)`), which puts `build.js` in R2. That removes the sharding and the in-memory workspace state.
4. At that point the Elixir app has nothing left to do. The remaining container is `elm` + `elm-format` behind a tiny HTTP wrapper.
