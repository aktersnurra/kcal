# kcal

`kcal` is an authenticated [MCP](https://modelcontextprotocol.io) nutrition ledger for meals, manual weigh-ins, and optional imported Withings weight measurements.

It is a single OCaml binary serving JSON-RPC over HTTP, backed by SQLite. Bearer tokens are verified against an OIDC issuer; every tool call is scoped and isolated per user.

## Status

Personal project, running in production for a single user. The design is documented under `docs/superpowers/`, but there is no stability guarantee and no release process — treat it as reference rather than something to depend on.

## Building

Requires OCaml 5.2 or newer (developed on 5.5) and [opam](https://opam.ocaml.org). The build targets a native FreeBSD jail using `eio_posix`; Linux works for development and tests and is the only platform CI verifies.

```sh
opam install --deps-only --with-test .
dune build @all
dune runtest
dune build @fmt   # needs ocamlformat 0.29.0 (opam install --deps-only --with-dev-setup .)
```

`dune build @all` also compiles the MCP App pages to JavaScript with js_of_ocaml and embeds them in the binary; no Node.js toolchain is involved.

## Running

```sh
kcal migrate        # apply SQL migrations
kcal serve          # start the HTTP listener
kcal sync-withings  # reconcile connected Withings accounts
```

Settings come from the environment (copy `.env.example`); a command-line flag of the same name (e.g. `--database-path`) overrides its environment variable. Each command requires only what it uses:

- `migrate`: `KCAL_DATABASE_PATH`.
- `serve`: additionally `KCAL_PUBLIC_BASE_URL`, `KCAL_OIDC_ISSUER`, `KCAL_OIDC_AUDIENCE`; `KCAL_LISTEN_ADDRESS` defaults to `127.0.0.1:8080`. Withings is disabled when all three Withings settings are empty; a partial set is rejected.
- `sync-withings`: the database path plus all three Withings settings.

Configuration errors name the offending setting but never print its value.

`KCAL_PUBLIC_BASE_URL` is an absolute HTTPS URL, optionally with a deployment path; the protected MCP resource is `BASE/mcp`. `KCAL_OIDC_AUDIENCE` is the expected token audience and is independent of that URL, so an opaque ID such as `kcal` is valid. `KCAL_LISTEN_ADDRESS` is a private listener — a reverse proxy such as Caddy is expected to own public TLS, and the service is expected to run under a supervisor such as FreeBSD `rc.d`. Provisioning and deployment live outside this repository.

Migrations are forward-only and run when the database is opened. The database uses SQLite write-ahead logging, so recent writes can live in `<database>-wal` beside the main file: back up with `sqlite3 <database> ".backup <copy>"`, or stop the service first, rather than copying the main file alone. Back up before upgrading.

## Architecture

- `lib/` — the library, one dune library per layer. Each layer may use only the layers listed before it, and the build rejects anything else:
  - `kernel/` — identifiers, errors, dates and times, nutrition values
  - `domain/` — users, meals, products, weigh-ins, goals, summaries, context, Withings connections
  - `infrastructure/` — token encryption (`Secret`) and the Withings API client (`Withings`), behind the transport the edge supplies
  - `store/` — SQLite: `Sqlite_db` (the connection and shared query helpers) under one `Store_*` module per aggregate, gathered by `Store_sqlite`, plus migrations and search queries
  - `application/` — `Service` and the Withings OAuth, sync and integration flows
  - `ui_pages/` — the MCP App pages as strings, generated at build time from `ui/` by `tools/embed_pages.ml`
  - `mcp/` — MCP argument parsing, JSON, schemas, resources and dispatch; may not use `store/`
  - `edge/` — HTTPS, OIDC, auth, the Withings transport, config, logging and the HTTP adapter; may not use `store/`

  `lib/dune` defines the `kcal` library, which re-exports all seven for `bin/` and `test/`.
- `bin/kcal.ml` — CLI entry points (`serve`, `migrate`, `sync-withings`)
- `migrations/` — forward-only SQL migrations
- `ui/` — the MCP App pages, in OCaml compiled with js_of_ocaml and rendered with [vdom](https://github.com/LexiFi/ocaml-vdom); see [MCP App](#mcp-app)
- `test/` — Alcotest suites; the store and HTTP layers are tested against real SQLite

Domain logic is kept free of I/O: the Withings HTTP transport is injected as a record of functions (`Withings.request`), so the client is tested without a network.

## OAuth discovery

`GET /.well-known/oauth-protected-resource` (and, for a deployment path, `/.well-known/oauth-protected-resource/<path>/mcp`) publishes RFC 9728 protected-resource metadata for the resource `$KCAL_PUBLIC_BASE_URL/mcp`. It advertises the `ledger:read`, `ledger:write`, and `withings:manage` scopes. MCP clients use this metadata to discover the authorization server.

## Logging

`kcal` logs to stderr through [`logs`](https://erratique.ch/software/logs), with one line per event: a UTC timestamp, level, source name (e.g. `kcal.http`, `kcal.mcp`, `kcal.oidc`, `kcal.withings.sync`, `kcal.withings.transport`, `kcal.store`), and message. HTTP request lines and MCP call outcomes are always logged, and every `tools/call` that reaches the server adds a `kcal.mcp.tools` line with the tool name, JSON-RPC `request_id`, argument keys (never values) and outcome (`ok`; `tool_error` with `stage=arguments` or `stage=service` and an error code; `rpc_error` with its code; or `forbidden` with the missing scope), including calls rejected before any business logic runs. A tool call with no such line never reached kcal's JSON-RPC handling: it was refused earlier (see the `kcal.http` line for its status, e.g. 401 or 415) or never arrived; OIDC discovery/verification failures, Withings OAuth, transport and sync failures, and unexpected SQLite errors are logged with enough detail to diagnose them without ever including tokens, secrets, or credentials.

Set `KCAL_LOG_LEVEL` to `debug`, `info` (default), `warning`, `error`, or `quiet` to control verbosity.

## MCP tools

`query_meals` and `query_weights` accept `from`/`to` (RFC 3339 UTC timestamps, inclusive) and `limit` (default 100, max 500) to scope a query instead of relying on `limit` alone; results are ordered oldest first. Every tool's JSON schema (via `tools/list`) now carries a description of its parameters, including this.

Responsibilities are split: the LLM interprets food and estimates nutrition; kcal stores meals, products, goals and history, and does only deterministic arithmetic (scaling a product to a quantity, aggregation).

Start a conversation with `get_context()`: goals, today's intake against today's target (`remaining_kcal`, `remaining_protein_g`), the eating window (`open`, `closes_at`/`opens_at`, `hours_since_last_meal`), the latest weight, the last 7 complete days against targets, the 28 complete days' weight trend, progress to the target weight and implied maintenance, and up to five recently eaten products.

Goals:

- `set_goals(timezone?, weekday_calorie_target_kcal?, weekend_calorie_target_kcal?, protein_target_g?, eating_window_start?, eating_window_end?, target_weight_kg?, notes?)` — requires `ledger:write`; a partial update that returns all goals. An omitted field keeps its current value and `null` removes an optional goal (`protein_target_g`, the eating window as both ends, `target_weight_kg`, `notes`); `timezone` and the calorie targets cannot be removed. The first call, before any goals exist, must give `timezone` and both calorie targets. Weekend is Saturday and Sunday. The eating window is two local `HH:MM` times (12:00–20:00 for 16:8; an end before the start crosses midnight). The goals' `timezone` becomes the default for every calendar-day tool. `notes` (up to 2000 characters) is the user's own context for the goals, such as why, how strict, and what matters most; the server stores it and `get_context` returns it, so the agent reads it before advising.

Reusable nutrition references:

- `save_product(name, basis, calories_kcal, protein_g, source, basis_quantity?, basis_unit?, carbs_g?, fat_g?, id?)` — requires `ledger:write`. Omit `id` to create at `version` 1; supply it to replace your existing reference **in full**, preserving its id and creation time and incrementing `version`. Omitted optional fields become `null`, not unchanged. `basis_quantity` and `basis_unit` (together, e.g. 40 and `g`) make the basis structured so meals can be logged by quantity. Unknown or foreign ids return not found. Saving never rewrites meals.
- `correct_meals_from_product(product_id, reason, dry_run?)` — requires `ledger:write`. When an earlier version was wrong (a misread label, say), rescales the live meal items logged from earlier versions to the current one by their logged quantity, recording a revision with `reason` on each. `dry_run` defaults to true and only lists the items, with their meals and before/after values. Items logged in a different unit than the current version's (say g, now per scoop) are listed under `skipped` and left alone, since their quantity cannot be reinterpreted. A changed recipe should leave old meals alone, so don't run it then.
- `search_products(query, limit?)` — requires `ledger:read`; returns `{ "products": [...] }` with full references, ranked by relevance then name and id. Default limit 100, range 1–500.
Meals:

A meal is an occasion: when something was eaten (`eaten_at`) and an optional `label` such as lunch. What was eaten are its items, each with its own nutrition estimate and that estimate's provenance (`estimate_source`, `confidence`, `notes`). A meal's `calories_kcal`, `protein_g`, `carbs_g` and `fat_g` are the sums of its items and are never stored; grams are kept at full precision but shown to 0.1 g in every meal, item and daily total, and kcal are whole numbers; a plate estimated as a whole is a meal with one item. `meal_count` in the daily tools counts occasions, not items.

- `record_meal(items, eaten_at?, label?, idempotency_key?)` — each item is either `description`, `calories_kcal`, `protein_g` (plus optional macros), or `product_id` and `quantity` in the product's `basis_unit`. The two shapes are told apart by `product_id`, without a type tag. A product item's kcal (rounded) and macros are scaled from the product's current version, `description` defaults to its name and `estimate_source` to its source, and the item records `product: {product_id, product_version, quantity, unit}`. Items always store their own values, so later product changes never alter them. An optional `idempotency_key`, new for each meal, makes retries safe: repeating the same request with the same key returns the meal already recorded with `replayed: true` (even if a product it named has changed since), while the same key with different content, or the key of a deleted meal, is rejected.
- `update_meal(id, eaten_at?, label?)` changes the occasion (at least one field); `delete_meal(id)` removes it with its items.
- `add_meal_item(meal_id, item)` adds something eaten; `delete_meal_item(id)` removes one, but a meal keeps at least one item. A removed item and its revisions are no longer returned.
- `update_meal_item(id, …, quantity?, reason?)` corrects an item's estimate (at least one field) and keeps its previous values as a revision, with the optional reason. For an item from a product, `quantity` changes the amount: the item is rescaled from its own values and stays linked to the same version. Changing calories or a macro by hand detaches the product link, since the values no longer follow from the product.
- `get_meal(id)` returns the meal with each item's `revisions`, oldest first: each has `revision`, `revised_at`, `reason` and the `previous` values, including the original estimate and its `estimate_source`, `confidence` and `notes`.
- `query_meals(from?, to?, limit?, search?)` also accepts string or nonempty string-array search over item descriptions, estimate sources, and notes before date bounds and limit; a meal matches when any of its items does and ranks by its best item. Its output remains `{ "meals": [...] }`. `query_weights` does not accept search; it returns `{ "weights": [...], "target_weight_kg" }`, the goal's target weight or null.

Search accepts a string or nonempty array of plain-text alternatives, scoped to the authenticated user. For example, `search_products({query: ["vassleprotein", "whey protein"], limit: 5})` or `query_meals({search: ["kyckling ris", "chicken rice"]})`. Words from all alternatives are OR-matched, independent of order; partial overlap is allowed. Duplicate words do not add weight or duplicate records. Results use FTS5 BM25 ascending, with stable ties by product name/id or meal eaten_at/id. Owner/date/deleted filters apply before the final limit. Product search matches name, basis, and source; meal search matches item description, estimate source, and notes.

Queries use SQLite's actual unicode61 tokenizer, matching the document indexes, through private connection-local TEMP tables on the existing service database connection. Query rows are cleared after compilation; the tables are reused until the connection owner closes it. Unicode spaces and dashes separate independent OR terms. SQLite unicode61 folds Swedish case while preserving diacritics: `BRÖD` matches `bröd`, not `brod` or `Polarbröd`. There is no automatic translation, stemming, synonym, typo, or prefix matching. Quotes, apostrophes, hyphens, FTS operators, and wildcard characters are plain text, not query syntax. Null, mixed arrays, empty arrays, blank alternatives, and ASCII punctuation-only alternatives are invalid; non-ASCII symbol-only input may simply return no matches. Omitting meal search keeps oldest-first behavior.

**Deployment requirement:** SQLite must include FTS5 with unicode61. Migration 004 creates and backfills external-content indexes and transactional maintenance triggers (migration 006 moves the meal index to items); there is no substring fallback. Migration 006 also needs `ALTER TABLE … DROP COLUMN` (SQLite 3.35+), and meals load their items through `json_each` (built in from 3.38). Local SQLite 3.53.4 supports all of these; the production FreeBSD build has not been verified.

For example, save `Whey 100` with `basis: "40 g"`, `basis_quantity: 40`, `basis_unit: "g"`, `calories_kcal: 150`, `protein_g: 31`, and `source: "label"`. For "my usual shake, 45 g instead of 40", call `search_products(query: "Whey 100")`, then `record_meal(items: [{product_id, quantity: 45}])`. A product without `basis_quantity`/`basis_unit` (e.g. "one portion") can still be found and scaled by the agent, which then records the values itself.

Aggregate tools avoid client-side arithmetic over raw records:

- `get_daily_series(from_date, to_date?, timezone?)` — one row per calendar date in a range (up to 366 days, oldest first): `date`, `calorie_target_kcal` (that day's weekday or weekend target, `null` without goals), `meal_count`, summed `calories_kcal`, `protein_g`, `carbs_g`, `fat_g`, plus `weigh_in_count` and `mean_weight_kg`, with the range and timezone echoed back. On a day with no meals, `meal_count` is 0 and the intake fields are `null`: nothing logged means unknown, not zero. `carbs_g`/`fat_g` are also `null` when no meal that day recorded that macro, and `mean_weight_kg` is `null` without a weigh-in. This is the time series of intake against weight.
- `get_summary(from_date, to_date?, timezone?)` — over a range, with the same fields for the equally long `previous_period` just before it:
  - `avg_calories_kcal` / `avg_protein_g` over the `logged_day_count` days with a meal (of `day_count`), in whole kcal and to 0.1 g;
  - with goals set: `calorie_target` gives `days_at_or_under` each day's weekday or weekend target and `avg_vs_target_kcal` in whole kcal (negative is under); `protein_target` gives `days_at_or_over`; `eating_window` gives `days_within`, the logged days whose meals all fell in the window; `target_weight` gives `target_kg`, `remaining_kg` and `weeks_to_target` at the current slope (`null` unless the trend heads toward it);
  - `weight_trend`: `null` without weigh-ins, `kind: "single_reading"` for one, or `kind: "trend"` with `first_kg`, `last_kg`, `change_kg`, `span_days` and a least-squares `slope_kg_per_week`;
  - `implied_maintenance`: `{"kcal": …}` (average intake minus the energy in the weight trend, at 7700 kcal/kg), or `{"kcal": null, "unavailable_reason": …}` with `no_intake_logged`, `no_weight_trend` or `weigh_in_span_too_short` (first and last weigh-in less than 7 days apart). It is only as reliable as the logging is complete.

Both take an optional `timezone` that defines where calendar days begin and end: a fixed UTC offset such as `+02:00`, or an IANA name from a built-in table of European zones with EU summer time (e.g. `Europe/Stockholm`). It defaults to the goals' timezone, else UTC. There is no tz database dependency, so other IANA names are rejected.

Every argument mistake comes back as a tool result with `isError: true` and an explanation that names the field and the fix, rather than a bare JSON-RPC "Invalid params": an unknown field (with the likely intended one, e.g. `kcal` → `calories_kcal`, and the allowed list), a missing or mistyped field, a malformed timestamp, id, date or limit, an unsupported timezone (listing the supported ones), a reversed or over-long range, an out-of-range value such as negative protein, or a product logged by quantity without a structured basis. Omitted `arguments` are treated as an empty object. Only a malformed JSON-RPC envelope is a protocol error.

## MCP App

kcal is also an [MCP App](https://github.com/modelcontextprotocol/ext-apps): hosts that support the `io.modelcontextprotocol/ui` extension render an interactive page beside a tool's result; other hosts ignore it and see the same results as before.

| Page | Resource | Opened by | What it shows | Actions |
| --- | --- | --- | --- | --- |
| Today | `ui://kcal/today` | `get_context`, `record_meal` | kcal left against today's target, protein, and the eating window counting down; opened by `record_meal`, it loads the day (`get_context`) and lists the meal just logged | — |
| Meal | `ui://kcal/meal` | `get_meal` | the meal's items, kept current: the card offers Claude a `refresh` tool | remove an item (`delete_meal_item`); the last item's removal deletes the meal (`delete_meal`) |
| Trends | `ui://kcal/trends` | `get_daily_series` | daily calories against each day's target | — |
| Weight | `ui://kcal/weight` | `query_weights` | the weigh-ins with their chart, and the change in blue when it heads for the target weight (`target_weight_kg` in the result), red when it heads away | remove a weigh-in (`delete_weight`) |

Each page answers one question, and one request shows at most one card: logging a weight (`record_weight`) and corrections (`update_meal`, the item tools, `get_weight`, `update_weight`) answer in text. The tools in the table carry `_meta.ui.resourceUri`; `resources/list` and `resources/read` serve the pages as `text/html;profile=mcp-app`. Each page is one self-contained HTML document with its script inline, so it needs no network access in the host's sandbox. Pages act only through the existing tools, with the user's own token and scopes, and after each action tell the model what changed with `ui/update-model-context`. Destructive actions ask for a second press, and a page sends one call at a time.

A card can't receive another tool's result, so the Meal card registers a tool of its own (MCP Apps view tools, `tools/list` and `tools/call` from host to page): after Claude changes a meal it calls the open card's `refresh`, and the card reads the meal again (`get_meal`) and answers with what it now shows, or that the meal was deleted. The meal tools' descriptions ask Claude to do this, and so does a second text block in each meal change's result ("If a meal card shows meal …, call that card's refresh tool now"). Once its meal loads, the card renames its tool's subject to that meal (`notifications/tools/list_changed`), so Claude can tell two open meal cards apart. Claude asks the user to approve the call unless they chose Always allow.

Code:

- `ui/core/` — pure page logic, native and tested with Alcotest and Hegel: decoding tool results, the host protocol session (`Ui_session`), actions (`Ui_action`), chart geometry, and each page's `update` returning effects
- `ui/bridge/` — the browser side: `postMessage` to the host, host theme and CSS variables, size reporting, timers
- `ui/kit/` — shared view components (hero, meter, row, buttons, charts, notices); `ui/shell.html` holds the styles, built on the host's CSS variables with light and dark fallbacks
- `ui/today/`, `ui/meal/`, `ui/trends/`, `ui/weight/` — one js_of_ocaml executable per page
- `ui/dev/` — a fake host for working on pages without Claude

To try a page in a browser:

```sh
dune build @ui/dev/harness
python3 -m http.server 8791 --bind 127.0.0.1 --directory _build/default/ui/dev
# open http://127.0.0.1:8791/host.html?fixture=today
```

Fixtures are in `ui/dev/fixtures.js` (`today`, `today-empty`, `meal`, `series`, `series-empty`, `weights`, `weights-empty`, `weight-logged`, `failure`); `&dark=1` switches the host theme and `&fail=1` makes every tool call fail. The harness logs each message between the page and the host to the browser console.

## Withings

Set `WITHINGS_CLIENT_ID`, `WITHINGS_CLIENT_SECRET`, and `KCAL_TOKEN_ENCRYPTION_KEY` to enable Withings in `kcal serve`; `kcal sync-withings` requires all three. The encryption key is exactly 64 hexadecimal characters (32 bytes); keep it secret and stable, since it encrypts access and refresh tokens at rest.

If you use `pass`, the entries are `withings/client_id` for `WITHINGS_CLIENT_ID`
and `withings/client_secret` for `WITHINGS_CLIENT_SECRET`.

Configure the Withings callback URL as `$KCAL_PUBLIC_BASE_URL/withings/callback` and webhook URL as `$KCAL_PUBLIC_BASE_URL/withings/webhook`. OAuth requests only `user.metrics`. Credentials are never returned in MCP or HTTP responses. The webhook is unauthenticated, so it answers `200` for connected and unknown accounts alike and runs at most one sync per connection at a time; notifications that arrive during a sync are folded into one further run.

Invoke this command periodically to reconcile connected accounts:

```sh
kcal sync-withings
```

The command uses the same synchronization path as callback and webhook flows; it imports only weights and preserves provenance, external identity, and tombstones.
