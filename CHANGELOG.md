# Changelog

## 2026-12-11 — Meal card: get Claude to call refresh

- In a real chat Claude saw the Meal card's `refresh` tool but didn't call it after `update_meal_item`. Every meal change (`update_meal`, `add_meal_item`, `update_meal_item`, `delete_meal_item`, `delete_meal`) now ends its result with a second text block asking Claude to call the refresh tool of a card showing that meal, by id.
- The card's tool names its meal ("Show meal m1 (Breakfast) as last saved in this card; …"), updated with `notifications/tools/list_changed` once the meal loads, so two open meal cards are told apart.
- Checked: all tests, and the fake host's "Claude: correct item, refresh" flow in headless Chrome. Not yet seen in Claude itself.

## 2026-12-09 — MCP App: fewer cards, one shared layout

- Five tools show a card instead of twelve, so one request shows at most one: `get_context` and `record_meal` (Today), `get_meal` (Meal), `get_daily_series` (Trends), `query_weights` (Weight). Logging a weight (`record_weight`) and corrections (`update_meal`, `add_meal_item`, `update_meal_item`, `delete_meal_item`, `get_weight`, `update_weight`) answer in text.
- Every card has the same anatomy: a label, one large figure with its unit and one comparison on the right, at most one bar or chart, up to three rows (the number first, what it is in grey on the right, "Show all" past three), and at most two buttons. No captions, legends or extra sections.
- Today: kcal left with "900 of 2 000 eaten", one calorie bar drawn like a day in Trends (over target, blue up to the target and red past it), then rows for protein ("62 / 140 g") and the eating window ("5 h 19 min · Window closes 20:00"). Opened by `record_meal`, it loads the day itself and lists the meal just logged first.
- Meal: the kcal with its protein, and the items as rows. In edit mode every item has a bin; the last item's bin deletes the meal, so there is no separate Delete meal button. The macro bar and key, per-item captions and edit history are gone from the card.
- Weight (`query_weights` only): the latest weight and its change, the shaded line chart with the latest reading marked, rows leading with the weight and a small "Withings" tag on imported ones. It no longer opens for a single weigh-in, so the page's own load of the 30 days around one, and its highlight, are gone.
- Over target, Today's big figure turns red along with the overflow. `query_weights` results carry `target_weight_kg` (the goal's, or null), and the Weight card colours its change blue when it heads for the target and red when it heads away.
- Trends: the average kcal a day and its gap to target, and each day as a shaded bar up to its target, filled with what was eaten and red above it. The weight line is gone; the Weight card answers that.
- Look: accents from the No Clown Fiesta palette, now only blue (calories) and red (over target); one fixed sans font whatever the host sends; two type sizes (36 px figure, 14 px everything else); one 6 px thickness for every bar; tinted pill buttons with icons; a bin that turns into a red "Remove" pill and strikes the row through.
- The Meal card stays current after Claude changes the meal: it registers a `refresh` tool with the host (MCP Apps view tools), and the meal tools' descriptions ask Claude to call it. The card reads the meal again and answers with what it shows; a meal deleted meanwhile shows as deleted. The fake host has buttons that play Claude's part.
- Checked: all tests, including the Today page loading the day after `record_meal`; in headless Chrome against the fake host in light and dark. Each design change was reviewed by an independent subagent. Not yet seen in Claude itself.

## 2026-12-08 — MCP App: Today, Meal and Trends pages

- kcal is an MCP App (`io.modelcontextprotocol/ui`, 2026-01-26): `resources/list` and `resources/read` serve three `ui://kcal/…` pages as `text/html;profile=mcp-app`, and nine tools carry `_meta.ui.resourceUri`. Hosts without the extension are unaffected.
- Today (from `get_context`): kcal left and protein against today's targets, a live eating-window countdown, the weight trend and target, the last 7 days and implied maintenance, and a field to log a weight.
- Meal (from `record_meal`, `get_meal` and the meal edit tools): items with their estimates, rough-estimate markers and edit history; in edit mode, remove an item or delete the meal.
- Trends (from `get_daily_series` and `query_weights`): daily calories against each day's target and the daily mean weight as charts, or the weigh-ins with a chart and, in edit mode, removal.
- Pages act only through existing tools, ask for a second press before deleting, send one call at a time, and tell the model what changed with `ui/update-model-context`. They follow the host's theme and CSS variables and report their size.
- `get_daily_series` days carry `calorie_target_kcal`, the day's weekday or weekend target (`null` without goals).
- The pages are OCaml compiled with js_of_ocaml and rendered with vdom (Bonsai needs OCaml < 5.2), embedded in the binary by `tools/embed_pages.ml`. New dependencies: `js_of_ocaml-compiler` and `vdom`, both pure OCaml. Each page is about 180 KB; a test holds them under 300 KB.
- Page logic lives in `ui/core`, tested natively (60 tests including Hegel properties for the host session and chart geometry); `test_ui_contract` decodes real tool results through the pages' decoders. `ui/dev` is a fake host for trying pages in a browser.
- Verified on Linux with OCaml 5.5.1 and in headless Chrome against the fake host. Not yet run: a real Claude conversation, the OCaml 5.2.0 CI build, and the FreeBSD build.

## 2026-11-11 — Follow-up fixes: outages, races, health, clearing fields

- While the identity provider is down, the "using JWKS that expired" warning is logged once per outage instead of on every request; recovery is logged at info.
- Bearer tokens are accepted until a minute past `exp`, so a small clock difference with the provider no longer rejects valid tokens.
- A Withings sync that loses a refresh race (its refresh token was rotated by another sync) reloads the winner's tokens and continues instead of failing with "not found", so a cron run no longer exits 1 for it.
- The ten-second outbound timeout is tested: OIDC and Withings requests to a local endpoint that accepts and never answers are abandoned at the deadline, on a mock clock.
- `/health` reads the database and answers `503 {"status":"unavailable"}` when it cannot.
- `Secret` and `Withings` move from `domain/` to a new `infrastructure/` library between domain and store; the domain no longer depends on crypto, base64 or JSON.
- `Sqlite_db` no longer knows `User`: `owner` and `soft_delete` move to `Store_rows`.
- `update_meal_item` and `update_meal` tell absent, null and a value apart: null clears `carbs_g`, `fat_g`, `confidence`, `estimate_source`, `notes` and a meal's `label`, and is refused for required fields. The schema marks those fields nullable. The `Keep | Clear | Set` change type moves from `Goals` to the domain's `Change` module.

## 2026-11-11 — Review fixes: storage, OIDC, webhook, scopes

- SQLite opens with write-ahead logging, `synchronous = NORMAL` and a five-second busy timeout, so `kcal sync-withings` beside `kcal serve` waits for a lock instead of failing. Back up with `.backup`, not by copying the main file alone.
- Resolving a known user is a read; only the first sight of an identity writes.
- Every SQLite failure is logged with its result code and message; callers still see the sanitized error.
- The store is split by aggregate: `Sqlite_db` (connection, shared query helpers, failure logging) under `Store_users`, `Store_products`, `Store_meals`, `Store_weigh_ins`, `Store_withings` and `Store_goals`, with `Store_sqlite` gathering them so callers are unchanged. Prepared statements are cached per connection and reused. Range queries leave absent bounds out of the SQL so the timestamp index is used; weigh-in queries have a stable tiebreak; expired Withings OAuth states are purged; migration 007 drops a redundant index.
- Outbound HTTPS requests (OIDC discovery, JWKS, Withings) time out after ten seconds.
- JWKS cache: an unknown key id triggers one refetch (at most once a minute), expired keys stay trusted for up to a day while the provider is unreachable, a failed fetch is retried after thirty seconds, and concurrent requests share one fetch.
- Withings webhook: a failing or raising sync is logged instead of ending the listener, one sync runs per connection at a time, and unknown accounts get the same `200` as known ones. A rejected stale refresh token can no longer mark a connection another sync just refreshed as needing reauthorization.
- MCP tools are a variant (`Mcp_arguments.Tool.t`); the scope each requires is an exhaustive match, so a new tool cannot ship without one.
- Dependencies now point one way, kernel → domain → store → application → MCP → HTTP: the idempotency type moved to `Meal`, parsed MCP requests are generic over the compiled search so `Mcp_arguments` no longer names the store, `Identity` sits below `Auth` so MCP does not pull in OIDC, and the Withings linking and notification flows moved out of `Service`, `Mcp` and `Http_adapter` into `Withings_integration`.
- `Secret.decrypt` rejects non-canonical base64: an envelope whose unused trailing bits were changed decoded to the same ciphertext and was accepted, which the "any changed byte is rejected" property caught intermittently.
- `lib/` is split into six dune libraries (`kernel`, `domain`, `store`, `application`, `mcp`, `edge`) with transitive dependencies hidden, so the compiler rejects a module that uses a layer above it, and MCP or edge code that uses the store.
- The `Bearer` scheme is matched case-insensitively; `Secret.encrypt` returns a string; warnings are errors in every dune profile.

## 2026-10-26 — FreeBSD-buildable dependencies

- The CLI moves from Core's `Command` to Cmdliner, and `ppx_jane` is replaced by `ppx_sexp_conv`, `ppx_compare` and `ppx_let`. The pinned opam repository marks `bin_prot` and `spawn` unavailable on FreeBSD, so `core`, `core_unix` and `ppx_jane` could not build in the NUC's builder jail.
- The flag syntax is unchanged: `-name`/`--name`, unique `-prefix`es, inline `=value` and `-help` are rewritten to Cmdliner's `--name=VALUE` before parsing. Parse errors still name the flag, never a value.

## 2026-10-26 — Quality hardening (docs/superpowers/plans/2026-10-25-quality-hardening.md)

- Typed configuration and Command-based CLI (`migrate`, `serve`, `sync-withings`); flags override `KCAL_*`/`WITHINGS_*` environment variables, and each command requires only its own settings.
- Hegel properties for secret encryption (round trip, tamper detection), search-index lifecycle against an independent model, and meal patches; the catch-all properties executable is removed.
- README consolidated (duplicate Logging/MCP sections removed; configuration, audience versus resource, migrations documented).
- CI runs `dune build @all`, `dune runtest` and `dune build @fmt`; `hegel`/`ppx_hegel_test` require >= 0.25.0.
- Verified on Linux with OCaml 5.5.1 and 5.2.0. FreeBSD and live Withings were not run.
