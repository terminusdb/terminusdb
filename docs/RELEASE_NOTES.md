# TerminusDB Server 12.1.0 Release Candidate 7

## Bugfixes
* Compare differing Random subdocuments without a cast error by @picbeats in https://github.com/terminusdb/terminusdb/pull/2722
* Correct ValueHash replacement and Random subdocument reuse in https://github.com/terminusdb/terminusdb/pull/2723
* Enumerate document stream classes in stable store order in https://github.com/terminusdb/terminusdb/pull/2725

## Maintenance
* Bump version to 12.1.0-rc7 in https://github.com/terminusdb/terminusdb/pull/2726
* Update README.md in https://github.com/terminusdb/terminusdb/pull/2727


**Full Changelog**: https://github.com/terminusdb/terminusdb/compare/v12.1.0-rc6...v12.1.0-rc7

# TerminusDB Server 12.1.0 Release Candidate 6

Release Candidate 6 makes rebase conflict handling and many merge behaviors more explicit, it supportes additional content-addressed keys and ownership for shared ValueHashed subdocuments and `sys:JSON`, and improves previously slow document streams from starving ordinary reads, and hardens vectorlink indexing against startup delays, disconnected clients and retryable failures. The changes in behavior are brought in before we release 12.1 to follow semantic versioning.

## New functionality
* Rebase now accepts `conflict_resolution` with `error`, `ours`, `theirs` and `merge`, including per-document selections in the API and `--conflict-resolution` in the CLI, and reports each resolution it applies [#2698](https://github.com/terminusdb/terminusdb/pull/2698)

## Behavior changes
* **Rebase no longer unions divergent writes implicitly.** Changed documents merge three-way per replayed commit. A divergence returns Conflict (409) naming the document and path, but not the values, because write access does not imply read access. `merge` unions only divergent Set fields; List, Array and cardinality-one fields still conflict. Delete-versus-edit detection remains outside this resolution pass [#2698](https://github.com/terminusdb/terminusdb/pull/2698)
* **ValueHash IDs now also handle `sys:JSON` and canonicalize Sets fields.** A `sys:JSON` payload contributes its content-addressed storage node, so different payloads can no longer produce the same ID (which conflicted). Set members hash sorted and deduplicated, while Arrays and Lists remain ordered. IDs generated for new writes of such documents can differ from earlier 12.1 release candidates; existing documents are not rewritten [#2704](https://github.com/terminusdb/terminusdb/pull/2704)
* **Vectorlink initialization no longer holds readiness probes.** `/api/ok` and `/api/v1/health` can report ready while embedded engine startup cleanup proceeds. Search and indexing requests still wait for the engine, and boot still aborts if initialization fails [#2713](https://github.com/terminusdb/terminusdb/pull/2713)

## Bugfixes
* Rebase replay ensures application-owned `@id` values recognize embedded JSON, writes raw JSON documents as raw JSON, handles additions to an initially empty Set, and replays schema migrations as raw deltas so each migration still applies against its own schema [#2698](https://github.com/terminusdb/terminusdb/pull/2698)
* Writing several distinct values to a scalar document field reports the instance-validation cardinality witness (class, predicate and instance) instead of a JSON-list shape error. Optional enum fields are covered, repeated values count once, and type inference prefers a candidate that validates [#2700](https://github.com/terminusdb/terminusdb/pull/2700)
* Reinserting a ValueHash parent reuses an identical Random-keyed subdocument instead of adding a duplicate to an Optional or Set field. Matching compares canonical content, including typed literals, `sys:JSON` values and captures [#2699](https://github.com/terminusdb/terminusdb/pull/2699)
* Document API deletes and replacements reference-count shared ValueHash subdocuments: deleting one owner leaves the node for the others, deleting the last owner reclaims it, and deleting every document of a type runs as one ownership cascade [#2699](https://github.com/terminusdb/terminusdb/pull/2699)
* The triple-level WOQL orphan cascade reference-counts ValueHash subdocuments, so removing the last reference with `DeleteTriple` reclaims the node. Top-level ValueHash documents remain user-managed roots, and nodes already orphaned in existing stores are not retroactively reaped [#2708](https://github.com/terminusdb/terminusdb/pull/2708)
* A `Hash` key over a `sys:JSON` field uses the payload's content-addressed storage node, so insert returns an ID instead of HTTP 500 [#2706](https://github.com/terminusdb/terminusdb/pull/2706)
* Search-domain deletion waits for embedded vectorlink engine initialization, scaled by the configured readiness timeout [#2713](https://github.com/terminusdb/terminusdb/pull/2713)
* The document-stream format hook recognizes rule-bodied preambles and emits HTTP headers before body output; this latent response-framing bug affects enterprise format plugins (RDF/XML, Turtle, JSON-LD with full `@context`), not the community formats [#2707](https://github.com/terminusdb/terminusdb/pull/2707)
* Indexer workers cache branch history as a successor map, extend it incrementally when HEAD advances, rebuild it after history rewrites, expire idle entries, and use the O(1) parent-pointer path. Steady-state dispatch cost no longer grows with branch age [#2717](https://github.com/terminusdb/terminusdb/pull/2717)
* A dropped vectorlink `/push` connection cancels the branch pipeline and releases its lock; `/check` reports `client disconnected` [#2719](https://github.com/terminusdb/terminusdb/pull/2719)
* Large document streams no longer occupy the shared Rayon pool behind a slow client. Small listings print on the current thread, large listings use a request-local pool with unchanged output order, and unrelated document reads continue while a stream is paused [#2721](https://github.com/terminusdb/terminusdb/pull/2721)
* Indexer push errors carry `kind: content|retryable`, so permanent content failures can be skipped while systemic failures fail the push instead of advancing the index tag. Commit-level errors are compact NDJSON again, unknown error kinds still abort, and `Abort` is appended only for non-content errors [#2720](https://github.com/terminusdb/terminusdb/pull/2720)

## Maintenance
* Pin macOS CI and build documentation to SWI-Prolog 10.0.2 through a local Homebrew tap, because Homebrew now installs the newly released and so far unsupported swipl 11.x series; native integration tests now run on pushes [#2696](https://github.com/terminusdb/terminusdb/pull/2696)
* Add `commit_uris_on_branch/4`, which filters indexed document-history candidates to commits ancestral to the requested branch without opening commit layers [#2697](https://github.com/terminusdb/terminusdb/pull/2697)
* Document the Linux/WSL Rust build prerequisites and the pinned Ubuntu SWI-Prolog 10.0.2 installation, restore the prior enterprise flag in the XSD version test, and drop unused Rust dependencies [#2707](https://github.com/terminusdb/terminusdb/pull/2707)
* Keep the vectorlink push stub server alive for the life of the unit-test process and reset only its state, avoiding the SWI-Prolog 10.0.x `http_stop_server/2` accept-thread hang [#2716](https://github.com/terminusdb/terminusdb/pull/2716)
* Add the LFX Insights health score badge to the README [#2711](https://github.com/terminusdb/terminusdb/pull/2711)
* Update the generated man page [#2701](https://github.com/terminusdb/terminusdb/pull/2701) [#2714](https://github.com/terminusdb/terminusdb/pull/2714)
* Bump the test harness dependencies cross-spawn to 7.1.2, minimatch to 11.0.10 and glob to 14.0.7 [#2715](https://github.com/terminusdb/terminusdb/pull/2715) [#2710](https://github.com/terminusdb/terminusdb/pull/2710) [#2709](https://github.com/terminusdb/terminusdb/pull/2709)

**Full Changelog**: https://github.com/terminusdb/terminusdb/compare/v12.1.0-rc5...v12.1.0-rc6


# TerminusDB Server 12.1.0 Release Candidate 5

Release Candidate 5 carries List and Array collections through rebase, apply and squash merges, makes List properties optional unless marked `@mandatory`, and clears three liveness faults in the indexer and the background database loader.

## New functionality
* Squash merges apply schema changes through a verified migration, and reject migrations that rewrite instance data [#2684](https://github.com/terminusdb/terminusdb/pull/2684)
* MCP squash merges select the schema or the instance graph, defaulting to both [#2684](https://github.com/terminusdb/terminusdb/pull/2684)
* `"@mandatory": []` on a List specification requires the property without imposing a minimum length [#2689](https://github.com/terminusdb/terminusdb/pull/2689)

## Behavior changes
* **List properties are optional by default.** Omitting one leaves it unset instead of raising `required_field_does_not_exist_in_document`, and `[]` stores an explicit empty list. Mark a List `"@mandatory": []` to keep it required. No data migration [#2689](https://github.com/terminusdb/terminusdb/pull/2689)
* **`BranchOrigin` is `@shared`, not `@subdocument`.** Branches cut from the same head share one provenance node, and neither could be deleted while the other referenced it. `current_ref_version` moves to v1.0.4 on boot; the stored triples are identical under both declarations, so no instance migration [#2680](https://github.com/terminusdb/terminusdb/pull/2680)

## Bugfixes
* Rebase merges List and Array collection documents three-way instead of replaying their triple delta, which failed schema validation on Lists and could return a corrupted Array [#2679](https://github.com/terminusdb/terminusdb/pull/2679)
* `@unfoldable` element ids survive the rebase merge, and `@`-metadata present on one side no longer fails the whole document merge [#2679](https://github.com/terminusdb/terminusdb/pull/2679)
* Apply reports a Conflict (409) when a patch does not fit a Set, List or Array of subdocuments, instead of reporting success and dropping the document change [#2678](https://github.com/terminusdb/terminusdb/pull/2678)
* Squash apply checks every recorded checkpoint against source ancestry, so an older replay cannot hide a newer checkpoint [#2687](https://github.com/terminusdb/terminusdb/pull/2687) [#2684](https://github.com/terminusdb/terminusdb/pull/2684)
* Indexer cleanup releases the task map lock before scheduling the next entry, which deadlocked later operations after a cancelled completion [#2685](https://github.com/terminusdb/terminusdb/pull/2685)
* Task cancellation drops in-flight engine HTTP, so a task blocked in `/last-indexed` or `/push` no longer wedges server shutdown [#2681](https://github.com/terminusdb/terminusdb/pull/2681)
* Background database loads survive the erased request stream that left `db_unservable_loading/3` set, answering `database_loading` on a healthy database for the life of the process [#2688](https://github.com/terminusdb/terminusdb/pull/2688)
* `allHave` matches empty collections when the predicate is absent from the database [#2689](https://github.com/terminusdb/terminusdb/pull/2689)
* Removing `@mandatory` from a List replays as a weakening instead of failing `not_implemented` [#2689](https://github.com/terminusdb/terminusdb/pull/2689)
* A mandatory list link can no longer be deleted outside the document API [#2689](https://github.com/terminusdb/terminusdb/pull/2689)
* Concurrent branch creation returns the branch-exists error instead of a duplicate document [#2684](https://github.com/terminusdb/terminusdb/pull/2684)
* Squash apply requires the protected source permission to read commits from a protected branch [#2684](https://github.com/terminusdb/terminusdb/pull/2684)
* Squash apply reports a recorded migration it cannot complete by inference, instead of replaying a subset [#2684](https://github.com/terminusdb/terminusdb/pull/2684)

## Maintenance
* `make docker-pr-light` runs `make pr-light` in a dev container sharing the `make docker` cargo cache, and `make docker-dev-shell` opens the same container for single suites [#2677](https://github.com/terminusdb/terminusdb/pull/2677)
* The Rust clock test asserts strict ordering instead of one-nanosecond increments [#2683](https://github.com/terminusdb/terminusdb/pull/2683)
* Rebase merge predicates state determinism, with the convention noted in `docs/CONTRIBUTING.md` [#2679](https://github.com/terminusdb/terminusdb/pull/2679)
* Update the generated man page [#2686](https://github.com/terminusdb/terminusdb/pull/2686)

**Full Changelog**: https://github.com/terminusdb/terminusdb/compare/v12.1.0-rc4...v12.1.0-rc5

# TerminusDB Server 12.1.0 Release Candidate 4

Release Candidate 4 records where merges and branches came from in the commit graph (provenance), and hardens squash apply, the indexer, and GraphQL numeric filters against failure modes found in release-candidate testing.
 
* Branch merge commits now record their provenance, and each branch remembers where it was created from, in the commit graph
* Branch merge (squash apply) bugfix for where a delete on one side versus an edit on the other now reports a conflict instead of applies it blindly
* Exhaustion of available threads due to missed state in state machine
* Two panics removes: The indexer dead-man switch, and the GraphQL numeric filters for some types.
 
## New functionality
 
* Record merge provenance and branch origin in the commit graph [#2668](https://github.com/terminusdb/terminusdb/pull/2668)
 
## Bugfixes
 
* Release SSE subscription slots on stream death [#2674](https://github.com/terminusdb/terminusdb/pull/2674)
* Detect delete-versus-edit conflicts in squash apply [#2665](https://github.com/terminusdb/terminusdb/pull/2665)
* Fix dead man switch indexer [#2662](https://github.com/terminusdb/terminusdb/pull/2662)
* GraphQL numeric filters no longer panic, and supports more than one condition (such as both lt and gt!) [#2669](https://github.com/terminusdb/terminusdb/pull/2669)
 
**Full Changelog**: https://github.com/terminusdb/terminusdb/compare/v12.1.0-rc3...v12.1.0-rc4

# TerminusDB Server 12.1.0 Release Candidate 3

The third release candidate of TerminusDB 12.1 hardens the indexing and commit pipeline, finalises the storage layout and embedded vectorlink startup, and makes raw JSON documents read back exactly as they were written. The small delta of insights from formal ACID testing with ALICE and Jepsen tools were incorporated.

Headline changes:

* Atomic commit application guarded by compare-and-swap (CAS), requests held until startup components are ready, and a formal ACID test suite guarding the invariants
* Multi-process indexer handoff so embedding indexing no longer starves ordinary requests, and the global atom-GC stall that followed large index runs is gone
* Verbatim `sys:JSONDocument` (vanilla JSON) reads by default across every instance selector — **breaking, intentional:** clients relying on the injected `@id` must pass `raw_id=true` (see Behavior changes)
* `TERMINUSDB_STORE` storage root, a new `~/.terminusdb` default layout, opt-in embedded vectorlink, and serve startup failures that exit non-zero
* Real HTTP statuses for streaming document formats instead of a blanket 200
* GraphQL subclass interfaces (example: `... on MyClass { field }`)
* Type inference ladder: a specificity staircase for ambiguous candidates (precise and fast type resolution)
* Idempotent `merge_repeats` resubmission and unbound-prefix errors that name the fix
* `xdd:dateTimeInterval` single instants and full-day dates, and `xsd:duration` beyond 255 days
* Document inserts even faster after a commit-path profiling pass — ~7% on serial inserts, up to ~10% on wide documents

Storage layout and vectorlink configuration changes:

* **`TERMINUSDB_STORE` is the new official storage variable.** It names the storage root; the database lives at `<root>/db` and the embedded vectorlink index at `<root>/vectorlink`. The `terminusdb serve --store` flag now sets `TERMINUSDB_STORE`. `TERMINUSDB_SERVER_DB_PATH` remains valid as a legacy override naming the db dir directly — when both are set, `DB_PATH` wins for the database and `STORE` still informs vectorlink.
* **New default storage layout.** Without configuration, the store resolves to `~/.terminusdb/db` instead of the cwd-relative `./storage/db`. **Migration:** move an existing default local store into the new layout (`~/.terminusdb/` contents → `~/.terminusdb/db/`, keeping `../vectorlink/` as a db sibling), or keep `TERMINUSDB_SERVER_DB_PATH` pointing at the old location. Default Docker users are unaffected — the image now exports `TERMINUSDB_STORE`, so databases remain in their existing location.
* **Embedded vectorlink is opt-in.** The engine starts only when `TERMINUSDB_STORE` (or `serve --store`) or `VECTORLINK_DATA_DIR` is set; otherwise it logs a notice and stays disabled. A `TERMINUSDB_SERVER_DB_PATH`-only install that wants vectorlink must set `TERMINUSDB_STORE` or `VECTORLINK_DATA_DIR`.
* **Concurrent vectorlink instances degrade to read-only.** When the embed-cache lock is held by another process, the second instance disables the cache, skips startup cleanup, refuses all index writes, and serves search queries only — reported on the console.
* **Startup failures exit non-zero.** A port already in use (or any other serve startup failure) now reports the real error and exits 1 instead of printing command help and exiting 0. Also cleaned up boot messages.

## New functionality

* Atomic commit CAS, startup readiness, and a formal ACID suite [#2639](https://github.com/terminusdb/terminusdb/pull/2639)
* Multi process indexer handoff [#2644](https://github.com/terminusdb/terminusdb/pull/2644) [#2651](https://github.com/terminusdb/terminusdb/pull/2651)
* `xdd:dateTimeInterval`: single instants and full-day dates [#2629](https://github.com/terminusdb/terminusdb/pull/2629)
* CLI startup: `TERMINUSDB_STORE` storage root, embedded vectorlink resolution, loud serve failures [#2630](https://github.com/terminusdb/terminusdb/pull/2630)
* Type inference ladder: specificity staircase for ambiguous candidates [#2638](https://github.com/terminusdb/terminusdb/pull/2638)
* GraphQL subclass interfaces [#2647](https://github.com/terminusdb/terminusdb/pull/2647)

## Behavior changes

* **`sys:JSONDocument` reads are verbatim by default.** `raw_id` on the document API now defaults to `false`: raw JSON documents read back as submitted, `@`-prefixed members like `"@type"` and nested `"@id"` included — they are document content, not annotations (key order and whitespace canonicalize). Applies across every instance selector (`id`, `ids`, `type`, `id_prefix`, `query`, bare listing) in single-document and `as_list` output. `identifiers=false` no longer strips `@`-members from raw documents, and field names URI-escaped at insert now decode correctly on read. **Migration:** pass `raw_id=true` to keep the injected `@id`; no data migration is needed.
* `xdd:dateTimeInterval` keeps a single instant a single instant: a bare dateTime literal reads back as supplied — with `Z`, an offset, or zoneless — instead of a zero-length `T/T` pair, distinguished by a new `point` flag in the lexical entry (an explicit pair still renders `T/T`). A bare ISO date denotes the whole day `[D, D+1)` (`P1D`), the same interval as `D/D`. Date pairs round-trip verbatim: `2025-01-01/2025-03-31` reads back unchanged, dates inclusive, and zoneless datetimes render as local time rather than acquiring `Z`. Filter equality treats every spelling of the same period as equal, the supported range is increased, and values stored before this change are unaffected [#2626](https://github.com/terminusdb/terminusdb/issues/2626)
* `xsd:duration` now supports > 255 days (i64 instead of u8 representation)
* `xsd:duration` canonical zero length duration is now generally aligned to PT0S

## Bugfixes

* GraphQL and the VectorLink embedding indexer no longer panic on schemas that carry a field-level `@unfold` annotation — the GraphQL frame parser accepts (and ignores for GraphQL typing) `@unfold` on any field definition, and a frame that still fails to parse now surfaces a catchable `rust_error` exception instead of a panic [#2628](https://github.com/terminusdb/terminusdb/issues/2628)
* `merge_repeats` idempotent resubmission and actionable unbound-prefix errors [#2631](https://github.com/terminusdb/terminusdb/pull/2631)
* QName id alignment [#2633](https://github.com/terminusdb/terminusdb/pull/2633)
* Return real HTTP statuses for streaming document formats [#2645](https://github.com/terminusdb/terminusdb/pull/2645)
* Fix the global atom-GC stall after large index runs [#2652](https://github.com/terminusdb/terminusdb/pull/2652)
* Bound the log drain before each dispatch [#2653](https://github.com/terminusdb/terminusdb/pull/2653)
* Gate context prefix maps to the datatypes that read them [#2654](https://github.com/terminusdb/terminusdb/pull/2654)
* Type-inference specificity ranking now actually ranks: the `inference_level` accumulator kept its counter in a `thread_local` clause that returned a fresh copy on every call, so each `nb_setarg` was discarded and every candidate read level 0 — specificity never differentiated and ambiguous documents always took the tie path. The counter moved to `flag/3` and resets at `infer_type` entry

## Maintenance

* Include the latest versions of tdb-data and tdb-admin dashboards [#2624](https://github.com/terminusdb/terminusdb/pull/2624)
* Decimal canonical form tests [#2634](https://github.com/terminusdb/terminusdb/pull/2634) [#2635](https://github.com/terminusdb/terminusdb/pull/2635)
* Link the pinned tus checkout into the pack dir instead of pack_install [#2646](https://github.com/terminusdb/terminusdb/pull/2646)
* Pin SWI-Prolog 10.0.2 in docs and lint workflows [#2649](https://github.com/terminusdb/terminusdb/pull/2649)
* Bump js-yaml from 4.3.0 to 4.3.2 in /dashboard by @dependabot [#2622](https://github.com/terminusdb/terminusdb/pull/2622)
* Update the generated man page [#2621](https://github.com/terminusdb/terminusdb/pull/2621) [#2655](https://github.com/terminusdb/terminusdb/pull/2655)
* Bump version to 12.1.0-rc3 [#2650](https://github.com/terminusdb/terminusdb/pull/2650)
* Commit-path profiling pass on document inserts: removed the per-field `cast_level_memo_` clause layer (asserted once per checked field on keys that never repeat), made `typecast/3` the no-hint default, tabled the pure type classifiers, resolved `database_instance` once per document in the generated-ID uniqueness check, and gated per-triple prefix hints to context-family datatypes

**Full Changelog**: https://github.com/terminusdb/terminusdb/compare/v12.1.0-rc2...v12.1.0-rc3

# TerminusDB Server 12.1.0 Release Candidate 2

The second release candidate of TerminusDB 12.1 hardens the capability model and finishes the datatype and vector search work that began in rc1.

Headline changes:

* **New capability actions for search, reindex and upcoming stored WOQL.** Thirteen new actions land in the system schema — `search`, `search_snippets`, `reindex_write`, `woql_exec` family, and dedicated `woql_instance_*`/`woql_schema_*` delegates — with a new built-in `Role/executor` for executable data products. Existing installs migrate automatically on boot: `Role/admin` and `Role/consumer` gain the new actions, customised roles are left untouched. **Breaking, intentional:** custom roles that lack `search` lose access to search endpoints, and any existing branch literally named `@logic` becomes capability-gated [#2617](https://github.com/terminusdb/terminusdb/pull/2617)
* **Succinct, fast ISO8601 intervals.** `xdd:dateTimeInterval` is now stored lexically with indexed start and end points, enabling point-aware interval relations straight at the stored-triple seam [#2607](https://github.com/terminusdb/terminusdb/pull/2607)
* **Fixed `xsd:duration`.** The old fixed-width encoding silently capped durations at P255D with no range check; a new lexical, arbitrary-precision encoding replaces it — previously stored durations keep reading correctly [#2620](https://github.com/terminusdb/terminusdb/issues/2620)
* **QName and SQName datatypes** with Clark-notation storage, prefix-aware rendering, and typecasting across the document pipeline [#2611](https://github.com/terminusdb/terminusdb/pull/2611)
* **`triple_relation` WOQL predicate** relating a triple component to a value — such as Allen interval algebra — plus a generic relationship filter in GraphQL [#2607](https://github.com/terminusdb/terminusdb/pull/2607)
* **Overhauled migrations** for managing classes, fields, enums and foreign references, now preserving instance data on every inferrable weakening migration [#2604](https://github.com/terminusdb/terminusdb/pull/2604)
* **New modeller in tdb-data for schema management** The modeller is overhauled and now works stepwise together with the modelling user one field and class at a time, including fixing the necessary migrations for it!
* **JSON document collections** and a new database modeller in the tdb-data browser, backed by lazy IRI-prefix document listing in the documents API [#2604](https://github.com/terminusdb/terminusdb/pull/2604)

Notice that migration will be performed automatically to the new system schema on boot, which is backwards compatible. The store is backwards compatible for `xsd:duration` and `xdd:dateTimeIntervals` changes but any values written with the new format will not work with older releases.

## New functionality
* Indexed counting: WOQL `triple_count`/`triple_range_count`, `counted` document listing, and GraphQL `_count` [#2601](https://github.com/terminusdb/terminusdb/pull/2601)
* JSON document collections via lazy IRI-prefix document listing in the documents API [#2604](https://github.com/terminusdb/terminusdb/pull/2604)
* Overhauled and finalized migrations for managing classes, fields, enums and foreign references, preserving instance data on every inferrable weakening migration [#2604](https://github.com/terminusdb/terminusdb/pull/2604)
* Fast ISO8601 intervals (xdd:dateTimeInterval) and wide duration segments [#2607](https://github.com/terminusdb/terminusdb/pull/2607)
* New WOQL `triple_relation` predicate relating a triple component to a value (such as Allen interval algebra), plus a generic relationship filter in GraphQL [#2607](https://github.com/terminusdb/terminusdb/pull/2607)
* XML QName & SQName Datatypes support [#2611](https://github.com/terminusdb/terminusdb/pull/2611)
* Migrations for AnyURI with QNames and SQNames and proper typecasting [#2618](https://github.com/terminusdb/terminusdb/pull/2618)

## Bugfixes
* Schema modeller adjustments [#2604](https://github.com/terminusdb/terminusdb/pull/2604)
* Single date in intervals means start of day timestamp as-of [#2612](https://github.com/terminusdb/terminusdb/pull/2612)
* Replace the fixed-width `xsd:duration` dictionary encoding with a lexical, arbitrary-precision encoding — previously capped at P255D with no range check; old-format durations still read correctly [#2620](https://github.com/terminusdb/terminusdb/issues/2620)

## Maintenance
* Move the star and Discord asks below the intro [#2602](https://github.com/terminusdb/terminusdb/pull/2602)
* Bump follow-redirects from 1.16.1 to 1.16.2 in /tests by @dependabot [#2605](https://github.com/terminusdb/terminusdb/pull/2605)
* Upgrade javascript testing environment [#2608](https://github.com/terminusdb/terminusdb/pull/2608)
* Tests for date [#2614](https://github.com/terminusdb/terminusdb/pull/2614)
* Preparations for 12.1.0-rc2 [#2615](https://github.com/terminusdb/terminusdb/pull/2615)

## Security
* New action capabilities for search, reindex, and stored WOQL (security) [#2617](https://github.com/terminusdb/terminusdb/pull/2617)

**Full Changelog**: https://github.com/terminusdb/terminusdb/compare/v12.0.9...v12.1.0-rc2


# TerminusDB Server 12.1.0 Release Candidate 1

This is a major release that also builds the core foundation for a reactive future by moving to a scalable webserver foundation in Rust and a streaming commit pipeline.

This release packs a massive amount of new and important functionality:
* Hybrid Search is now built in: VectorlLink 2.0 with Full Text Search and Vector Search
* Moved webserver achitecture to streaming Rust for improved scalability
* Significantly improve performance and scalability with parallel write document elaboration and processing
* Standards-compliant fully qualified intervals support
* GraphQL Subscriptions (SSE) with support for many listening clients
* Local MCP Server (use /llms.txt to configure)
* Support for rendering schema classes as JSON Schema documents
* Add dashboards for admin (`/app/admin`), and indexing and data processing (`/app/data`)
* Two plugin paths: `builtin_plugins/` (always loaded, shipped with the server, `TERMINUSDB_BUILTIN_PLUGINS_PATH`) and `plugins/` (operator-installed, `TERMINUSDB_PLUGINS_PATH`). Shipped plugins moved to builtin; auto-optimize runs by default (set `TERMINUSDB_ENABLE_OPTIMIZER=0` to disable; test harnesses do for deterministic data versions).

## New functionality
* Upgrade patch/diff to preserve high precision, and use the Rust JSON parser for performance [#2468](https://github.com/terminusdb/terminusdb/pull/2468)
* Fully specified, and accurate, intervals in retrieval path, with nanosecond precision [#2469](https://github.com/terminusdb/terminusdb/pull/2469)
* Move web server foundation from swipl to rust, enabling live query foundation [#2473](https://github.com/terminusdb/terminusdb/pull/2473)
* `@shared` change detection [#2479](https://github.com/terminusdb/terminusdb/pull/2479)
* VectorLink 2.0 integration [#2488](https://github.com/terminusdb/terminusdb/pull/2488)
* Integrate tdb admin dashboard in `/app/admin` [#2490](https://github.com/terminusdb/terminusdb/pull/2490)
* GraphQL Subscriptions (SSE) and Native JSON Object Variables [#2497](https://github.com/terminusdb/terminusdb/pull/2497)
* Schema-driven re-embedding: changed embedding configs ride their own commit [#2564](https://github.com/terminusdb/terminusdb/pull/2564)
* Canonical ISO8604 interval semantics, timezone offsets, and typecasting with xdd:dateRange [#2574](https://github.com/terminusdb/terminusdb/pull/2574)
* Add vectorsearch compose setup for the 12.1 release candidate [#2582](https://github.com/terminusdb/terminusdb/pull/2582)
* Local MCP server for TerminusDB [#2588](https://github.com/terminusdb/terminusdb/pull/2588)
* Intervals handling improvements [#2569](https://github.com/terminusdb/terminusdb/pull/2569)

## Bugfixes
* Fix apply and patch on schemaless (raw_json) documents [#2571](https://github.com/terminusdb/terminusdb/pull/2571)
* Make sure to map all headers [#2475](https://github.com/terminusdb/terminusdb/pull/2475)
* Ensure predicate is added correctly to main [#2477](https://github.com/terminusdb/terminusdb/pull/2477)
* Info should give version infomation only to logged in users [#2482](https://github.com/terminusdb/terminusdb/pull/2482)
* Ensure there is a parent commit before intersecting [#2485](https://github.com/terminusdb/terminusdb/pull/2485)
* Compress JSON true by default [#2498](https://github.com/terminusdb/terminusdb/pull/2498)
* Fix insert performance for 12.1-rc [#2528](https://github.com/terminusdb/terminusdb/pull/2528)
* Fix worker-pipe race: unregister before close, correlate cancels by request id [#2542](https://github.com/terminusdb/terminusdb/pull/2542)
* Fix: stray client_disconnected signal must not kill a request worker [#2562](https://github.com/terminusdb/terminusdb/pull/2562)
* Embedding change detection [#2566](https://github.com/terminusdb/terminusdb/pull/2566)
* Embed vectorlink as a builtin core plugin via the Rust plugin path [#2556](https://github.com/terminusdb/terminusdb/pull/2556)
* Neat starting experience: quieter GC plugin logging and JWT opt-in at runtime [#2573](https://github.com/terminusdb/terminusdb/pull/2573)
* Issue 2576: Hold requests until startup components are ready [#2583](https://github.com/terminusdb/terminusdb/pull/2583)
* Fix rebase race condition on throttled cpu 

## Maintenance
* Run engine intensively over a long time [#2553](https://github.com/terminusdb/terminusdb/pull/2553)
* Scaled commit history listeners plugin example [#2480](https://github.com/terminusdb/terminusdb/pull/2480)
* Show active engine, and sensitive info only when authenticated [#2474](https://github.com/terminusdb/terminusdb/pull/2474)
* Parallel and sequential write improvements, with revised elaboration, commit queue, and contract-based verification [#2466](https://github.com/terminusdb/terminusdb/pull/2466)
* Extend commit queue concept and fix race between rebase and auto-optimizer on _meta graph [#2467](https://github.com/terminusdb/terminusdb/pull/2467)
* Add missing error message when inserting duplicate id [#2483](https://github.com/terminusdb/terminusdb/pull/2483)
* GraphQL quality + merge in latest main [#2503](https://github.com/terminusdb/terminusdb/pull/2503)
* Add doc complexity bound for 12.1 elaboration workers and report timeout outcomes properly [#2537](https://github.com/terminusdb/terminusdb/pull/2537)
* Build rust faster in 12.1 using a cache [#2558](https://github.com/terminusdb/terminusdb/pull/2558)
* Pin terminus-store to v0.21.8 for forward-compatible pack import (to prepare for faster intervals) [#2568](https://github.com/terminusdb/terminusdb/pull/2568)
* Opt out of some tests for enterprise build [#2570](https://github.com/terminusdb/terminusdb/pull/2570)
* Use the approved one-line description in the README [#2575](https://github.com/terminusdb/terminusdb/pull/2575)
* Fix `malformed_parameter(id)` blocking non-JSON document input formats [#2578](https://github.com/terminusdb/terminusdb/pull/2578)
* Bump follow-redirects from 1.16.0 to 1.16.1 in /tests by @dependabot [#2581](https://github.com/terminusdb/terminusdb/pull/2581)
* Add Trendshift badge to the README [#2580](https://github.com/terminusdb/terminusdb/pull/2580)
* vectorsearch: remove container_name so two stacks can run side by side [#2584](https://github.com/terminusdb/terminusdb/pull/2584)

**Full Changelog**: https://github.com/terminusdb/terminusdb/compare/v12.0.8...v12.1.0-rc1

# TerminusDB Server v12.0.9 Release Notes

## New functionality
* Apply and patch on schemaless (raw_json) documents in [#2571](https://github.com/terminusdb/terminusdb/pull/2571)
* Canonical ISO8604 interval semantics, timezone offsets, and typecasting with xdd:dateRange [#2574](https://github.com/terminusdb/terminusdb/pull/2574)

## Security
* Fix an issue (CVSS 7.5/6.5) that allowed users with read access to a database to use apply API, reported by @Santoshkumarpuppala
* Require read access on at least one database for the path-less `api_patch/6` and `api_diff/6` endpoints, preventing anonymous resource exhaustion

## Bugfixes
* Intervals handling improvements by @hoijnet in [#2569](https://github.com/terminusdb/terminusdb/pull/2569)
* Denied JWT-scoped authorization now returns 403 `access_not_authorised` instead of crashing; the caller falls back to anonymous capabilities

## Maintenance
* Remove dead anonymous guard from `api_info`: community serves the info payload to any caller including anonymous, enterprise redacts it for anonymous instead
* Pin terminus-store to v0.21.8 for forward-compatible pack import (to prepare for faster intervals) [#2568](https://github.com/terminusdb/terminusdb/pull/2568)
* Neat starting experience: quieter GC plugin logging and JWT opt-in at runtime [#2573](https://github.com/terminusdb/terminusdb/pull/2573)
* Bump follow-redirects from 1.16.0 to 1.16.1 in /tests [#2581](https://github.com/terminusdb/terminusdb/pull/2581)

**Full Changelog**: https://github.com/terminusdb/terminusdb/compare/v12.0.8...v12.0.9

# TerminusDB Server v12.0.8 Release Notes

## New functionality
* UuidV7 key strategy: generated UUIDs, arbitrary IRIs (!!), WOQL by @dfrnt-hoijnet in [#2547](https://github.com/terminusdb/terminusdb/pull/2547)

## Developer experience (DX) improvments

* Faster CLI and integration test battery via parallelism and startup trims by @dfrnt-hoijnet in [#2543](https://github.com/terminusdb/terminusdb/pull/2543)

## Maintenance and Bugfixes

* Fix unbundle failing with unknown_layer_reference across stores by @dfrnt-hoijnet in [#2540](https://github.com/terminusdb/terminusdb/pull/2540)
* Fix significant insert performance regressions by @dfrnt-hoijnet in [#2529](https://github.com/terminusdb/terminusdb/pull/2529)
* Fix field-level `@unfold` being silently ignored for `List` and multi-dim `Array` properties by @bixycler in [#2513](https://github.com/terminusdb/terminusdb/pull/2513)
* Accept @shared class annotation in GraphQL frames by @[ideo67 in ](2533)[https://github.com/terminusdb/terminusdb/pull)2533]
* Remove leftover GraphQL debug logging that panics on multibyte UTF-8 by @hideo67 in [#2532](https://github.com/terminusdb/terminusdb/pull/2532)
* Put with `charset=utf-8` regression on PUT prevented document write by @dfrnt-hoijnet in [#2544](https://github.com/terminusdb/terminusdb/pull/2544)
* Fix garbled UTF-8 in streaming history endpoint response by @dfrnt-hoijnet in [#2545](https://github.com/terminusdb/terminusdb/pull/2545)
* Bump **JS integration test packages**: axios, qs, source-map-js, js-yaml, brace-expansion, joi, stream-json
* Bump rustls from 0.23.43 to 0.23.45 in /src/rust in [#2526](https://github.com/terminusdb/terminusdb/pull/2526)
* JWT scopes (upgrade) now resolves roles by id, not display name by @dfrnt-hoijnet in [#2539](https://github.com/terminusdb/terminusdb/pull/2539)
* Remove a debug log detected via #2530 by @dfrnt-hoijnet in [#2534](https://github.com/terminusdb/terminusdb/pull/2534)
* Fix GraphQL `__typename` and fragment resolution on dynamically generated types by @dfrnt-hoijnet in [#2551](https://github.com/terminusdb/terminusdb/pull/2551)
* Fix WOQL JSON boolean and list scalar insertion by @dfrnt-hoijnet in [#2546](https://github.com/terminusdb/terminusdb/pull/2546)

## New Contributors (thank you!!)
* @hideo67 made their first contribution in [#2532](https://github.com/terminusdb/terminusdb/pull/2532)
* @bixycler made their first contribution in [#2513](https://github.com/terminusdb/terminusdb/pull/2513)

**Full Changelog**: https://github.com/terminusdb/terminusdb/compare/v12.0.7...v12.0.8

# TerminusDB Server v12.0.7 Release Notes

## New clients
* Add Elixir Client link to README by @thanos in [#2455](https://github.com/terminusdb/terminusdb/pull/2455) (Wow 🚀)

## New functionality
* Apply explicit diffs by @Kidnix101 in [#2486](https://github.com/terminusdb/terminusdb/pull/2486)
* Add `unfold` parameter to the diff API endpoint by @hoijnet in [#2464](https://github.com/terminusdb/terminusdb/pull/2464)

## Maintenance and Bugfixes
* Fix RFC 3986 scheme detection in `uri_has_protocol/1` by @hoijnet in [#2458](https://github.com/terminusdb/terminusdb/pull/2458)
* Fix false patch conflict on xsd:decimal properties by @hoijnet in [#2462](https://github.com/terminusdb/terminusdb/pull/2462)
* Add `@shared` to rust change detection algorithm by @hoijnet in [#2478](https://github.com/terminusdb/terminusdb/pull/2478)
* docs: document protoc and make install-deps prerequisites for macOS build by @drernie in [#2502](https://github.com/terminusdb/terminusdb/pull/2502)

## New Contributors
* @Kidnix101 made their first contribution in [#2486](https://github.com/terminusdb/terminusdb/pull/2486)
* @drernie made their first contribution in [#2502](https://github.com/terminusdb/terminusdb/pull/2502)
* @thanos made their first contribution in [#2455](https://github.com/terminusdb/terminusdb/pull/2455)

**Full Changelog**: https://github.com/terminusdb/terminusdb/compare/v12.0.6...v12.0.7

# TerminusDB Server v12.0.6 Release Notes

## New functionality

* `@shared` class-level annotation for cascade-deleted shared documents, in [#2437](https://github.com/terminusdb/terminusdb/pull/2437)
* Add api to render handlebars embeddings, in [#2447](https://github.com/terminusdb/terminusdb/pull/2447)

## Bugfixes

* Fix `@ref` capture resolution with TaggedUnion variants, in [#2432](https://github.com/terminusdb/terminusdb/pull/2432)
* Fix silent document loss for non-ASCII characters in document API, in [#2450](https://github.com/terminusdb/terminusdb/pull/2450)
* fix: handle dicts/lists/numbers in SwapValue patches, in [#2438](https://github.com/terminusdb/terminusdb/pull/2438)

## Maintenance

* Bump dependencies: lodash flatted picomatch picomatch tar brace-expansion pytest form-data follow-redirects qs rand tar axios js-yaml to new versions

**Full Changelog**: https://github.com/terminusdb/terminusdb/compare/v12.0.5...v12.0.6-dev

# TerminusDB Server v12.0.5 Release Notes

## Enhancements
* Add diff and streaming to history endpoint and bugfix to document change detection by @hoijnet in https://github.com/terminusdb/terminusdb/pull/2397
* Enable group_by on more types - by fixing `unliterally` to handle compound terms by @hoijnet in https://github.com/terminusdb/terminusdb/pull/2403
* Support merge_repeats on document interface update too by @hoijnet in https://github.com/terminusdb/terminusdb/pull/2410

## Maintenance
* Bump minimatch from 3.1.3 to 3.1.5 in /tests by @dependabot[bot] in https://github.com/terminusdb/terminusdb/pull/2399
* Switch trivy to non-vulnerable version by @hoijnet in https://github.com/terminusdb/terminusdb/pull/2417

## Bugfixes
* Only run auto-optimize on write and with parent by @hoijnet in https://github.com/terminusdb/terminusdb/pull/2400
* Fix race condition: reject operations on databases still being created #2407 

**Full Changelog**: https://github.com/terminusdb/terminusdb/compare/v12.0.4...v12.0.5

# TerminusDB Server v12.0.4 Release Notes

The DFRNT team is very proud of this release. It is a signficant milestone in the 12.x release series.

**Highlights and core enhancements**:
* at least 10% performance increase or more for reasoning-heavy workloads thanks to swipl 10
* significant investment in lean memory usage and memory defragmentation for handling heavy sustained workloads
* schema context elements now managed atomically, introduced JSON for @context and @metadata elements in the schema.
* @context value as IRI in schema context, is provided as JSON-LD header value in document API if set (custom context)
* builds are prepared to be included in nixos
* system is now prepared for heavy-duty enterprise usage overall
* add cardinality functionality to `Set` (`Cardinality` is now deprecated)
* added `comment` predicate to WOQL.

## Features
* Add WOQL `comment` predicate by @hoijnet in [#2337](https://github.com/terminusdb/terminusdb/pull/2337)
* Add cardinality constraints to Set too, for consistency by @hoijnet in [#2339](https://github.com/terminusdb/terminusdb/pull/2339)
* Handle @metadata and @context keys starting with an @ properly (#1775) by @hoijnet in [#2344](https://github.com/terminusdb/terminusdb/pull/2344)
* Atomic context prefix management by @hoijnet in [#2350](https://github.com/terminusdb/terminusdb/pull/2350)
* Idempotent prefix creation by @hoijnet in [#2355](https://github.com/terminusdb/terminusdb/pull/2355)
* Implement `ChangeKey` migration for subdocument ID conformance by @hoijnet in [#2373](https://github.com/terminusdb/terminusdb/pull/2373)

## Bugfixes
* Ensure that xsd:anyURI is RFC3987 compliant for the URI/IRI by @hoijnet in [#2338](https://github.com/terminusdb/terminusdb/pull/2338)
* Address regression in optimize code due to cache eviction work in this dev version by @hoijnet in [#2348](https://github.com/terminusdb/terminusdb/pull/2348)
* Fix delegated database access pattern by @hoijnet in [#2347](https://github.com/terminusdb/terminusdb/pull/2347)
* Fix incorrect commit of label during optimization by @hoijnet in [#2353](https://github.com/terminusdb/terminusdb/pull/2353)
* tests: respect TERMINUSDB_EXEC_PATH override by @daniel-fahey in [#2362](https://github.com/terminusdb/terminusdb/pull/2362)
* Addressed schema migration bug for inherited properties by @hoijnet in [#2372](https://github.com/terminusdb/terminusdb/pull/2372)
* Add use-system-gmp feature flag for system GMP/MPFR by @daniel-fahey in [#2360](https://github.com/terminusdb/terminusdb/pull/2360)
* Fix SWI-Prolog 10 stack exhaustion and improve memory management by @hoijnet in [#2377](https://github.com/terminusdb/terminusdb/pull/2377)
* Fix eviction of memory for stale layers for #2301 by @hoijnet in [#2342](https://github.com/terminusdb/terminusdb/pull/2342)

## Maintenance
* Bump qs from 6.11.0 to 6.14.2 in /tests by @dependabot[bot] in https://[#2343](github.com/terminusdb/terminusdb/pull/2343 and [#2376](https://)github.com/terminusdb/terminusdb/pull/2376)
* Restore previsouly blocked push and pull tests by @hoijnet in [#2349](https://github.com/terminusdb/terminusdb/pull/2349)
* Bump lru from 0.11.1 to 0.16.3 in /src/rust by @dependabot[bot] in [#2354](https://github.com/terminusdb/terminusdb/pull/2354)
* Support for building both swipl 9 and 10 in TerminusDB by @hoijnet in [#2367](https://github.com/terminusdb/terminusdb/pull/2367)
* Bump bytes from 1.10.1 to 1.11.1 in /src/rust by @dependabot[bot] in [#2365](https://github.com/terminusdb/terminusdb/pull/2365)
* Bump diff from 5.2.0 to 5.2.2 in /tests by @dependabot[bot] in [#2361](https://github.com/terminusdb/terminusdb/pull/2361)
* Bump lodash from 4.17.21 to 4.17.23 in /tests by @dependabot[bot] in [#2363](https://github.com/terminusdb/terminusdb/pull/2363)
* CI: Use PR workflow for man page documentation updates by @hoijnet in [#2356](https://github.com/terminusdb/terminusdb/pull/2356)
* Enable customer-specific build support by @hoijnet in [#2375](https://github.com/terminusdb/terminusdb/pull/2375)

## Documentation
* Update documentation for capabilities endpoint, fixes #2340 by @hoijnet in [#2345](https://github.com/terminusdb/terminusdb/pull/2345)
* Fix openapi linting by @hoijnet in [#2352](https://github.com/terminusdb/terminusdb/pull/2352)
* docs: Update generated man page by @github-actions[bot] in [#2371](https://github.com/terminusdb/terminusdb/pull/2371)
* The woql.json specification now includes slice, set and comment predicates

## Deprecation
* `Cardinality` is deprecated, use `Set` instead.

## New Contributors
* @daniel-fahey made their first contribution in [#2362](https://github.com/terminusdb/terminusdb/pull/2362)

**Full Changelog**: https://github.com/terminusdb/terminusdb/compare/v12.0.2...v12.0.4

# TerminusDB Server v12.0.3 Release Notes

Non-release, use v12.0.4 instead!

# TerminusDB Server v12.0.2 Release Notes

## Bug fixes
* New set operators also work for non-admin users
  
**Full Changelog**: https://github.com/terminusdb/terminusdb/compare/v12.0.1...v12.0.2

# TerminusDB Server v12.0.1 Release Notes

## Enhancements
* Added `_count` query field to GraphQL for counting filtered results
* Added field-level `@unfold` schema annotation for controlling document expansion
* Added high-performance WOQL set operators (union, intersection, difference)

## Bug fixes
* Fixed sys:JSON numeric values now properly cast to other numeric types
* Fixed nested subdocument ID generation bug
* Fixed stray subdocument residue during deletion (v12.0.0 regression)
* Fixed Foreign type schema validation and inclusion in schema graph

## Maintenance and bug fixes
* Re-enabled in-memory server for testing
* Improved `make pr` workflow for accurate PR testing
* Reduced server startup delay
* Cleaned up Rust lifetime warnings and dead code
* Improved schema checker accuracy with additional test coverage
* Aligned `@unfold` with `@unfoldable` and prevented potential WOQL unfolding issues

## Other
* Updated release workflows for Docker and Snap coordination

# TerminusDB Server v12.0.0 Release Notes

A major release of TerminusDB. It forges a new path forward for this open source project. The on-disk storage format remains unchanged since the version 11 release and the changes are in stringency, precision and clarity of the graph database interfaces.

TerminusDB is maintained by our friends over at [dfrnt.com](https://dfrnt.com?utm_source=terminusdb) since 2025. They build the DFRNT Platform for Justified Trust.

Major changes overall in v12.0.0 since v11.1.17:
* High precision decimals capped at 20 decimal places, using rationals
* Auto-optimizer for continuous roll-ups now enabled by default
* JSON numbers are now used across interfaces, also for high precision
* Significantly enhanced dictionary and list support in WOQL
* Numerous bugs and issues fixed, for higher precision logic processing
* Unstructured JSON support, with high precision decimals support
* Security improvements (no-root docker image, fixed error handling)
* Dashboard component deprecated, yet possible to re-enable
* Significantly improved test coverage across the product and clients.

## Enhancements since 11.2-rc5
* Add support for new `slice()` operator for WOQL list item handling
* Enabled `dot()` to address parts of `path()` edge variable bindings
* New datatype introduced, `sys:Dictionary` for Document/DictionaryTemplate
* Document templates now have the internal `type_of()` name of `sys:Dictionary`
* Strings with JSON can now be typecast/transformed into `xdd:json` and back
* Addressing fields in `xdd:json` is now possible using `dot()`
* New `sys:Dictionary` can be typecast to and from `xdd:json`
* Added `idgen_random()` to JavaScript WOQL client.

## Bugfixes since 11.2-rc5
* Fix `path()` times{0,N} operator in path spec to correctly handle zero hops too.

## Consistency changes according to how TerminusDB should work since 11.2-rc5
* Added `RandomKey` type to WOQL (replaces `RandomIdgen` for consistency reasons)
* Replaced `random_idgen()` with `idgen_random()` in Python WOQL client
* Ensured accurate wildcard `path()` matching (such as .*), code relying on old incorrect behaviour may break, potentially returning duplicates.

# TerminusDB Server v11.2.0-rc5 Release Notes

## Maintenance and bug fixes
* `WOQL.dot()` works correctly again for addressing fields in documents

## Breaking changes, may break code relying on old behaviour
* `WOQL.group_by()` now automatically unwraps single-element templates

# TerminusDB Server v11.2.0-rc4 Release Notes

## Enhancements
* Free form JSON support with deduplication is back, using the sys:JSON type
* Arbitrary top level JSON values supported too, except for null; workaround: use Optional
* sys:JSON numbers are processed as capped BigDecimal/BigInt precision (beyond float/double)
* sys:JSON stores arbitrary precision decimals and integers up 256 digits each

## Other
* 5x faster internal Rust serde JSON parsing, instead of previous JSON parser

# TerminusDB Server v11.2.0-rc3 Release Notes

Release Candidate 3 brings improved error handling and observability, makes it possible again to run the dashboard component (or other static webapp dashboards), and further strengthens the core of TerminusDB with additional bug fixes.

## Enhancements
* Improved error handling and observability (#1631)
  * Added unique request IDs (UUID v4) to all error responses for easier debugging
  * Added W3C Trace Context support (traceparent header) for distributed tracing
  * Stack traces no longer exposed in HTTP responses (security improvement)
  * Error messages now include helpful Prolog error terms without exposing internal stack traces
  * New error type: `api:IncompatibleNumericComparison` for clearer numeric type mismatch errors
* Dashboard component is possible to enable manually, see [dashboard docs](https://terminusdb.org/docs/dashboard)

## Maintenance and bug fixes
* Ensure correct resulting type (floats are contagious)
* Fixed error message duplication between `api:error` and `api:message` fields
* Add specific error handling for common git-for-data error "api:RemoteDiverged"
* Fix string vs atom comparisons when patching enum values (#2141)

# TerminusDB Server v11.2.0-rc2 Release Notes

This marks a substantial release of TerminusDB with support for high precision calculations in the WOQL core, and with alignment to JSON, letting clients handling native JSON with high precision.

## Enhancements

* xsd:decimals are now normalized (2 and 2.0 are the same) fixing #2242
* greater, less and eq require commensurable types to compare (#2225)
* Auto optimizer plugin is now included by default for continuous performance

## Maintenance and bug fixes
* Further improvements to the build system
* group_by with decimals works as intended again (#2094)

# TerminusDB Server v11.2.0-rc1 Release Notes

## Enhancements
* Rationals are now used by default for all calculations (#128)
* JSON output is now consistent between WOQL, Document API and GraphQL:
  * Numbers are outputed as number, arbitrary size, capped at 20 decimals
* Dashboard component has been discontinued. A deprecation notice is shown at `/dashboard` with instructions for legacy usage. See [dashboard docs](https://terminusdb.org/docs/dashboard) for full documentation (#2238)

# TerminusDB Server v11.1.17 Release Notes

Thanks to new contributors @axefrog, @dfrnt-SigmundFuchs, and existing contributors @alexander-mart, @hoijnet. Version 11.1.15-16 were not fully released due to changes in the build system.

## Enhancements
* Ensure consistent WOQL AST with DeletedTriple and DeletedQuad (#2171)
* Fix docker-compose file, make the project start (#1939, #2051, #2162)
* Fix WOQL path delimiter issue (#2175)
* Documentation updates: new url, punctuation (#2169, #2170)
* Removed deprecated dashboard and reduced image size (#2192)

## Maintenance and bug fixes

* Fix GraphQL mutations (_insertDocument, _replaceDocument in #2174)
* Prevent crash due to improper handling of invalid cookies warning (#2216)
* Major upgrade of swipl from 9.0 to 9.2 (#2162)
* Add now handling SIGINT and SIGTERM for clean shutdown
* Numerous build system improvements ([full changelog](https://github.com/terminusdb/terminusdb/compare/v11.1.14...v11.1.16))
* Numerous library versions bumped ([full changelog](https://github.com/terminusdb/terminusdb/compare/v11.1.14...v11.1.16))

## Other
* Add missing dependencies to build process (#2153)

# TerminusDB Server v11.1.14 Release Notes

## Bug fixes
- Library updates and fixing build issues, minor release

# TerminusDB Server v11.1.13 Release Notes

## Enhancements
- Change to reflect new behaviour in swipl pack
- Removed TerminusCMS from README.md
- Update README.md
- README copy of clarification note about OPENAI_KEY not being mandatory
- Correction of the environment-variable in docker-compose.yml

## Bug Fixes
- Issue/2135 double content length, fixes #2135
- Sync with upstreams tus to fix to duplicated Content-Length header
- Reverse datetime order

# TerminusDB Server v11.1.12 Release Notes
## Enhancements
- Initial support for building with SWI-Prolog 9.2
- WOQL endpoint can now return streaming data (undocumented)
- WOQL endpoint can now take a library of WOQL parametric queries for use in complex queries
- Endpoints that take a graph resource can now take ordinary collection resources, optionally followed by '/schema' or '/instance' (the default)

## Bug Fixes
- Internal WOQL graph was being recreated every startup
- Looking up a single document that doesn't exist returned an error
- WOQL Dictionary templates were considered unbound when only partially filled in
- Edge condition in delta rollup dictionary translation triggered rust panics in deletion

## Other
- Changed query optimization to opt-in and disabled by default

# TerminusDB Server v11.1.11 Release Notes

## Enhancements
* Improved query cost estimations.
* Added "pin" which allows queries to be fixed during query reordering.

## Bug Fixes
* Improved test coverage of WOQL query optimizations significantly
* Fixed bug in `Eval` field order in WOQL.json and internal definitions.
* Fixed `Length` mode description
* Added `LexicalKey` and `HashKey` to definitions.
* Fixed lt/le behaviour in GraphQL (typo in code).

# TerminusDB Server v11.1.10 Release Notes

## Enhancements
* WOQL AST parser now infers types for values
* Changing '@metadata' or '@documentation' is now interpreted as a 'weakening' operation and will generate a migration
* document endpoint can now delete all documents of a type
* speed up deletions

# TerminusDB Server v11.1.9 Release Notes
## Enhancements
* path patterns in GraphQL can now have whitespace

## Bug fixes
* Fixes for reordering in query cost

# TerminusDB Server v11.1.8 Release Notes
## Enhancement
* Speed up db listing
* Add db list by organization
* Query cost estimations are more robust, and modalities are now used
  in reordering and enforced by the query compiler.

## Bug fixes
* Added type tracking of GraphQL names so that renaming bugs are rare
* Fix bug in indexing which caused GraphQL failure on embedding construction
* Add optimization flag to ask: now by default optimization does not take place

# TerminusDB Server v11.1.7 Release Notes
## Bug fixes
* More robust string conversions in graphql (#2010)
* Fix regression in index document endpoint (#2011)

# TerminusDB Server v11.1.6 Release Notes
## Bug fixes
* Fixed filtering over collections
* Fixed a GraphQL renaming bug which affected prefixed classes
* Fixed a GraphAL renaming bug in subsumption / class hierarchies
* Schema document for cardinalities now reflects documentation
  (returning `@min_cardinality` `@max_cardinality`)
* Return a more understandable error when attempting to replace a
  normal document with a JSON document.

## Enhancement
* GraphQL queries now anchor on values if they are presented in the
  filter.

# TerminusDB Server v11.1.5 Release Notes
## Bug fixes
* Schema changes no longer trigger errors on bare IRIs such as foreigns
* WOQL words that take a dictionary were broken due to query reordering
* Query reordering now respects regex operator modality

## Experimental
* GraphQL now has queries and mutations for the document API

# TerminusDB Server v11.1.4 Release Notes
## Bug fixes
* Fix query reordering for not and get document
* Document retrieval will now retrieve foreigns as bare IRIs
* GraphQL didn't work with backlinks when prefixes were involved
* The amount of work document retrieval is allowed to do per document is now limited, mitigating resource exhaustion

# TerminusDB Server v11.1.3 Release Notes
## Bug fixes
* Foreign types interact properly with collections now
* Document retrieval now always cycle detects

## Enhancements
* Unfoldable can now be used with cyclical types

## New
* Flag `merge_repeats` on document insert merges all inserts for the same id into a single document.

# TerminusDB Server v11.1.2 Release Notes

## Bug fixes
* GraphQL enum names were not mapped to their proper IRI format in some cases
* Server URI in container dashboard is no longer hardcoded

## Enhancement
* WOQL Query order of execution has been improved
* Sped up path traversal
* Schema migrations now support making classes abstract and/or unfoldable

## New
* New flag `merge_repeats` in document interface insert that merges documents with the same id


# TerminusDB Server v11.1.1-1 Release Notes

Very minor hotpatch release to include the new local dashboard.

## New

* New dashboard version (v6.0.9) which includes various fixes and enhancements, like the ability
  to properly close pull requests.

# TerminusDB Server v11.1.1 Release Notes

This release introduces a docker-compose deployment method which gets you all components of a fully-featured terminusdb setup:
* TerminusDB - the main database.
* VectorLink (experimental) - a database sidecar dedicated to storing, indexing and retrieving vectors by similarity, used for AI-enhanced search.
* terminusdb-change-request-api - an API for working with change requests.
* Terminusdb-dashboard - our dashboard for managing terminusdb, which now experimentally supports AI search and change requests.

Beyond that, this version brings various fixes and enhancements to our GraphQL support, our schema checking and migrations, and the document interface. Please read the detailed list below.

## Bug fixes
* multi-level graphql hierarchies were not always returning all objects.
* properties with prefixes didn't work properly in graphql.
* graphql reverse links did not work with sanitized names.
* graphql incorrectly filtered out 'id' from user-defined types.

## New

* docker-compose now comes bundled with vectorlink, local dashboard and pull request API.
* properties can now be inherited from multiple superclasses, and even redefined in a subclass, as long as they form a type-compatible hierarchy. The strictest form is actually applied. If the subclass defines a property that is not at least as strict as what was defined in the supers, this results in a schema error.
* graphql can now be made to not return subsumptions through the generated `include_children` argument.
* new environment variable `TERMINUSDB_TRUST_MIGRATIONS` will ensure that instance data is not re-checked when schemas change due to migrations, as migrations should in principle not result in any errors. As the migration feature is still relatively new, the default here is false, meaning that without this environment variable, all schema changes result in a recheck of all existing instance data. In the future, this default will likely change.

## Enhancements

* schema migration scripts now support changes to class hierarchies and key strategies.
* the graphql engine now keeps a small cache around of recent schemas to speed up repeated queries.

## Experimental

* graphql filters now support deep matches on IDs.
* document API has a new parameter `ids` on GET allowing you to submit a list of documents to retrieve at once.

# TerminusDB Server v11.1.0 Release Notes

## Bug fixes

* Fix ordering of graphql stringy numbers
* Adding type information to decimals
* Adding a correct diff using out of band value
* Prevent reserved words in GraphQL from being used
* Fix loading of triples

## New

* Add support for the TerminusDB semantic indexer for AI search capabilities
* Add ability to merge base layers with the `concat` command

## Enhancement

* Reduced memory usage
* Remove Google Analytics in Dashboard

# TerminusDB Server v11.0.6 Release Notes

## Bug fixes
* Unused optional properties would cause GraphQL to fail
* Enums were not working properly for collection types in GraphQL
* Incorrect version checking on system graphs caused superfluous graph updates on startup
* Modifications of classes with `@oneOf` would leave stale objects in the schema graph
* Diffing sets now works
* Fix error reporting when pushing nonexistent remotes
* GraphQL did not work properly with `@oneOf` properties
* Memory leak in document API
* Crash when processing several compressed requests in the same session

## New
* On schema modifications, a migration will be inferred when possible.
* New options added to document interface
** `allow_destructive_migration`: Allow for inference of migrations that will also modify instance data. If set, the schema modification will also automatically transform any instance objects already in the database.
** `require_migration`: This will cause the request to fail for schema changes for which no migration can be inferred.

## Enhancement
* diff endpoint now has `start` and `count` options for paged results
* Improve memory footprint when retrieving lots of documents through the document API
* Support JSON objects in GraphQL

# TerminusDB Server v11.0.5 Release Notes
## Bug fixes
* diff endpoint was mishandling subdocuments

# TerminusDB Server v11.0.4 Release Notes
## New
* New history API to find out when an object changed

## Enhancement
* Keep loaded layers in an LRU cache for faster repeated queries
* Optimize will now also optimize schema layers
* Improved memory use during commits and squashes

## Experimental
* New endpoint for schema migrations which also transforms existing data
* Support updating a schema from a target branch as long as there is a migration

# TerminusDB Server v11.0.3 Release Notes

## Bug fixes

* Prevent early failure on full schema replace where id is missing
* Support stringy filters on all stringy types, not just strings
* Return 204 on doc delete (and disable chunking for non-gets)
* Fix inversion naming issue. This causes issues when using non-standard GraphQL class names

## New

* Adding Patch Endpoint for Resources
* Implement pinned organization ENV variable to keep data products of whole organizations/teams in memory

# TerminusDB Server v11.0.2 Release Notes

## Bug fixes
* On replace, schema documentation entities were not cleaned up properly
* Fix support for ne (not equal) operator in graphql

# TerminusDB Server v11.0.1 Release Notes

## Backwards-incompatible changes
* Document replacement allowed insertion of nested documents, even
  without the create option specified. We decided that this was a bug,
  and made it so that this now errors, unless the create option is
  specified. This is backwards-incompatible, but we believe that this
  is the correct behavior. If your code relies on nested documents
  being inserted, make sure you specify the create option. Note that
  this is just about nested documents which are top-level
  types. Subdocuments are not affected.

## New

* Introduced support for a grpc label store as an alternative to file-based label lookup [terminusdb-labs/terminusdb-grpc-labelstore](https://github.com/terminusdb-labs/terminusdb-grpc-labelstore)
* Implemented local clone
* Implement user impersionation in the CLI tool
* Added a pre-commit hook to allow implementation of custom schema validations

## Enhancements

* Pinned system schema graph so it is only loaded once
* Reduced amount of hash roundtrips for newly generated passwords to speed up login
* Disabled authentication on the ok endpoint for faster roundtrip
* Removed default SWI-Prolog HTTP server welcome message
* Improved db list speed

## Bug fixes
* Fixed startup message when no store is present
* Ensured that all users automatically have all capabilities of anonymous
* Delete the stale database if a clone fails
* Fix SSL issues in fetch and push: newer version of openssl errors when a connection is closed unexpectedly
* Fix accidental insertion of duplicate nested documents
* Fixed GYear support

# TerminusDB Server v11.0.0 Release Notes

## Backwards-Incompatible Changes

* This release changes the storage format of TerminusDB. After
  installing this version, you will also need to upgrade your storage
  directory, or the server will not start. A conversion tool is
  provided at
  [terminusdb-10-to-11](https://github.com/terminusdb/terminusdb-10-to-11). This
  is also bundled with
  [terminusdb-bootstrap](https://github.com/terminusdb/terminusdb-bootstrap).
* TerminusDB 11 now responds to `xsd:integer`, `xsd:decimal`, and all
  of the unbounded sub-types of these two objects in the document
  interface with strings. This is because many (even most) JSON
  libraries can not handle arbitrary precision integers, and (few if
  any) can handle arbitrary precision floats. It should still be
  possible to submit documents using integers or floats, but when
  returned they will be strings.

## Enhancements

* New Storage backend
  - Added typed storage for a wide variety of XSD types, reducing
    storage overhead and improving search performance
  - Introduce a layer archive format reducing storage use and latency
    and simplifying interchange.
* GraphQL `_type` added to objects to return the exact rather than subsumed type
* Added `@unfoldable` document flag to frames
* Add `@metadata` to frames

## Bug fixes

* Fixed a bug in inverse fields in GraphQL
* Removed extraneous system objects from GraphQL schema
* Improved completeness of GraphQL schema handling
* Added x-method-override header to CORS
* Fixed GraphQL naming bug leading to GraphQL schema crashes

# TerminusDB Server v10.1.11 Release Notes

## Enhancements

* GraphQL now deals with more TerminusDB schemata
* Add JSON formatted logs for welcome message
* Consumer role now has expanded privileges enabling public access for clones
* Context insert/replace now gives a more understandable error
* We now check the store version before startup to prevent version mismatch between server and store during upgrades

## Bug fixes

* Fix JWT lib build
* Expanded error handling for fetch
* WOQL AST was incorrect for some WOQL words which specify the graph
* Fix subsumption in document retrieval
* Fix subsumption in GraphQL retrieval

# TerminusDB Server v10.1.10 Release Notes

## Enhancements
+ Add ability to filter by multiple IDs in GraphQL
* Collections over base types
* Add Graphql backlinks
* Prevent exhaustive list comparisons in diff
* Path queries added to GraphQL

## Bug fixes

* Fix dangling reference check, improves performance on deletion
* Remove TERMINUSDB_LOG_PATH ENV as it caused a crash
* Graphiql is not hardcoded to localhost:6363 anymore
* Avoid framing json metadata

# TerminusDB Server v10.1.9 Release Notes

## Enhancements
+ Add new ENV variable called `TERMINUSDB_DASHBOARD_PATH` to set
  the dashboard path at compile time.

## Bug fixes
+ Fix crash when using some special unicode characters because
  the length of those characters were wrongly calculated.
+ Fix set property inheritance in doc retrieval.

# TerminusDB Server v10.1.8 Release Notes

## Enhancements
+ GraphQL endpoint at localhost:6363/api/graphql/ORG/DB
+ GraphiQL endpoint for testing available at localhost:6363/graphiql/ORG/DB
+ GraphQL automatic loading of Schema in GraphQL schema
+ GraphQL search and retrieval
+ New HEAD call for document endpoint, which makes it easy to check for existence
+ Add ARM64 support
+ New dashboard version: 0.0.10

## Bug fixes
+ Anonymous users now results in an auth with an explicit URI in the systemDB
+ Triple load interface now has better error reporting and is more robust
+ `@metadata` bugs on ingest / exgest fixed for classes.
+ Diff no longer returns explicit IDs for subdocuments, and does not compare IDs
+ sys:Unit now interacts correctly with Option

# TerminusDB Server v10.1.7 Release Notes

## Bug fixes
+ Better serialization/deserialization of Prolog strings, prevents
  crashes on unexpected characters
+ Fix group\_by query in dashboard
+ Fix time travel in dashboard
+ Fix bad parsing of xsd:Name
+ Fix corrupted data products on wrong prefixes

## Enhancements
+ Add new Dashboard version
+ Add xsd:Name and xsd:anyUri property type support in dashboard
+ Use new terminusdb-client version in dashboard

# TerminusDB Server v10.1.6 Release Notes

## Bug fixes
+ Escaped characters in json documents were escaped twice

# TerminusDB Server v10.1.5 Release Notes

## Enhancements
+ Trig files can now be loaded directly
+ Improved speed of document retrieval through new rust backend
+ Json responses are now a single line
+ Triple endpoint will now return turtle files if the right Accept header is specified
+ Grant endpoint improved to take names rather than IRIs
+ Squash added to CLI
+ Improve performance of forward references during document insert
+ Document interface can now handle 'reverse links' where subdocuments specify how they link back to their document, rather than the other way around

## Bug fixes
+ Fixed inheritance of multi-language documentation
+ Fixed handling of literals with language tags
+ Db name length is now validated properly before database creation is attempted
+ Document interface errors from woql are now properly reported
+ Frame endpoint now reports oneof properties properly
+ Fix woql typeof
+ Prefixes are now more properly recognized, allowing use of colons in contracted IRIs
+ Proper error reporting on diff
+ Better error handling for log
+ Captures didn't work in full replace

# TerminusDB Server v10.1.4 Release Notes

## Enhancements

+ New version of TerminusDB dashboard
+ Add multilanguage support in schemas
+ Add free (untyped) JSON metadata to classes

## Bug fixes

+ Fix serious performance regression ([#1401](https://github.com/terminusdb/terminusdb/pull/1401))
+ Fix JSONDocument type is not linkable from Option, Set, List, Array (issue #1278)

# TerminusDB Server v10.1.3 Release Notes

## Enhancements

+ Pretty print lists
+ Better error messages
+ Add count option to `terminusdb log`
+ Users can now cast strings to 'sys:Top' in WOQL allowing them to
  treat a string as a node in the graph.

## Bug fixes

+ Improved error handling
+ Fixed password change bug, where a user would lose its capabilities when password changed.
+ Fix bug in WOQL inserting typed lists. (#1349)
+ Fix IANA code recognition
+ Fix read lock errors
+ Check inheritance of non-existing classes

# TerminusDB Server v10.1.2 Release Notes

## Enhancements
+ Added data product and user management dashboard
+ Speed up for raw JSON processing, especially large arrays
+ User Management Endpoints added
+ OpenAPI Specification of Endpoints expanded and added to source
+ Allow configurable name in JWT
+ Classes can be marked unfoldable, to get default unfolding of
  trees. Classes which have circularities leading to infinite
  unfoldings, will give an error
+ Added api/log route, so that history of a data product can be obtained
+ Added api/list and `terminusdb db list` to CLI to list databases with enhanced
  metadata display
+ Branches can be diffed by name, rather than commit now.
+ Added `terminusdb db update` to CLI
+ Added `terminusdb reset` to CLI

## Bug fixes
+ Referential integrity checking over-conservatism fixed
+ Raw JSON can now be used in containers (Lists, Sets, Arrays)
+ Path queries with path{n,m} fixed to be more forgiving about n and m
  arguments (strings will be parsed as ints)
+ Various error handling improvements to CLI
+ Fixed bug in enum checking of containers (Lists, Sets, Arrays)
+ Fixed enum inference to allow full enum URI

## Other
+ DB_SPEC explained in man page

# TerminusDB Server v10.1.1 Release Notes

## Enhancements
+ Added snap distribution
+ CLI query and log commands can now output as json
+ CLI apply command added for applying patches
+ Document ID list returned in various CLI commands made to print in a uniform way

## Bug fixes
+ CLI branch command fixed
+ CLI doc command query switch fixed
+ CLI diff argument processing fix
+ Fix inference subsumption order
+ Resolved double dependency on tokio in store backend
+ Fix -c flag on CLI document replace

## Other
+ Integration test suite refactored

# TerminusDB Server v10.1.0 Release Notes

## Enhancements
+ Change default query thread count to number of hardware threads
+ Opening a layer no longer uses a read lock. Locks are now only used for
  writes.
+ Insert and query arbitrary JSON documents as either top-level documents or as
  subdocuments.

## Other
+ Improve the build process by reducing duplication between Makefile and
  Dockerfile. Use DOCKER_BUILDKIT=1 to support building the enterprise
  distribution and to speed up the build.

# TerminusDB Server v10.0.25 Release Notes

## Bug fixes
+ Fix cost calculations to make a more accurate diff
+ Add missing error-checking on database creation
+ Halt on closed user output in the CLI
+ Handle empty environment variables in the CLI
+ Fix WOQL using so resolution works on absolute descriptors
+ Improve robustness of CLI commands:
  - clone
  - push
  - pull
  - query

## Enhancements
+ Replace elaboration with type inference in the document interface
+ Add squash commit to apply the diff between two commits to a branch
+ Add explicit copy to diff
+ New CLI commands:
  - diff
  - log
  - doc delete
  - doc replace
+ New CLI command flags:
  - doc insert: --full-replace
  - doc get: many new flags

## Other
+ Integrate `terminus_store_prolog` directly into TerminusDB

# TerminusDB Server v10.0.24 Release Notes
## Bug fixes
+ full_replace on schemas ignored newly submitted prefixes
+ For push operations, TUS will now submit proper Content-Length header

## Enhancements
+ CLI tool now has a --version flag that reports the version

# TerminusDB Server v10.0.23 Release Notes
## Bug fixes
+ Fix full_replace flag handling of duplicate IDs
+ Push can now overwrite a remote branch if this remote branch has no commits
+ Ensure that push, pull, fetch and clone all work with TerminusX

## Enhancements
+ Refactor full_replace to reuse code path with normal insert
+ Support chunked document retrieval
+ Document interface no longer has a timeout
+ Update build instruction documentation
+ Improved integration tests to run CLI tests without deleting an existing store

# TerminusDB Server v10.0.22 Release Notes
## Enhancement
+ Speed improvement to document interface
+ Add WOQL document templates to simplify inserting and updating documents via
  WOQL
+ Add JSON diff between objects and commits

## Other
+ Make unit tests run concurrently properly

# TerminusDB Server v10.0.21 Release Notes
## Bug fixes
+ Fix to allow optional `@comment` in `@documentation`

## Enhancement
+ Add `@context` to class frames
+ Add preliminary support for Content-Encoding compression to some endpoints
+ Minor speedup in document insertion

# TerminusDB Server v10.0.20 Release Notes
## Bug fixes
+ Fix: Forward id capture was capturing unexpanded ID

## Enhancement
+ Introducing cardinality type family

## Other
+ Various CI fixes to run unit tests properly

# TerminusDB Server v10.0.19 Release Notes
## Other
+ Use default user and password for tests
+ Use environment variable for CLI tests

# TerminusDB Server v10.0.18 Release Notes
## Bug fixes
+ Fix QueryResource post and url
+ Fix operation id logging so nothing gets wrapped in quotes
+ Fix WOQL document updates with random key type
+ Type definitions with type families are now properly checked to ensure their contained type exists
+ More endpoints now properly report errors when the database does not exist
+ Unit type handling is now more robust

## Enhancement
+ upgrade SWI-prolog to 8.4.2 in the docker container
+ Info endpoint reports the hash of the commit terminusdb was built with
+ On startup, TerminusDB now reports its version number
+ Common data layers are now pinned in memory

## Other
+ Added benchmark tests
+ Added CLI tests

# TerminusDB Server v10.0.17 Release Notes
## Bug fixes
+ Fix valuehash generation for multidimensional arrays
+ Fix patch cost calculations
+ Cardinality failure on inherited tagged union in combination with optional

## Enhancement
+ Allow optional comment on db creation

## Other
+ Removed message api endpoint
+ Moved various unit tests into the integration tests

# TerminusDB Server v10.0.16 Release Notes
## Enhancements
+ Patch and diff api endpoints
+ Multi-dimensional arrays
+ Data version header is now returned and accepted
+ Various improvements to error messages

## Bug fixes
+ Id capture did not work properly with transaction retries

# TerminusDB Server v10.0.15 Release Notes
## Bug fixes
+ id capture did not work with document arrays
+ subdocuments could be submitted as root documents

# TerminusDB Server v10.0.14 Release Notes
## New
+ id capture: during document insert and replace, it is now possible
  to capture an id and then refer to it in another document, allowing
  for easy document linking

# TerminusDB Server v10.0.13 Release Notes
## Bug fixes
+ utf-8 handling is now the default for json input
+ enums could not be documented
+ schema endpoint did not work properly with enums and `@oneOf`
+ floats could not be queried

## Enhancement
+ New flag compress_ids replaces prefixed. prefixed deprecated but
  retained for backwards compatibility.
+ schema endpoint will now return all types if none is specified
+ new environment variables `TERMINUSDB_INSECURE_USER_HEADER_ENABLED`
  and `TERMINUSDB_INSECURE_USER_HEADER`. if the enabled header is set
  to true, the content of the given header will be interpreted as
  containing the authenticated user, with no further authentication
  checks taking place. This can be used to plug in an external
  authentication mechanism.
+ Upgraded to the latest version of SWI-Prolog

# TerminusDB Server v10.0.12 Release Notes
## Bug fixes
+ Query parameter is ignored.
+ Type parameter is ignored for queries.
+ Subsumption check between specified type and match document type is reversed.

# TerminusDB Server v10.0.11 Release Notes
## New
+ `@oneOf` property in type definitions for disjoint properties as a
  generalization of tagged unions.

## Bug fixes
+ Cardinality bug fixes.
+ More robust request parameter checking.

## Enhancements
+ Frame generation can now generate frames for all classes at once.
+ Speed improvements in schema checking.
+ Tagged unions can now be inherited.

# TerminusDB Server v10.0.10 Release Notes

## Bug fixes
+ Improved handling of '@id' and '@type' for strange, non string
  values.

## Enhancements
+ Optimizations to improvement performance of the document interface.
+ Document paths now include an "any-forward" and "any-backward" by
  omiting the predicate from the 'PathPredicate' or 'InversePathPredicate'
+ Insert or Update functionality added to the document interface.
  which allows updating or inserting.

# TerminusDB Server v10.0.9 Release Notes
## Bug fixes
+ References to documents were dropped on document replacement
+ booleans handled incorrectly in document interface

## Enhancements
+ Improvements to error reporting
+ Speed improvements to schema checking

# TerminusDB Server v10.0.8 Release Notes
## New
+ Performance enhancements to document interface
+ Better transaction retry back-off parameters
+ New integration tests to improve correctness checking in CI

## Bug fixes
+ Schema document deletion bug fixed
+ Better error handling
+ More complete handling of JSON-LD format
+ Fixed WOQL IsA handling
+ Fixed behaviour of some WOQL update words

# TerminusDB Server v10.0.7 Release Notes
## Bug fixes
+ Enum triples were not properly type-checked
+ Authorization issues with graph filters
+ Document queries could not search for enums and uris

## Other
+ Remove obsolete code concerning unmaintained console

# TerminusDB Server v10.0.6 Beta Release Notes
## Bug fixes
+ Fix appimage build
+ Better error handling

# TerminusDB Server v10.0.5 Release Notes
## Bug fixes
+ Update version number in info

# TerminusDB Server v10.0.4 Release Notes
## New
+ New header `X-Operation-ID` for submitting an operation id which is included in json log records made during a request
+ All json log records made during a request now contain a requestId field
+ All authentication attempts are now logged

## Bug fixes
+ Wrong version reported in the info endpoint
+ Key values not normalized properly in id generation
+ New empty branches have no context object
+ Banner message prints weekday locale-dependent in otherwise english message
+ Banner message prints server name incorrectly

# TerminusDB Server v10.0.3 Release Notes
## New
+ Logging backend has been replaced with structured logging

## Bug fixes
+ Floats not marshalled correctly
+ Fallback route handler for unknown paths
+ Improved error reporting

# TerminusDB Server v10.0.2 Release Notes

## New
+ Enable keys with collections or optional fields
+ Include release management document

## Bug fixes
+ Better managment of keys and key error reporting

# TerminusDB Server v10.0.1 Release Notes

## Bug fixes

+ Numerous bug fixes
+ Error reporting improvements

# TerminusDB Server v10.0.0 Release Notes

## New
+ JSON schema interface - build schemas using a simple JSON format.
+ Radically simplified document interface - you can insert, update and query JSON documents.
+ JSON documents can refer to other documents in the graph.

## Bug fixes

+ Improvements to datatype coverage and correctness.

## Backwards-Incompatible Changes

+ TerminusDB no longer supports OWL schema validation.
+ The WOQL JSON interchange format has changed to enable WOQL documents to be savable and retrievable from within TerminusDB.

# TerminusDB Server v4.2.3 Release Notes

## New

+ Use new Rust-Prolog bridge for storage backend

# TerminusDB Server v4.2.2 Release Notes

## New

+ Add new TerminusDB console with performance improvements

# TerminusDB Server v4.2.1 Release Notes

## New

+ Coverage of all xsd types in casting, JSON-LD and storage
+ TypeOf now allows you to get the type of languages or nodes (as 'owl:Thing')
+ Expose internal RandomIdgen for generating unique URIs
+ New startup flag (--memory) to start TerminusDB in memory mode, without persistent storage
+ Optimized database listing, added JSON output in command line
+ Added memory only mode for non-persistent TerminusDB instances
+ Speed improvement for `terminusdb list`
+ Clearer errors

## Bug fixes

+ Improved robustness of casting.
+ Fix round-trip of dates and integers in Turtle
+ Throw error if no csv of the given name exists when using get_csv
+ Correct super-user permission scoping for various actions
+ Correct race condition in optimize for system graph and meta graph
+ Add imprecise rollups to avoid crash on poorly specified boundaries
+ Fixed organization filter being too strict

# TerminusDB Server v4.2.0 Release Notes

## New

+ Large data transfers over TUS protocol
+ Delta rollups are now used for more graph types
+ Optimize utilizes an exponential rollup strategy
+ Document interface with CRUD actions
+ Support for adding JSON documents
+ New frame for adding class choices
+ New branch management actions: squash, reset, delete, optimize
+ Refresh button to reload data in table

## Bug fixes

+ Casting fixes
+ Improve error reporting in user creation
+ Improve robustness of transaction retry
+ Fix cardinality calculation for subproperties
+ Fixed problem with prefixes parameter in query panel

## Changes

+ Switch to google cdn
+ Various speedups

## Improvements

+ Improved speed of database storage size calculation


# TerminusDB Server v4.1.1 Release Notes

## New

+ Add rpm build
+ Optimize uses delta rollups

## Bug fixes

+ JWT support was not working in the compiled binary, it is working now


# TerminusDB Server v4.1.0 Release Notes

## New

+ Add deb repo
+ Multiple witness flag, it allows to return all witnesses of failure during a WOQL query

## Bug fixes

+ Bug in push fixed related to push histories
+ Fix frame logic
+ Fix certificate bug on compiled versions
+ Error response on rebase is fixed


# TerminusDB Server v4.0.0 Release Notes

## New

+ Added "typeof" to WOQL allowing extraction or filtering of types from arbitrary nodes or datapoints
+ Added some CURL connection examples
+ CSV loading and updating
+ Automatic CSV schema generation
+ Allow embedded "usings" with appriopriate expansion of prefixes according to which database is referred to in the using
+ New CLI interface
+ Mac OS version released
+ Model Building Tool

## Bug fixes

+ Fix CORS headers on get request for CSV
+ Fixed handling of dates in typecasting
+ Schema validation error handling improved

# TerminusDB Server v3.0.7 Release Notes

## Bug fixes

+ Fix Windows tray icon error bug

# TerminusDB Server v3.0.6 Release Notes

## Bug fixes

+ Fix subject-object iterator

# TerminusDB Server v3.0.5 Release Notes

This is a feature and bugfix release

## New

+ Add tabling and compilation of schema definitions for faster document access
+ Speed improvements to literal marshalling

## Bug fixes

+ Fix long standing reporting issue on missing classes
+ Increased default stack-size because large packs are stack allocated and can cause stack-overflow on small stacks.
+ Improved determinism in frame code.

# TerminusDB Server v3.0.3 Release Notes

This is a feature and bugfix release

## New

+ Added reverse path queries allowing backwards follow in graph regular expressions for path
+ New word "immediately" which does non-backtracking side-effects
+ Force flag now allows database deletion to work even when database is not finalised
+ Expose additions and removals (deltas) to the WOQL query API

## Bug fixes

+ Add proper handling for rdf:langString

# TerminusDB Server v3.0.0 Release Notes

This is our TerminusDB Server v3 liberation release. We have removed
the masters from our default branching.

## New

+ Reset API allows reseting branch to arbitrary commit
+ Squash API operation now available
+ Default branch is now called main and not master
+ Added much more extensive coverage of API in the api.owl.ttl ontology
+ Fixed some schema errors in woql.owl.ttl
+ Added boolean flag (`all_witnesses`) for returning all or only the first witness from schema checks.
+ Improvements to schema checking. Most large inserts with schema will be 40% faster

## Backwards-Incompatible Changes

+ Default branch will be set to main and not master, so that some
  calls which relied on master being default will fail. This can be
  fixed in all cases by doing a branch operation from master to main.
+ By default only one witness is now returned in WOQL queries in which
  the resulting database violates schema constraints.

## Bug fixes

+ Improved the API for organisation management
+ Improved CORS handling on some calls

# TerminusDB Server v2.0.6 Release Notes

This is largely a bug fix and cleanup release. We focused on improving error handling and code maintanability.

## New

+ Better overall error handling.
+ Extended create db API to allow users to specify whether they want a schema or not.
+ Improved JWT handling for authentication.
+ Added API for role and organisation creation.
+ Extensive work on making capability checking more robust.
+ First draft of auto-generating `.md` files from loaded ontologies.
+ Turtle files can now be read with WOQL.get using "by order of"
  parameter list with three elements.
+ Posted files can now be processed by WOQL.get

## Changes

+ Fixed API endpoint for WOQL.put which allows us to dump to CSV

## Backwards-Incompatible Changes

+ Errors are now largely structured as JSON-LD carrying with them a type which
  is defined in `terminus-schema/api.owl.ttl`. This should make it much easier
  for clients to determine the exact meaning of an error, and allows Error reporting
  to be documented in an ontology.

## Bug fixes

+ Handling of floating point numbers has been improved to stop some spurious type errors.
+ Fixed a utf-8 encoding issue encountered when loading remote csvs.


# TerminusDB Server v2.0.5 Release Notes

## Changes

+ New TerminusDB Console
+ Bug fixes

# TerminusDB Server v2.0.4 Release Notes

## Changes

+ New version of terminusdb-console

# TerminusDB Server v2.0.3 Release Notes

## New

+ Implemented Clone, Push and Pull

## Changes

+ The `TERMINUSDB_SERVER_PUBLIC_URL` environment variable is now ignored. TerminusDB is now fully location-agnostic.
+ Added `TERMINUSDB_SERVER_PACK_DIR` environment variable, determining where swi-prolog packages will be installed.
  This was added to make it easier to offer alternative distributions of TerminusDB in the future.

## Bug fixes

+ CORS handling has been changed to reflect Origin on authenticated requests.

# TerminusDB Server v2.0.2 Release Notes

## New

+ Provide HTTPS support and the ability to set your own certs

## Bug fixes

+ The built-in web console now works on different ports
+ The built-in web console now works on different hosts

# TerminusDB Server v2.0.1 Release Notes

## Bug Fixes

+ Resolution of resource descriptors now attempts to resolve relative
  to the current context before trying to resolve as an absolute path.
+ woql:Size was using a database path predicate which was not imported
  causing it to fail.

# TerminusDB Server v2.0.0 Release Notes

## New

TerminusDB Server now implements databases as a tiered structure which
tracks deltas on collections of graphs. This tiered structure
includes:

+ Meta data graph: Holds information about the local and all remote
  repositories assocated with a given database.
+ Commit Graph: A graph containing information about all commits,
  their authors, a comment, and associated branches.
+ Instance and Schema Graphs: These graphs containing the actual data.

These new structural changes to the underlying store allow users to
perform a number of git-like operations. This includes:

+ Time-travel on databases: You can run queries, browse documents or
  view the schema at any previous commit.
+ Branching: You can branch from any current branch or reference (a
  previous commit).

Several new querying capabilities have been added:

+ Regular path queries allowing the user to query recursively using
  combinations of intermediate predicates resulting in both end-point
  nodes and the particular path as a list of edge objects.
+ Database size and triple count can be queried
+ You can choose a specific resource to query including: the meta-data
  graph, the commit graph, a collection of instance or schema graphs,
  or a particular commit.

## Backwards-Incompatible Changes

+ The storage approach has changed dramatically and so previous
  databases can not be read directly by the new TerminusDB. Upgrades
  require re-ingesting data.

+ The previous version of TerminusDB used JSON as an interchange for
  WOQL ASTs. The current version uses JSON-LD, which is a
  serialisation of RDF. This enables us to store WOQL queries in a
  database and provides a schema documentation of the WOQL query language.

## Bug Fixes

+ Transactional logic in TerminusDB 1.0 had surprising outcomes when
  backtracking over inserts. We currently treat inserts as
  non-backtracking destructive updates.
+ WOQL.when is not required in order to perform updates.
