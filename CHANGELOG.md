# Changelog

## Unreleased

### Breaking

- Query limits are on by default. `Schema` has a new `security` field, set to
  `security.default_config()` by `query.build` and `schema.schema()`. Change it
  with `schema.with_security`. `SecurityConfig` has new `max_fields` and
  `allow_introspection` fields; set the latter to `False` to reject
  `__schema` and `__type` queries.
- `execute_query`, `execute_query_with_variables`, `mochi.execute` and batch
  requests now validate the query. Before, only `execute_query_with_context`
  did, so queries with unknown directives or unused variables, which the spec
  rejects, used to run.
- `executor.get_or_parse` no longer adds to the document cache. Use
  `executor.prepare` to parse, check and validate a query.

### Fixed

- A field without a resolver returned its whole value from the parent and
  ignored the client's selection, so every key of a nested object reached the
  response (relay connections, payload types, plain maps). Such values now go
  through the same path as resolver results.
- A fragment that spreads itself (`fragment A on T { ...A }`) made execution
  loop forever.
- Fragments that spread each other twice made validation and execution take
  exponential time.
- The validator rejected fragments on interface and union types, and reported
  variables used only in directive arguments as unused.
- Variables were not checked against custom scalars (`parse_value` was never
  called) or input object types (missing, unknown or mistyped fields were
  accepted). List variables lost their coerced items, rejected `null` items,
  and a single value was not wrapped in a list.
- Parsing took time quadratic in the number of tokens, because each token
  lookup walked the token list from the start. A 32,000-token query took
  about 15 s; it now takes about 30 ms.
- When the document cache was full it stopped caching for good. It now starts
  over, and skips queries over 64 KiB.
- A crashed request in a parallel batch made the caller wait 30 s and then
  return a raw Erlang tuple. Crashes and timeouts are now errors in the result.

## 3.0.0

Selection projection — resolvers can read the client's field selection and
fetch only the columns they need instead of `select *`.

(Supersedes the reverted 2.1.0, which shipped the breaking change below as a
minor by mistake.)

### Breaking

- `schema.FieldDefinition` gained a required `columns: ColumnSource` field.
  Code that constructs `FieldDefinition(...)` directly must pass it — use
  `schema.DerivedColumn` for the previous default. The `types` / `query`
  builders are unaffected.

### Added

- `mochi/selection` — read the selection set in a resolver via
  `schema.selection(ctx)`, then `names`, `has`, `find`, `children`,
  `for_type`, `columns`, and the `argument` / `int_argument` /
  `string_argument` / `bool_argument` accessors. `SelectedField` is the
  entry type.
- Column declarations live next to the field: `types.from_columns`,
  `types.no_columns`, `schema.field_columns`, `schema.field_no_columns`,
  `schema.resolved_columns`, and the `ColumnSource` type. An undeclared
  field asks for its own name in snake_case, so a forgotten declaration
  fails at the database instead of silently dropping data.
- `query.selected_columns` for the common "columns to select" case, and
  `query.check_columns` to verify declarations against a real table in a
  test.
- `document_cache.new_with_min_size` to configure the minimum query size
  worth caching.

### Changed

- `document_cache` skips caching queries below 200 bytes — re-parsing them
  is cheaper than the cache round-trip — and uses tuned ETS options.

## 2.0.0

Tighten the public API and rewrite the lexer + JSON hot paths.

Thanks to [@lpil](https://github.com/lpil) for the reviews that drove
these changes.

### Breaking

- `json.encode` and `json.encode_pretty` return `Result(String, EncodeError)`.
  Unsupported runtime shapes (tuples, functions, references, …) surface as
  errors instead of silently encoding as `null`. The `encode_dict`,
  `encode_list`, `encode_string_value`, `encode_int`, `encode_float_value`,
  `encode_bool`, and `encode_null` helpers were unused and have been removed.
- SDL type names switched from screaming acronym to PascalCase: `SDLDocument` →
  `SdlDocument`, `SDLToken` → `SdlToken`, `SDLLexerError` → `SdlLexerError`,
  `SDLLexerState` → `SdlLexerState`, `SDLTokenWithPosition` →
  `SdlTokenWithPosition`, `SDLParser` → `SdlParser`, `SDLParseError` →
  `SdlParseError`, `SDLLexError` → `SdlLexError`, `SDLType` → `SdlType`,
  `SDLValue` → `SdlValue`.
- `schema.ExecutionContext.user_context` is now an opaque `UserContext`, not
  `Dynamic`. Construct via `schema.user_context(value)`. Read with
  `schema.read_user_context(uc, decoder)` or the existing
  `schema.context_accessor(decoder)`.
- `schema.execution_context(user_context: a)` is generic — pass any app type
  directly without `to_dynamic`.
- `schema.ResolverInfo` gained an `args: Args` field. Direct constructor
  calls must supply it.
- `schema.FieldDefinition.topic_fn` takes `mochi/args.Args` instead of
  `Dict(String, Dynamic)`.
- `query.query_with_args`, `query.mutation_with_args`,
  `query.subscription_with_args`, and `types.field_with_args` resolvers take
  `Args`. Same change for the `query.get_*` family — most callers compile
  unchanged because they were already calling `query.get_optional_int(args, "limit")`.
- `middleware.auth_middleware` extractor takes `UserContext`.
- Module paths moved under `mochi/internal/`: `mochi/ast`,
  `mochi/lexer`, `mochi/sdl_ast`, `mochi/sdl_lexer`, `mochi/sdl_parser`.

### Added

- `mochi/args` — opaque `Args` type plus typed `get_*` accessors and a
  structured `ArgError`.
- `mochi/output` — typed `Value` ADT used by the JSON encoder.
- `schema.UserContext`, `schema.user_context`, `schema.read_user_context`.

### Performance

- `mochi/internal/lexer` consumes a `BitArray` directly via prefix
  pattern-matching and captures lexemes by span-slicing instead of per-byte
  string concat. Tokenizing a kilobyte-class query goes from ~12 ms to
  ~30 µs on Erlang.
- `mochi/internal/sdl_lexer` follows the same playbook.
- `json.encode_pretty` walks the typed `output.Value` tree with `string_tree`
  rather than grapheme-popping its own JSON output (~1.5×).
- `scalars.date` and `scalars.uuid` use `bit_array.byte_size` and indexed
  byte access; no `string.to_graphemes` allocation.
- `schema_printer.print_value` and `introspection.serialize_default_value`
  drop their multi-decoder cascades for a single-pass `output.from_dynamic`.

## 1.0.0

First stable release. Same code as 0.5.0 cleanup; promoted to 1.0 to mark
the public API as stable for Hex.

### Changed
- Trimmed demo `main` and `create_demo_schema` from `mochi.gleam`; the
  module now only re-exports `parse`, `execute`, and `new_schema`.
- Removed `demo_schema_printing` from `mochi/schema_printer`.
- Dropped unused FFI files (`mochi_ffi.erl`, `mochi_random_ffi.erl`) and the
  internal `mochi_benchmark` script.

## 0.5.0

### Added
- `mochi/decoders` helpers for `build` callbacks (#6)
- Repeatable directives and the `VARIABLE_DEFINITION` directive location
- SDL type extensions (`extend type`) in `sdl_parser` and `mochi/schema`

### Fixed
- DataLoader dedup
- Stricter input coercion errors
- Propagate SDL lex errors and validate directive locations
- Reject empty type extensions per GraphQL spec §3.13
- Directives-only extensions, O(1) orphan lookup, deterministic ordering

### Changed
- Stabilised the public API for 1.0
- Removed `build_without_cache` and redundant encoders in tests

## 0.4.0

Initial public release.
