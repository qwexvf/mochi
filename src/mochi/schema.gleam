//// Core schema types and execution context for GraphQL.
////
//// This module provides:
//// - Schema type definitions (ObjectType, FieldType, ScalarType, etc.)
//// - ExecutionContext for managing DataLoaders and middleware
//// - Builder functions for constructing schemas
////
//// ## ExecutionContext with DataLoaders
////
//// ```gleam
//// // Create context with multiple loaders
//// let ctx = schema.execution_context(types.to_dynamic(dict.new()))
////   |> schema.with_loaders([
////     #("pokemon", pokemon_loader),
////     #("trainer", trainer_loader),
////   ])
////
//// // Load by ID (handles context threading automatically)
//// let #(ctx, pokemon) = schema.load_by_id(ctx, "pokemon", 25)
//// let #(ctx, trainers) = schema.load_many_by_id(ctx, "trainer", [1, 2, 3])
//// ```
////
//// ## Schema Building
////
//// ```gleam
//// let my_schema = schema.schema()
////   |> schema.query(query_type)
////   |> schema.mutation(mutation_type)
////   |> schema.add_type(schema.ObjectTypeDef(user_type))
////   |> schema.add_directive(auth_directive)
//// ```

import gleam/dict.{type Dict}
import gleam/dynamic.{type Dynamic}
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import gleam/string
import mochi/args
import mochi/dataloader.{type DataLoader}
import mochi/document_cache
import mochi/security

// Direct FFI call to avoid import cycle with telemetry module
@external(erlang, "mochi_time_ffi", "monotonic_time_ns")
fn get_timestamp_ns() -> Int

// Forward declarations for types defined in other modules
// These are opaque references to avoid circular dependencies

/// Opaque type for telemetry context (defined in mochi/telemetry.gleam)
pub type TelemetryContext

/// Function type for middleware execution - avoids circular dependency with middleware.gleam
pub type MiddlewareFn =
  fn(String, FieldDefinition, ResolverInfo, Resolver) -> Result(Dynamic, String)

/// Events emitted during GraphQL execution for telemetry/instrumentation.
/// These are emitted by the executor and passed to the `telemetry_fn` if one is configured.
pub type SchemaEvent {
  /// Query parsing is about to start.
  SchemaParseStart
  /// Query parsing has completed.
  SchemaParseEnd(success: Bool, duration_ns: Int)
  /// Query validation is about to start.
  SchemaValidationStart
  /// Query validation has completed.
  SchemaValidationEnd(success: Bool, error_count: Int, duration_ns: Int)
  /// A field resolver is about to be called.
  SchemaFieldStart(field_name: String, parent_type: String, path: List(String))
  /// A field resolver has completed.
  SchemaFieldEnd(
    field_name: String,
    parent_type: String,
    path: List(String),
    success: Bool,
    duration_ns: Int,
  )
  /// A GraphQL operation is about to be executed.
  SchemaOperationStart(operation_name: Option(String))
  /// A GraphQL operation has completed.
  SchemaOperationEnd(
    operation_name: Option(String),
    success: Bool,
    error_count: Int,
  )
  /// DataLoader batch was executed.
  SchemaDataLoaderBatch(loader_name: String, batch_size: Int, duration_ns: Int)
}

/// Callback for receiving schema execution events.
/// Wire this up to a telemetry handler (e.g. via `telemetry.to_schema_fn/1`).
pub type TelemetryFn =
  fn(SchemaEvent) -> Nil

// Core schema types
pub type Schema {
  Schema(
    query: Option(ObjectType),
    mutation: Option(ObjectType),
    subscription: Option(ObjectType),
    types: Dict(String, TypeDefinition),
    directives: Dict(String, DirectiveDefinition),
    document_cache: Option(document_cache.DocumentCache),
    /// Limits checked on every query before validation. None disables them.
    security: Option(security.SecurityConfig),
  )
}

/// Custom directive definition
pub type DirectiveDefinition {
  DirectiveDefinition(
    name: String,
    description: Option(String),
    arguments: Dict(String, ArgumentDefinition),
    locations: List(DirectiveLocation),
    is_repeatable: Bool,
    handler: Option(DirectiveHandler),
  )
}

/// Handler function for custom directives
/// Takes the directive arguments and field value, returns modified value or error
pub type DirectiveHandler =
  fn(Dict(String, Dynamic), Dynamic) -> Result(Dynamic, String)

/// Locations where a directive can be used
pub type DirectiveLocation {
  // Executable locations (query/mutation/subscription)
  QueryLocation
  MutationLocation
  SubscriptionLocation
  FieldLocation
  FragmentDefinitionLocation
  FragmentSpreadLocation
  InlineFragmentLocation
  VariableDefinitionLocation
  // Type system locations (schema definition)
  SchemaLocation
  ScalarLocation
  ObjectLocation
  FieldDefinitionLocation
  ArgumentDefinitionLocation
  InterfaceLocation
  UnionLocation
  EnumLocation
  EnumValueLocation
  InputObjectLocation
  InputFieldDefinitionLocation
}

pub type TypeDefinition {
  ObjectTypeDef(object_type: ObjectType)
  ScalarTypeDef(scalar_type: ScalarType)
  EnumTypeDef(enum_type: EnumType)
  InterfaceTypeDef(interface_type: InterfaceType)
  UnionTypeDef(union_type: UnionType)
  InputObjectTypeDef(input_object_type: InputObjectType)
}

pub type ObjectType {
  ObjectType(
    name: String,
    description: Option(String),
    fields: Dict(String, FieldDefinition),
    interfaces: List(InterfaceType),
  )
}

pub type FieldDefinition {
  FieldDefinition(
    name: String,
    description: Option(String),
    field_type: FieldType,
    arguments: Dict(String, ArgumentDefinition),
    resolver: Option(Resolver),
    is_deprecated: Bool,
    deprecation_reason: Option(String),
    /// Optional topic resolver for subscription fields.
    /// Maps resolved arguments + context to a pub/sub topic string.
    topic_fn: Option(fn(args.Args, ExecutionContext) -> Result(String, String)),
    rich_resolver: Option(RichResolver),
    /// Where this field's data comes from, for selection projection.
    /// See `ColumnSource`.
    columns: ColumnSource,
  )
}

/// Which storage columns a field needs, so `query.selected_columns` can derive a
/// projection from the schema instead of a hand-written mapping.
///
/// The default is `DerivedColumn`, never "no columns": a field nobody declared
/// still asks for something, so a wrong guess surfaces as a database error
/// rather than as a silently blank row.
pub type ColumnSource {
  /// Undeclared: the column is the field name in snake_case (`fullName` ->
  /// `full_name`).
  DerivedColumn
  /// The columns this field needs. One field may need several
  /// (`fullName` -> `first_name`, `last_name`).
  Columns(names: List(String))
  /// This field needs no column of its own — a join, or a value computed from
  /// columns that other fields already claim.
  NoColumns
}

/// Declare the columns a field needs.
pub fn field_columns(
  field: FieldDefinition,
  names: List(String),
) -> FieldDefinition {
  FieldDefinition(..field, columns: Columns(names))
}

/// Declare that a field needs no column of its own.
pub fn field_no_columns(field: FieldDefinition) -> FieldDefinition {
  FieldDefinition(..field, columns: NoColumns)
}

/// The columns a field needs, applying the `DerivedColumn` default.
pub fn resolved_columns(field: FieldDefinition) -> List(String) {
  case field.columns {
    Columns(names) -> names
    NoColumns -> []
    DerivedColumn -> [snake_case(field.name)]
  }
}

/// `fullName` -> `full_name`, `publishedAt` -> `published_at`, `userID` ->
/// `user_id`, `HTTPStatus` -> `http_status`. Already-snake names pass through.
pub fn snake_case(name: String) -> String {
  to_snake(string.to_graphemes(name), None, "")
}

fn to_snake(
  chars: List(String),
  previous: Option(String),
  acc: String,
) -> String {
  case chars {
    [] -> acc
    [char, ..rest] ->
      to_snake(
        rest,
        Some(char),
        acc <> piece(char, previous: previous, next: first(rest)),
      )
  }
}

fn first(chars: List(String)) -> Option(String) {
  list.first(chars) |> option.from_result
}

/// One character's contribution to the snake_case name.
fn piece(
  char: String,
  previous previous: Option(String),
  next next: Option(String),
) -> String {
  case is_upper(char), opens_word(previous, next) {
    False, _ -> char
    True, True -> "_" <> string.lowercase(char)
    True, False -> string.lowercase(char)
  }
}

/// A capital opens a new word when it follows a lowercase character or digit
/// (`fullName`), or when it ends a run of capitals that a lowercase character
/// continues (`HTTPStatus` -> `http_status`).
fn opens_word(previous: Option(String), next: Option(String)) -> Bool {
  case holds(previous, continues_word) {
    True -> True
    False -> holds(previous, is_upper) && holds(next, continues_word)
  }
}

fn holds(char: Option(String), predicate: fn(String) -> Bool) -> Bool {
  option.map(char, predicate) |> option.unwrap(False)
}

/// Lowercase letters and digits continue the current word; `_` already separates.
fn continues_word(char: String) -> Bool {
  char != "_" && !is_upper(char)
}

fn is_upper(char: String) -> Bool {
  string.uppercase(char) == char && string.lowercase(char) != char
}

pub type FieldType {
  NonNull(inner: FieldType)
  List(inner: FieldType)
  Named(name: String)
}

pub type ArgumentDefinition {
  ArgumentDefinition(
    name: String,
    description: Option(String),
    arg_type: FieldType,
    default_value: Option(Dynamic),
  )
}

pub type ScalarType {
  ScalarType(
    name: String,
    description: Option(String),
    serialize: fn(Dynamic) -> Result(Dynamic, String),
    parse_value: fn(Dynamic) -> Result(Dynamic, String),
    parse_literal: fn(Dynamic) -> Result(Dynamic, String),
  )
}

pub type EnumType {
  EnumType(
    name: String,
    description: Option(String),
    values: Dict(String, EnumValueDefinition),
  )
}

pub type EnumValueDefinition {
  EnumValueDefinition(
    name: String,
    description: Option(String),
    value: Dynamic,
    is_deprecated: Bool,
    deprecation_reason: Option(String),
  )
}

/// Type resolver function that determines the concrete type at runtime
pub type TypeResolver =
  fn(Dynamic) -> Result(String, String)

pub type InterfaceType {
  InterfaceType(
    name: String,
    description: Option(String),
    fields: Dict(String, FieldDefinition),
    resolve_type: Option(TypeResolver),
  )
}

pub type UnionType {
  UnionType(
    name: String,
    description: Option(String),
    types: List(ObjectType),
    resolve_type: Option(TypeResolver),
  )
}

pub type InputObjectType {
  InputObjectType(
    name: String,
    description: Option(String),
    fields: Dict(String, InputFieldDefinition),
  )
}

pub type InputFieldDefinition {
  InputFieldDefinition(
    name: String,
    description: Option(String),
    field_type: FieldType,
    default_value: Option(Dynamic),
  )
}

// Resolver type
pub type Resolver =
  fn(ResolverInfo) -> Result(Dynamic, String)

pub type RichResolverPayload =
  #(String, option.Option(dict.Dict(String, Dynamic)))

pub type RichResolver =
  fn(ResolverInfo) -> Result(Dynamic, RichResolverPayload)

/// Opaque holder for user-provided execution context data.
///
/// Resolvers expect a *specific* user context type — the one their app
/// configured. Exposing the raw `Dynamic` in `ExecutionContext` lied about
/// that: it advertised "any data here" when in fact the system requires
/// the app's chosen type. `UserContext` keeps the runtime erasure
/// (necessary because the executor doesn't know the app's type) but stops
/// the lie at the type level.
///
/// Use [`user_context`](#user_context) to wrap a value, and either
/// [`context_accessor`](#context_accessor) for typed reads, or
/// [`read_user_context`](#read_user_context) for one-off reads.
pub opaque type UserContext {
  UserContext(inner: Dynamic)
}

/// Wrap an app-defined value so it can be carried through the executor.
pub fn user_context(value: a) -> UserContext {
  UserContext(coerce_to_dynamic(value))
}

/// Read the wrapped value back, decoding into an app-defined type.
pub fn read_user_context(
  uc: UserContext,
  decoder: decode.Decoder(a),
) -> Result(a, String) {
  decode.run(uc.inner, decoder)
  |> result.map_error(fn(errs) {
    list.map(errs, fn(e) { e.expected <> " at " <> string.inspect(e.path) })
    |> string.join(", ")
  })
}

@external(erlang, "gleam_stdlib", "identity")
fn coerce_to_dynamic(value: a) -> Dynamic

/// Context for GraphQL execution, including DataLoader instances
pub type ExecutionContext {
  ExecutionContext(
    /// Custom user context data. Construct via `schema.user_context(value)`,
    /// read via `schema.context_accessor` or `schema.read_user_context`.
    user_context: UserContext,
    /// DataLoader instances for batching and caching
    data_loaders: Dict(String, DataLoader(Dynamic, Dynamic)),
    /// Optional middleware function for field resolution
    middleware_fn: Option(MiddlewareFn),
    /// Optional telemetry context for instrumentation (opaque, legacy)
    telemetry: Option(TelemetryContext),
    /// Optional telemetry event callback — receives SchemaEvents during execution.
    /// Use `telemetry.to_schema_fn/1` to bridge to a full TelemetryConfig.
    telemetry_fn: Option(TelemetryFn),
    /// What the client selected on the value this resolver returns. Set by the
    /// executor before each resolver call. Computed on demand, so a resolver
    /// that never asks pays nothing — read it via `selected_fields`,
    /// `has_selection`, `selection_of`, or `selection` for the whole list.
    selection: Selection,
  )
}

/// A field the client asked for, plus its own sub-selection.
///
/// `name` is the schema field name, never the response alias, so it maps
/// straight onto a column allowlist. Meta fields (`__typename`, `__schema`,
/// `__type`) are excluded, and `@skip`/`@include` are already applied.
/// Entries are merged by name, so the same field selected twice with different
/// arguments appears once with the union of its sub-selections.
pub type SelectedField {
  SelectedField(
    name: String,
    /// Concrete object type names this field applies to, or `None` when it was
    /// selected unconditionally. Set when the field appeared inside a fragment
    /// carrying a type condition; interfaces and unions are expanded to their
    /// concrete members, so a resolver returning one of several types can ask
    /// for exactly its own fields via `selected_fields_for`.
    only_for: Option(List(String)),
    /// Arguments written on this field, with variables substituted. Raw literal
    /// shapes — not coerced against the schema, so schema defaults are absent
    /// and enum values arrive as strings.
    arguments: Dict(String, Dynamic),
    /// Storage columns this field needs, taken from the schema — declared with
    /// `types.from_columns` / `types.no_columns`, or the field name in
    /// snake_case when undeclared. `query.selected_columns` sums these, so no
    /// hand-written field-to-column mapping is needed.
    columns: List(String),
    children: List(SelectedField),
  )
}

/// The selection carried by an ExecutionContext, computed on first read.
///
/// Building it walks the query's selection set, so it is deferred: resolvers
/// that ignore the selection never pay for it. Each read recomputes, so bind it
/// once (`let selected = schema.selection(ctx)`) when using it repeatedly.
pub opaque type Selection {
  Selection(force: fn() -> List(SelectedField))
}

/// An unconditional selected field with no arguments — the common shape when
/// building a selection by hand in tests.
pub fn selected_field(
  name: String,
  children: List(SelectedField),
) -> SelectedField {
  SelectedField(
    name: name,
    only_for: None,
    arguments: dict.new(),
    columns: [snake_case(name)],
    children: children,
  )
}

/// Information passed to field resolvers.
///
/// `args` is the typed view; `arguments` is the legacy raw dict. New
/// resolvers should read via `args.get_string(info.args, "id")` etc.
/// `arguments` is kept so existing resolvers keep compiling, and so
/// callers that need to forward the raw dict can.
pub type ResolverInfo {
  ResolverInfo(
    parent: Option(Dynamic),
    arguments: Dict(String, Dynamic),
    args: args.Args,
    context: ExecutionContext,
    info: Dynamic,
  )
}

// Execution Context helpers

/// Create a new execution context. The `user_context` value can be any
/// app-defined type; it is wrapped opaquely and surfaced to resolvers via
/// `context_accessor` / `read_user_context`.
pub fn execution_context(
  user_context user_context_value: a,
) -> ExecutionContext {
  ExecutionContext(
    user_context: UserContext(coerce_to_dynamic(user_context_value)),
    data_loaders: dict.new(),
    middleware_fn: None,
    telemetry: None,
    telemetry_fn: None,
    selection: Selection(fn() { [] }),
  )
}

/// The fields the client selected on the value this resolver returns.
///
/// Computed on first read, so a resolver that never asks pays nothing. Each call
/// recomputes, so bind it once and pipe it through `mochi/selection`:
///
/// ```gleam
/// let selected = schema.selection(ctx)
/// selected |> selection.columns(always: ["id"])
/// ```
pub fn selection(context: ExecutionContext) -> List(SelectedField) {
  context.selection.force()
}

/// Set the selection on a context — useful for testing a resolver's projection
/// logic without running a query.
pub fn with_selection(
  context: ExecutionContext,
  fields: List(SelectedField),
) -> ExecutionContext {
  ExecutionContext(..context, selection: Selection(fn() { fields }))
}

/// Set a selection computed on first read. The executor uses this so a resolver
/// that ignores the selection never pays for building it.
pub fn with_lazy_selection(
  context: ExecutionContext,
  compute: fn() -> List(SelectedField),
) -> ExecutionContext {
  ExecutionContext(..context, selection: Selection(compute))
}

/// Create a typed accessor for `user_context`. Define once per app, use in every resolver.
///
/// ```gleam
/// // context.gleam
/// pub const get_user_id = schema.context_accessor(decode.optional(decode.string))
///
/// // resolver
/// let auth = ctx |> context.get_user_id |> require_auth
/// use uid <- result.try(auth)
/// ```
pub fn context_accessor(
  decoder: decode.Decoder(a),
) -> fn(ExecutionContext) -> Result(a, String) {
  fn(ctx: ExecutionContext) { read_user_context(ctx.user_context, decoder) }
}

/// Set middleware function on an execution context
pub fn with_middleware(
  context: ExecutionContext,
  middleware: MiddlewareFn,
) -> ExecutionContext {
  ExecutionContext(..context, middleware_fn: Some(middleware))
}

/// Set telemetry on an execution context
pub fn with_telemetry(
  context: ExecutionContext,
  telemetry: TelemetryContext,
) -> ExecutionContext {
  ExecutionContext(..context, telemetry: Some(telemetry))
}

pub fn with_loader(
  context: ExecutionContext,
  name: String,
  loader: DataLoader(Dynamic, Dynamic),
) -> ExecutionContext {
  ExecutionContext(
    ..context,
    data_loaders: dict.insert(context.data_loaders, name, loader),
  )
}

/// Get the middleware function from context
pub fn get_middleware(context: ExecutionContext) -> Option(MiddlewareFn) {
  context.middleware_fn
}

/// Get the telemetry context
pub fn get_telemetry(context: ExecutionContext) -> Option(TelemetryContext) {
  context.telemetry
}

/// Update the telemetry context
pub fn update_telemetry(
  context: ExecutionContext,
  telemetry: TelemetryContext,
) -> ExecutionContext {
  ExecutionContext(..context, telemetry: Some(telemetry))
}

/// Set a telemetry callback function on the execution context.
/// This function is called for each SchemaEvent emitted during execution.
/// Use `telemetry.to_schema_fn/1` to bridge a TelemetryConfig to this callback.
pub fn with_telemetry_fn(
  context: ExecutionContext,
  telemetry_fn: TelemetryFn,
) -> ExecutionContext {
  ExecutionContext(..context, telemetry_fn: Some(telemetry_fn))
}

/// Get the telemetry callback function from the execution context
pub fn get_telemetry_fn(context: ExecutionContext) -> Option(TelemetryFn) {
  context.telemetry_fn
}

/// Get a DataLoader from the execution context
pub fn get_data_loader(
  context: ExecutionContext,
  name: String,
) -> Result(DataLoader(Dynamic, Dynamic), String) {
  case dict.get(context.data_loaders, name) {
    Ok(loader) -> Ok(loader)
    Error(_) ->
      Error("DataLoader '" <> name <> "' not found in execution context")
  }
}

/// Update a DataLoader in the execution context
pub fn update_data_loader(
  context: ExecutionContext,
  name: String,
  loader: DataLoader(Dynamic, Dynamic),
) -> ExecutionContext {
  ExecutionContext(
    ..context,
    data_loaders: dict.insert(context.data_loaders, name, loader),
  )
}

/// Add multiple DataLoaders to the execution context at once
///
/// ## Example
///
/// ```gleam
/// let ctx = schema.execution_context(user_ctx)
///   |> schema.with_loaders([
///     #("pokemon", pokemon_loader),
///     #("move", move_loader),
///     #("trainer", trainer_loader),
///   ])
/// ```
pub fn with_loaders(
  context: ExecutionContext,
  loaders: List(#(String, DataLoader(Dynamic, Dynamic))),
) -> ExecutionContext {
  list.fold(loaders, context, fn(ctx, loader_pair) {
    let #(name, loader) = loader_pair
    with_loader(ctx, name, loader)
  })
}

/// Load a value using a named DataLoader, returning updated context and result
///
/// This handles the context threading automatically.
///
/// ## Example
///
/// ```gleam
/// let #(ctx, result) = schema.load(ctx, "pokemon", dataloader.int_key(25))
/// ```
pub fn load(
  context: ExecutionContext,
  loader_name: String,
  key: Dynamic,
) -> #(ExecutionContext, Result(Dynamic, String)) {
  case get_data_loader(context, loader_name) {
    Ok(loader) -> {
      let start_ns = get_timestamp_ns()
      let #(new_loader, result) = dataloader.load(loader, key)
      let duration_ns = get_timestamp_ns() - start_ns

      // Emit DataLoader batch telemetry if configured
      case context.telemetry_fn {
        Some(fn_) -> fn_(SchemaDataLoaderBatch(loader_name, 1, duration_ns))
        None -> Nil
      }

      let new_ctx = update_data_loader(context, loader_name, new_loader)
      #(new_ctx, result)
    }
    Error(e) -> #(context, Error(e))
  }
}

/// Load multiple values using a named DataLoader
///
/// ## Example
///
/// ```gleam
/// let keys = list.map([1, 2, 3], dataloader.int_key)
/// let #(ctx, results) = schema.load_many(ctx, "pokemon", keys)
/// ```
pub fn load_many(
  context: ExecutionContext,
  loader_name: String,
  keys: List(Dynamic),
) -> #(ExecutionContext, List(Result(Dynamic, String))) {
  case get_data_loader(context, loader_name) {
    Ok(loader) -> {
      let batch_size = list.length(keys)
      let start_ns = get_timestamp_ns()
      let #(new_loader, results) = dataloader.load_many(loader, keys)
      let duration_ns = get_timestamp_ns() - start_ns

      // Emit DataLoader batch telemetry if configured
      case context.telemetry_fn {
        Some(fn_) ->
          fn_(SchemaDataLoaderBatch(loader_name, batch_size, duration_ns))
        None -> Nil
      }

      let new_ctx = update_data_loader(context, loader_name, new_loader)
      #(new_ctx, results)
    }
    Error(e) -> #(context, list.map(keys, fn(_) { Error(e) }))
  }
}

/// Load an entity by Int ID using a named DataLoader
///
/// Convenience wrapper for the common case of loading by integer ID.
///
/// ## Example
///
/// ```gleam
/// let #(ctx, pokemon) = schema.load_by_id(ctx, "pokemon", 25)
/// ```
pub fn load_by_id(
  context: ExecutionContext,
  loader_name: String,
  id: Int,
) -> #(ExecutionContext, Result(Dynamic, String)) {
  load(context, loader_name, dataloader.int_key(id))
}

/// Load multiple entities by Int IDs using a named DataLoader
///
/// ## Example
///
/// ```gleam
/// let #(ctx, pokemon_list) = schema.load_many_by_id(ctx, "pokemon", [1, 4, 7, 25])
/// ```
pub fn load_many_by_id(
  context: ExecutionContext,
  loader_name: String,
  ids: List(Int),
) -> #(ExecutionContext, List(Result(Dynamic, String))) {
  let keys = list.map(ids, dataloader.int_key)
  load_many(context, loader_name, keys)
}

// Builder API
pub fn schema() -> Schema {
  Schema(
    query: None,
    mutation: None,
    subscription: None,
    types: dict.new(),
    directives: dict.new(),
    document_cache: None,
    security: Some(security.default_config()),
  )
}

/// Set the query limits (depth, aliases, expanded fields, ...) checked
/// before every query. Use `security.no_limits()` to turn them off.
pub fn with_security(
  schema: Schema,
  config: security.SecurityConfig,
) -> Schema {
  Schema(..schema, security: Some(config))
}

pub fn query(schema: Schema, query_type: ObjectType) -> Schema {
  Schema(..schema, query: Some(query_type))
}

pub fn mutation(schema: Schema, mutation_type: ObjectType) -> Schema {
  Schema(..schema, mutation: Some(mutation_type))
}

pub fn subscription(schema: Schema, subscription_type: ObjectType) -> Schema {
  Schema(..schema, subscription: Some(subscription_type))
}

pub fn add_type(schema: Schema, type_def: TypeDefinition) -> Schema {
  let type_name = case type_def {
    ObjectTypeDef(obj) -> obj.name
    ScalarTypeDef(scalar) -> scalar.name
    EnumTypeDef(enum) -> enum.name
    InterfaceTypeDef(interface) -> interface.name
    UnionTypeDef(union) -> union.name
    InputObjectTypeDef(input) -> input.name
  }

  Schema(..schema, types: dict.insert(schema.types, type_name, type_def))
}

// Object type builder
pub fn object(name: String) -> ObjectType {
  ObjectType(name: name, description: None, fields: dict.new(), interfaces: [])
}

pub fn description(obj: ObjectType, desc: String) -> ObjectType {
  ObjectType(..obj, description: Some(desc))
}

pub fn field(obj: ObjectType, field_def: FieldDefinition) -> ObjectType {
  ObjectType(..obj, fields: dict.insert(obj.fields, field_def.name, field_def))
}

pub fn implements(obj: ObjectType, interface: InterfaceType) -> ObjectType {
  ObjectType(..obj, interfaces: [interface, ..obj.interfaces])
}

// Field definition builder
pub fn field_def(name: String, field_type: FieldType) -> FieldDefinition {
  FieldDefinition(
    name: name,
    description: None,
    field_type: field_type,
    arguments: dict.new(),
    resolver: None,
    is_deprecated: False,
    deprecation_reason: None,
    topic_fn: None,
    rich_resolver: None,
    columns: DerivedColumn,
  )
}

pub fn deprecated(field: FieldDefinition, reason: String) -> FieldDefinition {
  FieldDefinition(
    ..field,
    is_deprecated: True,
    deprecation_reason: Some(reason),
  )
}

pub fn deprecated_no_reason(field: FieldDefinition) -> FieldDefinition {
  FieldDefinition(..field, is_deprecated: True, deprecation_reason: None)
}

pub fn field_description(
  field: FieldDefinition,
  desc: String,
) -> FieldDefinition {
  FieldDefinition(..field, description: Some(desc))
}

pub fn argument(
  field: FieldDefinition,
  arg_def: ArgumentDefinition,
) -> FieldDefinition {
  FieldDefinition(
    ..field,
    arguments: dict.insert(field.arguments, arg_def.name, arg_def),
  )
}

pub fn resolver(
  field: FieldDefinition,
  resolve_fn: Resolver,
) -> FieldDefinition {
  FieldDefinition(..field, resolver: Some(resolve_fn))
}

pub fn rich_resolver_fn(
  field: FieldDefinition,
  resolve_fn: RichResolver,
) -> FieldDefinition {
  FieldDefinition(..field, rich_resolver: Some(resolve_fn))
}

// ============================================================================
// Guards
// ============================================================================
// Guards run before the resolver and can short-circuit with an error.
// If the guard returns Ok(Nil), the resolver proceeds normally.
// If the guard returns Error(message), the resolver is skipped.

/// A guard function that runs before the resolver.
/// Returns Ok(Nil) to allow the resolver to proceed, or Error(message) to reject.
pub type FieldGuard =
  fn(ResolverInfo) -> Result(Nil, String)

/// Add a guard to a field definition.
/// The guard runs before the resolver — if it returns Error, the resolver is skipped.
/// Multiple guards can be stacked by calling this function multiple times;
/// each new guard wraps the previous resolver+guards, so all must pass.
pub fn guard(field: FieldDefinition, guard_fn: FieldGuard) -> FieldDefinition {
  case field.resolver {
    Some(current_resolver) -> {
      let guarded = fn(info: ResolverInfo) {
        use _ <- result.try(guard_fn(info))
        current_resolver(info)
      }
      FieldDefinition(..field, resolver: Some(guarded))
    }
    None -> field
  }
}

/// Add multiple guards to a field definition.
/// Guards are checked in list order — the first guard in the list is checked first.
///
/// ```gleam
/// schema.field_def("secret", schema.string_type())
///   |> schema.resolver(my_resolver)
///   |> schema.guards([require_auth, require_admin])
///   // require_auth is checked first, then require_admin
/// ```
pub fn guards(
  field: FieldDefinition,
  guard_fns: List(FieldGuard),
) -> FieldDefinition {
  // Apply in reverse so that the first guard in the list ends up as the
  // outermost wrapper and is therefore checked first.
  list.fold(list.reverse(guard_fns), field, fn(f, g) { guard(f, g) })
}

/// Combine guards with AND logic — all must pass (checked in list order).
/// Returns a single guard that fails with the first error encountered.
pub fn all_guards(guard_fns: List(FieldGuard)) -> FieldGuard {
  fn(info: ResolverInfo) { list.try_each(guard_fns, fn(g) { g(info) }) }
}

/// Combine guards with OR logic — at least one must pass.
/// Returns a single guard that succeeds if any guard passes,
/// or fails with the last error if all fail.
pub fn any_guard(guard_fns: List(FieldGuard)) -> FieldGuard {
  fn(info: ResolverInfo) {
    case guard_fns {
      [] -> Error("No guards provided")
      _ -> try_any_guard(guard_fns, info, "No guards passed")
    }
  }
}

fn try_any_guard(
  guards: List(FieldGuard),
  info: ResolverInfo,
  last_error: String,
) -> Result(Nil, String) {
  case guards {
    [] -> Error(last_error)
    [g, ..rest] ->
      case g(info) {
        Ok(Nil) -> Ok(Nil)
        Error(e) -> try_any_guard(rest, info, e)
      }
  }
}

// ============================================================================
// Simple Field Helpers
// ============================================================================
// These helpers reduce boilerplate for Dynamic-based schemas where fields
// are extracted from a Dict parent.

import gleam/dynamic/decode

/// Create a resolver that auto-extracts a field from parent by name
pub fn auto_resolver(field_name: String) -> Resolver {
  fn(info: ResolverInfo) {
    case info.parent {
      Some(parent) -> {
        case decode.run(parent, decode.dict(decode.string, decode.dynamic)) {
          Ok(d) -> {
            case dict.get(d, field_name) {
              Ok(value) -> Ok(value)
              Error(_) -> Error("Field not found: " <> field_name)
            }
          }
          Error(_) -> Error("Invalid parent type")
        }
      }
      None -> Error("No parent")
    }
  }
}

/// Add a field with auto-resolver (extracts field by name from parent)
pub fn auto_field(
  obj: ObjectType,
  name: String,
  field_type: FieldType,
) -> ObjectType {
  let f =
    FieldDefinition(
      name: name,
      description: None,
      field_type: field_type,
      arguments: dict.new(),
      resolver: Some(auto_resolver(name)),
      is_deprecated: False,
      deprecation_reason: None,
      topic_fn: None,
      rich_resolver: None,
      columns: DerivedColumn,
    )
  ObjectType(..obj, fields: dict.insert(obj.fields, name, f))
}

/// Add a non-null ID field with auto-resolver
pub fn id_field(obj: ObjectType, name: String) -> ObjectType {
  auto_field(obj, name, NonNull(Named("ID")))
}

/// Add a nullable String field with auto-resolver
pub fn string_field(obj: ObjectType, name: String) -> ObjectType {
  auto_field(obj, name, Named("String"))
}

/// Add a non-null String field with auto-resolver
pub fn required_string_field(obj: ObjectType, name: String) -> ObjectType {
  auto_field(obj, name, NonNull(Named("String")))
}

/// Add a nullable Int field with auto-resolver
pub fn int_field(obj: ObjectType, name: String) -> ObjectType {
  auto_field(obj, name, Named("Int"))
}

/// Add a non-null Int field with auto-resolver
pub fn required_int_field(obj: ObjectType, name: String) -> ObjectType {
  auto_field(obj, name, NonNull(Named("Int")))
}

/// Add a nullable Boolean field with auto-resolver
pub fn bool_field(obj: ObjectType, name: String) -> ObjectType {
  auto_field(obj, name, Named("Boolean"))
}

/// Add a non-null Boolean field with auto-resolver
pub fn required_bool_field(obj: ObjectType, name: String) -> ObjectType {
  auto_field(obj, name, NonNull(Named("Boolean")))
}

/// Add a nullable Float field with auto-resolver
pub fn float_field(obj: ObjectType, name: String) -> ObjectType {
  auto_field(obj, name, Named("Float"))
}

/// Add a non-null Float field with auto-resolver
pub fn required_float_field(obj: ObjectType, name: String) -> ObjectType {
  auto_field(obj, name, NonNull(Named("Float")))
}

/// Add a list field with auto-resolver
pub fn list_field(
  obj: ObjectType,
  name: String,
  item_type: String,
) -> ObjectType {
  auto_field(obj, name, List(Named(item_type)))
}

/// Add a non-null list field with auto-resolver
pub fn required_list_field(
  obj: ObjectType,
  name: String,
  item_type: String,
) -> ObjectType {
  auto_field(obj, name, NonNull(List(Named(item_type))))
}

/// Add a reference field to another type with auto-resolver
pub fn ref_field(
  obj: ObjectType,
  name: String,
  type_name: String,
) -> ObjectType {
  auto_field(obj, name, Named(type_name))
}

/// Add a non-null reference field with auto-resolver
pub fn required_ref_field(
  obj: ObjectType,
  name: String,
  type_name: String,
) -> ObjectType {
  auto_field(obj, name, NonNull(Named(type_name)))
}

// ============================================================================
// Query/Mutation Field Helpers
// ============================================================================
// These helpers simplify defining query/mutation fields with custom resolvers.

/// Add a field with custom resolver and optional description
pub fn resolver_field(
  obj: ObjectType,
  name: String,
  field_type: FieldType,
  desc: String,
  resolve_fn: Resolver,
) -> ObjectType {
  let f =
    FieldDefinition(
      name: name,
      description: Some(desc),
      field_type: field_type,
      arguments: dict.new(),
      resolver: Some(resolve_fn),
      is_deprecated: False,
      deprecation_reason: None,
      topic_fn: None,
      rich_resolver: None,
      columns: DerivedColumn,
    )
  ObjectType(..obj, fields: dict.insert(obj.fields, name, f))
}

/// Add a list query field: `name: [ItemType]`
pub fn list_query(
  obj: ObjectType,
  name: String,
  item_type: String,
  desc: String,
  resolve_fn: Resolver,
) -> ObjectType {
  resolver_field(obj, name, List(Named(item_type)), desc, resolve_fn)
}

/// Add a reference query field: `name: TypeName`
pub fn ref_query(
  obj: ObjectType,
  name: String,
  type_name: String,
  desc: String,
  resolve_fn: Resolver,
) -> ObjectType {
  resolver_field(obj, name, Named(type_name), desc, resolve_fn)
}

/// Add a query field with arguments
pub fn query_with_args(
  obj: ObjectType,
  name: String,
  field_type: FieldType,
  args: List(ArgumentDefinition),
  desc: String,
  resolve_fn: Resolver,
) -> ObjectType {
  let f =
    FieldDefinition(
      name: name,
      description: Some(desc),
      field_type: field_type,
      arguments: list.fold(args, dict.new(), fn(acc, a) {
        dict.insert(acc, a.name, a)
      }),
      resolver: Some(resolve_fn),
      is_deprecated: False,
      deprecation_reason: None,
      topic_fn: None,
      rich_resolver: None,
      columns: DerivedColumn,
    )
  ObjectType(..obj, fields: dict.insert(obj.fields, name, f))
}

// Argument definition builder
pub fn arg(name: String, arg_type: FieldType) -> ArgumentDefinition {
  ArgumentDefinition(
    name: name,
    description: None,
    arg_type: arg_type,
    default_value: None,
  )
}

pub fn arg_description(
  arg: ArgumentDefinition,
  desc: String,
) -> ArgumentDefinition {
  ArgumentDefinition(..arg, description: Some(desc))
}

pub fn default_value(
  arg: ArgumentDefinition,
  value: Dynamic,
) -> ArgumentDefinition {
  ArgumentDefinition(..arg, default_value: Some(value))
}

// Field type builders
pub fn string_type() -> FieldType {
  Named("String")
}

pub fn int_type() -> FieldType {
  Named("Int")
}

pub fn float_type() -> FieldType {
  Named("Float")
}

pub fn boolean_type() -> FieldType {
  Named("Boolean")
}

pub fn id_type() -> FieldType {
  Named("ID")
}

pub fn named_type(name: String) -> FieldType {
  Named(name)
}

pub fn datetime_type() -> FieldType {
  Named("DateTime")
}

pub fn date_type() -> FieldType {
  Named("Date")
}

pub fn uuid_type() -> FieldType {
  Named("UUID")
}

pub fn email_type() -> FieldType {
  Named("Email")
}

pub fn url_type() -> FieldType {
  Named("URL")
}

pub fn json_type() -> FieldType {
  Named("JSON")
}

pub fn non_null(inner: FieldType) -> FieldType {
  NonNull(inner)
}

pub fn list_type(inner: FieldType) -> FieldType {
  List(inner)
}

// Scalar type builder
pub fn scalar(name: String) -> ScalarType {
  ScalarType(
    name: name,
    description: None,
    serialize: fn(value) { Ok(value) },
    parse_value: fn(value) { Ok(value) },
    parse_literal: fn(value) { Ok(value) },
  )
}

pub fn scalar_description(scalar: ScalarType, desc: String) -> ScalarType {
  ScalarType(..scalar, description: Some(desc))
}

pub fn serialize(
  scalar: ScalarType,
  serialize_fn: fn(Dynamic) -> Result(Dynamic, String),
) -> ScalarType {
  ScalarType(..scalar, serialize: serialize_fn)
}

pub fn parse_value(
  scalar: ScalarType,
  parse_fn: fn(Dynamic) -> Result(Dynamic, String),
) -> ScalarType {
  ScalarType(..scalar, parse_value: parse_fn)
}

pub fn parse_literal(
  scalar: ScalarType,
  parse_fn: fn(Dynamic) -> Result(Dynamic, String),
) -> ScalarType {
  ScalarType(..scalar, parse_literal: parse_fn)
}

// Built-in scalars
pub fn string_scalar() -> ScalarType {
  scalar("String")
  |> scalar_description("The String scalar type represents textual data")
}

pub fn int_scalar() -> ScalarType {
  scalar("Int")
  |> scalar_description(
    "The Int scalar type represents non-fractional signed whole numeric values",
  )
}

pub fn float_scalar() -> ScalarType {
  scalar("Float")
  |> scalar_description(
    "The Float scalar type represents signed double-precision fractional values",
  )
}

pub fn boolean_scalar() -> ScalarType {
  scalar("Boolean")
  |> scalar_description("The Boolean scalar type represents true or false")
}

pub fn id_scalar() -> ScalarType {
  scalar("ID")
  |> scalar_description("The ID scalar type represents a unique identifier")
}

// Interface type builder
pub fn interface(name: String) -> InterfaceType {
  InterfaceType(
    name: name,
    description: None,
    fields: dict.new(),
    resolve_type: None,
  )
}

pub fn interface_description(
  iface: InterfaceType,
  desc: String,
) -> InterfaceType {
  InterfaceType(..iface, description: Some(desc))
}

pub fn interface_field(
  iface: InterfaceType,
  field_def: FieldDefinition,
) -> InterfaceType {
  InterfaceType(
    ..iface,
    fields: dict.insert(iface.fields, field_def.name, field_def),
  )
}

pub fn interface_resolve_type(
  iface: InterfaceType,
  resolver: TypeResolver,
) -> InterfaceType {
  InterfaceType(..iface, resolve_type: Some(resolver))
}

// Union type builder
pub fn union(name: String) -> UnionType {
  UnionType(name: name, description: None, types: [], resolve_type: None)
}

pub fn union_description(union_type: UnionType, desc: String) -> UnionType {
  UnionType(..union_type, description: Some(desc))
}

pub fn union_member(union_type: UnionType, member: ObjectType) -> UnionType {
  UnionType(..union_type, types: [member, ..union_type.types])
}

pub fn union_resolve_type(
  union_type: UnionType,
  resolver: TypeResolver,
) -> UnionType {
  UnionType(..union_type, resolve_type: Some(resolver))
}

// ============================================================================
// Directive Builder API
// ============================================================================

/// Add a directive definition to the schema
pub fn add_directive(schema: Schema, directive: DirectiveDefinition) -> Schema {
  Schema(
    ..schema,
    directives: dict.insert(schema.directives, directive.name, directive),
  )
}

/// Create a new directive definition
pub fn directive(
  name: String,
  locations: List(DirectiveLocation),
) -> DirectiveDefinition {
  DirectiveDefinition(
    name: name,
    description: None,
    arguments: dict.new(),
    locations: locations,
    is_repeatable: False,
    handler: None,
  )
}

/// Add description to a directive
pub fn directive_description(
  dir: DirectiveDefinition,
  desc: String,
) -> DirectiveDefinition {
  DirectiveDefinition(..dir, description: Some(desc))
}

/// Add an argument to a directive
pub fn directive_argument(
  dir: DirectiveDefinition,
  arg_def: ArgumentDefinition,
) -> DirectiveDefinition {
  DirectiveDefinition(
    ..dir,
    arguments: dict.insert(dir.arguments, arg_def.name, arg_def),
  )
}

/// Make a directive repeatable
pub fn directive_repeatable(dir: DirectiveDefinition) -> DirectiveDefinition {
  DirectiveDefinition(..dir, is_repeatable: True)
}

/// Set the handler function for a directive (for field-level directives)
pub fn directive_handler(
  dir: DirectiveDefinition,
  handler: DirectiveHandler,
) -> DirectiveDefinition {
  DirectiveDefinition(..dir, handler: Some(handler))
}

// ============================================================================
// Built-in Directive Definitions
// ============================================================================

/// @skip(if: Boolean!) directive
pub fn skip_directive() -> DirectiveDefinition {
  directive("skip", [
    FieldLocation,
    FragmentSpreadLocation,
    InlineFragmentLocation,
  ])
  |> directive_description(
    "Directs the executor to skip this field or fragment when the `if` argument is true.",
  )
  |> directive_argument(
    arg("if", non_null(boolean_type()))
    |> arg_description("Skipped when true."),
  )
}

/// @include(if: Boolean!) directive
pub fn include_directive() -> DirectiveDefinition {
  directive("include", [
    FieldLocation,
    FragmentSpreadLocation,
    InlineFragmentLocation,
  ])
  |> directive_description(
    "Directs the executor to include this field or fragment only when the `if` argument is true.",
  )
  |> directive_argument(
    arg("if", non_null(boolean_type()))
    |> arg_description("Included when true."),
  )
}

/// @deprecated(reason: String) directive
pub fn deprecated_directive() -> DirectiveDefinition {
  directive("deprecated", [FieldDefinitionLocation, EnumValueLocation])
  |> directive_description(
    "Marks an element of a GraphQL schema as no longer supported.",
  )
  |> directive_argument(
    arg("reason", string_type())
    |> arg_description(
      "Explains why this element was deprecated, usually also including a suggestion for how to access supported similar data.",
    ),
  )
}

/// Get all built-in directives
pub fn builtin_directives() -> List(DirectiveDefinition) {
  [skip_directive(), include_directive(), deprecated_directive()]
}

/// Convert DirectiveLocation to string (for SDL generation)
pub fn directive_location_to_string(loc: DirectiveLocation) -> String {
  case loc {
    QueryLocation -> "QUERY"
    MutationLocation -> "MUTATION"
    SubscriptionLocation -> "SUBSCRIPTION"
    FieldLocation -> "FIELD"
    FragmentDefinitionLocation -> "FRAGMENT_DEFINITION"
    FragmentSpreadLocation -> "FRAGMENT_SPREAD"
    InlineFragmentLocation -> "INLINE_FRAGMENT"
    VariableDefinitionLocation -> "VARIABLE_DEFINITION"
    SchemaLocation -> "SCHEMA"
    ScalarLocation -> "SCALAR"
    ObjectLocation -> "OBJECT"
    FieldDefinitionLocation -> "FIELD_DEFINITION"
    ArgumentDefinitionLocation -> "ARGUMENT_DEFINITION"
    InterfaceLocation -> "INTERFACE"
    UnionLocation -> "UNION"
    EnumLocation -> "ENUM"
    EnumValueLocation -> "ENUM_VALUE"
    InputObjectLocation -> "INPUT_OBJECT"
    InputFieldDefinitionLocation -> "INPUT_FIELD_DEFINITION"
  }
}
