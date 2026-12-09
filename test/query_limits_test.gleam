import gleam/dict
import gleam/int
import gleam/list
import gleam/option
import gleam/string
import gleeunit/should
import mochi/batch
import mochi/executor
import mochi/parser
import mochi/schema
import mochi/security
import mochi/types

// A self-referencing type, so queries can nest and fragments can cycle.
fn node_schema() -> schema.Schema {
  let node =
    schema.object("Node")
    |> schema.field(
      schema.field_def("v", schema.string_type())
      |> schema.resolver(fn(_) { Ok(types.to_dynamic("x")) }),
    )
    |> schema.field(
      schema.field_def("child", schema.named_type("Node"))
      |> schema.resolver(fn(_) { Ok(types.to_dynamic(dict.new())) }),
    )
  let query =
    schema.object("Query")
    |> schema.field(
      schema.field_def("node", schema.named_type("Node"))
      |> schema.resolver(fn(_) { Ok(types.to_dynamic(dict.new())) }),
    )
  schema.schema()
  |> schema.query(query)
  |> schema.add_type(schema.ObjectTypeDef(node))
}

fn rejected(result: executor.ExecutionResult) -> Nil {
  should.be_true(option.is_none(result.data))
  should.be_false(list.is_empty(result.errors))
}

const cycle = "{ node { ...A } } fragment A on Node { v ...A }"

pub fn fragment_cycle_is_rejected_test() {
  executor.execute_query(node_schema(), cycle) |> rejected
}

pub fn fragment_cycle_is_rejected_without_limits_test() {
  node_schema()
  |> schema.with_security(security.no_limits())
  |> executor.execute_query(cycle)
  |> rejected
}

pub fn fragment_cycle_is_rejected_in_batch_test() {
  let ctx = schema.execution_context(types.to_dynamic(dict.new()))
  let result =
    batch.execute_batch(
      node_schema(),
      [batch.request(cycle)],
      batch.default_config(),
      ctx,
    )
  let assert [only] = result.results
  rejected(only)
}

pub fn deep_query_is_rejected_by_default_test() {
  let query =
    "{ node { "
    <> string.repeat("child { ", 2000)
    <> "v"
    <> string.repeat(" }", 2000)
    <> " } }"
  executor.execute_query(node_schema(), query) |> rejected
}

// Each fragment spreads the next one twice: 2^22 fields once expanded.
pub fn fragment_fan_out_is_rejected_test() {
  let n = 22
  let fragments = fan_out_fragments(0, n, [])
  let query =
    "{ node { ...F0 } } "
    <> fragments
    <> " fragment F"
    <> int.to_string(n)
    <> " on Node { v }"
  executor.execute_query(node_schema(), query) |> rejected
}

fn fan_out_fragments(i: Int, n: Int, acc: List(String)) -> String {
  case i >= n {
    True -> string.join(list.reverse(acc), " ")
    False -> {
      let next = "F" <> int.to_string(i + 1)
      let fragment =
        "fragment F"
        <> int.to_string(i)
        <> " on Node { ..."
        <> next
        <> " ..."
        <> next
        <> " }"
      fan_out_fragments(i + 1, n, [fragment, ..acc])
    }
  }
}

// A document that failed checks must not be cached, or the context entry
// point would treat it as already validated on a cache hit.
pub fn rejected_query_is_not_cached_test() {
  let s = node_schema()
  executor.execute_query(s, cycle) |> rejected
  let ctx = schema.execution_context(types.to_dynamic(dict.new()))
  executor.execute_query_with_context(s, cycle, dict.new(), ctx) |> rejected
}

pub fn standard_introspection_query_passes_default_limits_test() {
  let query =
    "
    query IntrospectionQuery {
      __schema {
        queryType { name } mutationType { name } subscriptionType { name }
        types { ...FullType }
        directives { name description locations args { ...InputValue } }
      }
    }
    fragment FullType on __Type {
      kind name description
      fields(includeDeprecated: true) {
        name description args { ...InputValue } type { ...TypeRef }
        isDeprecated deprecationReason
      }
      inputFields { ...InputValue }
      interfaces { ...TypeRef }
      enumValues(includeDeprecated: true) {
        name description isDeprecated deprecationReason
      }
      possibleTypes { ...TypeRef }
    }
    fragment InputValue on __InputValue {
      name description type { ...TypeRef } defaultValue
    }
    fragment TypeRef on __Type {
      kind name
      ofType { kind name ofType { kind name ofType { kind name ofType {
        kind name ofType { kind name ofType { kind name ofType {
          kind name
        } } } } } } }
    }
    "
  let assert Ok(doc) = parser.parse(query)
  security.validate(doc, security.default_config()) |> should.be_ok
}

pub fn expanded_field_count_is_linear_test() {
  let assert Ok(doc) =
    parser.parse(
      "{ node { ...A ...A } } fragment A on Node { ...B ...B } fragment B on Node { v }",
    )
  security.expanded_field_count(doc) |> should.equal(Ok(5))
}

pub fn introspection_can_be_disabled_test() {
  let locked =
    node_schema()
    |> schema.with_security(
      security.SecurityConfig(
        ..security.default_config(),
        allow_introspection: False,
      ),
    )
  executor.execute_query(locked, "{ __schema { types { name } } }") |> rejected
  executor.execute_query(
    locked,
    "{ node { ...T } } fragment T on Node { __type(name: \"Node\") { name } }",
  )
  |> rejected
  let result = executor.execute_query(locked, "{ node { __typename } }")
  list.is_empty(result.errors) |> should.be_true
}

pub fn introspection_is_allowed_by_default_test() {
  let result =
    executor.execute_query(node_schema(), "{ __schema { types { name } } }")
  list.is_empty(result.errors) |> should.be_true
}
