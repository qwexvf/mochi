import gleam/dict
import gleam/dynamic/decode
import gleam/list
import gleam/option.{None}
import gleam/string
import gleeunit/should
import mochi/executor
import mochi/schema
import mochi/types

fn email_scalar() -> schema.ScalarType {
  schema.scalar("Email")
  |> schema.parse_value(fn(value) {
    case decode.run(value, decode.string) {
      Ok(s) ->
        case string.contains(s, "@") {
          True -> Ok(value)
          False -> Error("Invalid email")
        }
      Error(_) -> Error("Email must be a string")
    }
  })
}

fn user_input() -> schema.InputObjectType {
  schema.InputObjectType(
    name: "UserInput",
    description: None,
    fields: dict.from_list([
      #(
        "name",
        schema.InputFieldDefinition(
          name: "name",
          description: None,
          field_type: schema.NonNull(schema.Named("String")),
          default_value: None,
        ),
      ),
      #(
        "age",
        schema.InputFieldDefinition(
          name: "age",
          description: None,
          field_type: schema.Named("Int"),
          default_value: None,
        ),
      ),
    ]),
  )
}

fn ok_field(name: String, arg: String, arg_type: schema.FieldType) {
  schema.field_def(name, schema.string_type())
  |> schema.argument(schema.arg(arg, arg_type))
  |> schema.resolver(fn(_) { Ok(types.to_dynamic("ok")) })
}

fn test_schema() -> schema.Schema {
  let query =
    schema.object("Query")
    |> schema.field(ok_field("echo", "e", schema.Named("Email")))
    |> schema.field(ok_field("make", "u", schema.Named("UserInput")))
    |> schema.field(ok_field("tags", "t", schema.List(schema.Named("Int"))))
  schema.schema()
  |> schema.query(query)
  |> schema.add_type(schema.ScalarTypeDef(email_scalar()))
  |> schema.add_type(schema.InputObjectTypeDef(user_input()))
}

fn run(query: String, name: String, value: a) -> executor.ExecutionResult {
  executor.execute_query_with_variables(
    test_schema(),
    query,
    dict.from_list([#(name, types.to_dynamic(value))]),
  )
}

fn has_errors(result: executor.ExecutionResult) -> Bool {
  !list.is_empty(result.errors)
}

const echo_query = "query($e: Email) { echo(e: $e) }"

const make_query = "query($u: UserInput) { make(u: $u) }"

pub fn custom_scalar_variable_is_checked_test() {
  run(echo_query, "e", "notanemail") |> has_errors |> should.be_true
  run(echo_query, "e", "a@b.c") |> has_errors |> should.be_false
}

pub fn input_object_missing_required_field_is_rejected_test() {
  run(make_query, "u", dict.from_list([#("age", 3)]))
  |> has_errors
  |> should.be_true
}

pub fn input_object_unknown_field_is_rejected_test() {
  run(
    make_query,
    "u",
    dict.from_list([
      #("name", types.to_dynamic("a")),
      #("admin", types.to_dynamic(True)),
    ]),
  )
  |> has_errors
  |> should.be_true
}

pub fn input_object_wrong_field_type_is_rejected_test() {
  run(
    make_query,
    "u",
    dict.from_list([
      #("name", types.to_dynamic("a")),
      #("age", types.to_dynamic("old")),
    ]),
  )
  |> has_errors
  |> should.be_true
}

pub fn input_object_valid_value_passes_test() {
  run(
    make_query,
    "u",
    dict.from_list([
      #("name", types.to_dynamic("a")),
      #("age", types.to_dynamic(Nil)),
    ]),
  )
  |> has_errors
  |> should.be_false
}

pub fn list_variable_accepts_null_items_and_single_values_test() {
  let query = "query($t: [Int]) { tags(t: $t) }"
  run(query, "t", [types.to_dynamic(1), types.to_dynamic(Nil)])
  |> has_errors
  |> should.be_false
  run(query, "t", 5) |> has_errors |> should.be_false
  run(query, "t", ["x"]) |> has_errors |> should.be_true
}
