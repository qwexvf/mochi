import gleam/dict
import gleam/dynamic/decode
import gleam/list
import gleam/option.{Some}
import gleam/string
import gleeunit/should
import mochi/executor
import mochi/schema
import mochi/types

// Inner and Outer have no resolvers, so their fields are read from the
// parent value. Only the selected keys may reach the response.
fn test_schema() -> schema.Schema {
  let inner =
    schema.object("Inner")
    |> schema.field(schema.field_def("a", schema.string_type()))
    |> schema.field(schema.field_def("secret", schema.string_type()))
  let outer =
    schema.object("Outer")
    |> schema.field(schema.field_def("inner", schema.named_type("Inner")))
    |> schema.field(schema.field_def(
      "items",
      schema.list_type(schema.named_type("Inner")),
    ))
  let value =
    types.to_dynamic(
      dict.from_list([
        #(
          "inner",
          types.to_dynamic(dict.from_list([#("a", "1"), #("secret", "s")])),
        ),
        #(
          "items",
          types.to_dynamic([
            types.to_dynamic(dict.from_list([#("a", "2"), #("secret", "s")])),
          ]),
        ),
      ]),
    )
  let query =
    schema.object("Query")
    |> schema.field(
      schema.field_def("outer", schema.named_type("Outer"))
      |> schema.resolver(fn(_) { Ok(value) }),
    )
  schema.schema()
  |> schema.query(query)
  |> schema.add_type(schema.ObjectTypeDef(inner))
  |> schema.add_type(schema.ObjectTypeDef(outer))
}

pub fn unselected_fields_of_resolverless_objects_are_not_returned_test() {
  let result =
    executor.execute_query(
      test_schema(),
      "{ outer { inner { a } items { a } } }",
    )
  result.errors |> should.equal([])
  let assert Some(data) = result.data
  let assert Ok(inner) =
    decode.run(
      data,
      decode.at(["outer", "inner"], decode.dict(decode.string, decode.dynamic)),
    )
  dict.keys(inner) |> should.equal(["a"])
  let assert Ok([item]) =
    decode.run(
      data,
      decode.at(
        ["outer", "items"],
        decode.list(decode.dict(decode.string, decode.dynamic)),
      ),
    )
  dict.keys(item) |> should.equal(["a"])
  list.is_empty(result.errors) |> should.be_true
  string.inspect(data) |> string.contains("secret") |> should.be_false
}
