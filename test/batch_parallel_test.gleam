import gleam/dict
import gleam/list
import gleam/option
import gleeunit/should
import mochi/batch
import mochi/schema
import mochi/types

fn crash_schema() -> schema.Schema {
  let query =
    schema.object("Query")
    |> schema.field(
      schema.field_def("ok", schema.string_type())
      |> schema.resolver(fn(_) { Ok(types.to_dynamic("fine")) }),
    )
    |> schema.field(
      schema.field_def("boom", schema.string_type())
      |> schema.resolver(fn(_) { panic as "resolver crashed" }),
    )
  schema.schema() |> schema.query(query)
}

// A crashing request used to leave a raw Erlang tuple where an
// ExecutionResult was expected.
pub fn parallel_batch_reports_a_crashed_request_test() {
  let config = batch.default_config() |> batch.with_parallel_execution(True)
  let ctx = schema.execution_context(types.to_dynamic(dict.new()))
  let result =
    batch.execute_batch(
      crash_schema(),
      [batch.request("{ ok }"), batch.request("{ boom }")],
      config,
      ctx,
    )
  let assert [first, second] = result.results
  option.is_some(first.data) |> should.be_true
  list.is_empty(first.errors) |> should.be_true
  list.is_empty(second.errors) |> should.be_false
}
