import gleam/int
import gleam/string
import gleeunit/should
import mochi/document_cache
import mochi/parser

fn doc() {
  let assert Ok(d) = parser.parse("{ a }")
  d
}

pub fn full_cache_keeps_accepting_new_queries_test() {
  let cache = document_cache.new_with_min_size(2, 0)
  document_cache.put(cache, "q1", doc())
  document_cache.put(cache, "q2", doc())
  document_cache.put(cache, "q3", doc())
  document_cache.get(cache, "q3") |> should.be_ok
  { document_cache.size(cache) <= 2 } |> should.be_true
}

pub fn huge_query_is_not_cached_test() {
  let cache = document_cache.new_with_min_size(10, 0)
  let huge = string.repeat("x", 70_000) <> int.to_string(1)
  document_cache.put(cache, huge, doc())
  document_cache.size(cache) |> should.equal(0)
}
