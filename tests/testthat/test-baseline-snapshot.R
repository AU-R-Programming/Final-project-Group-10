
# The snapshot in _snaps/baseline-snapshot.md was recorded from the
# baseline engine before the rank-weighted variant was added. Any
# change to the baseline search results makes this test fail.
# baseline_snapshot_search() and search_results() are defined in
# helper-search.R.

test_that("baseline search results match the saved snapshot", {

  expect_snapshot_value(
    search_results(baseline_snapshot_search()),
    style = "deparse"
  )
})
