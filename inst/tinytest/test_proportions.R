data = data.frame(id = rep(1:10, times = 2L), count = rep(1:5, times = 4L))

# test that things error correctly
expect_error(return_proportions(data, NULL), class = "invalid_index_error")
expect_error(return_proportions(data, NA), class = "invalid_index_error")
expect_error(return_proportions(data, "no_in"), class = "invalid_index_error")
expect_error(return_proportions(data, 3L), class = "invalid_index_error")
expect_error(return_proportions(data, 3), class = "invalid_index_error")
expect_error(return_proportions(data, 1.5), class = "invalid_index_error")
expect_error(return_proportions(data, c("id", "count")), class = "invalid_index_error")
expect_error(return_proportions(data, TRUE), class = "invalid_type_error")

# returns correct result
expect_equal(nrow(return_proportions(data, "count")), 6L)
expect_equal(return_proportions(data, 2), return_proportions(data, "count"))
expect_equal(return_proportions(data.frame(v = character(0)), "v")$prop, NA_real_)

props = return_proportions(data.frame(v = c("b", "a", "b", NA)), "v")
expect_equal(props$values, c("a", "b", "NA"))
expect_equal(props$count, c(1, 2, 1))
expect_equal(props$prop, c(0.25, 0.5, 0.25))
