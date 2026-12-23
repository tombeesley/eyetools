test_that(
  "conditional transform expects necessary columns", {
  expect_error(
    conditional_transform(data.frame(time = NA, x = NA, y = NA), cond_column = "cue_order", cond_values = 2),
    "missing column names"
  )}
)

temp <- data.frame(time = c(0,0), x = c(10,10), y = c(10,10), cue_order = c(1,2), trial = c(1,2))

test_that(
  "conditional transform returns an equal dataframe", {
  expect_equal(
    dim(conditional_transform(temp, flip = "x", cond_column = "cue_order", cond_values = 2)),
    dim(temp)
      )}
)

test_that("conditional transform reports correct dimension when coordinates exceed screen resolution", {
  df_x <- data.frame(time = c(0, 0), x = c(10, 2000), y = c(10, 10), cue_order = c(1, 2), trial = c(1, 2))
  expect_error(
    conditional_transform(df_x, flip = "x", cond_column = "cue_order", cond_values = 2),
    "greatest value of x"
  )

  df_y <- data.frame(time = c(0, 0), x = c(10, 10), y = c(10, 2000), cue_order = c(1, 2), trial = c(1, 2))
  expect_error(
    conditional_transform(df_y, flip = "y", cond_column = "cue_order", cond_values = 2),
    "greatest value of y"
  )
})

test_that("conditional transform works with fixation data", {
  fix_df <- data.frame(
    pID = c(1, 1),
    trial = c(1, 2),
    fix_n = c(1, 1),
    start = c(0, 0),
    end = c(200, 200),
    duration = c(200, 200),
    x = c(100, 200),
    y = c(150, 300),
    cue_order = c(1, 2)
  )

  res_x <- conditional_transform(fix_df, flip = "x", cond_column = "cue_order", cond_values = 2, message = FALSE)
  expect_equal(res_x$x, c(100, 1920 - 200))
  expect_equal(res_x$y, c(150, 300))

  res_y <- conditional_transform(fix_df, flip = "y", cond_column = "cue_order", cond_values = 2, message = FALSE)
  expect_equal(res_y$x, c(100, 200))
  expect_equal(res_y$y, c(150, 1080 - 300))
})

# test_that(
#   "conditional transform returns an equal dataframe", {
#     expect_error(
#       conditional_transform(temp, flip = "x", cond_column = "cue_order", cond_values = 2, resolution_x = 5),
#       "screen resolution is smaller"
#     )}
# )

