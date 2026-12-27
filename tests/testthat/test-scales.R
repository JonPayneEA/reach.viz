
# QC scales
test_that("scale_colour_qc() returns a Scale object", {
  s <- scale_colour_qc()
  expect_s3_class(s, "Scale")
})

test_that("scale_fill_qc() returns a Scale object", {
  expect_s3_class(scale_fill_qc(), "Scale")
})

test_that("scale_colour_qc() has all 6 flag values", {
  s      <- scale_colour_qc()
  s$train(as.character(1:6))
  mapped <- s$map(as.character(1:6))
  expect_length(mapped, 6L)
  expect_false(any(is.na(mapped)))
})

# Condition scales
test_that("scale_colour_condition() returns a Scale object", {
  expect_s3_class(scale_colour_condition(), "Scale")
})

test_that("scale_fill_condition() covers all five rating levels", {
  s <- scale_fill_condition()
  ratings <- c("Good", "Satisfactory", "Requires Attention", "Poor", "Critical")
  s$train(ratings)
  mapped <- s$map(ratings)
  expect_length(mapped, 5L)
  expect_false(any(is.na(mapped)))
})

# Tier scales
test_that("scale_colour_tier() covers Tier 3, Tier 2, Tier 1", {
  s <- scale_colour_tier()
  s$train(c("Tier 3", "Tier 2", "Tier 1"))
  mapped <- s$map(c("Tier 3", "Tier 2", "Tier 1"))
  expect_length(mapped, 3L)
})

# General flood palette
test_that("scale_colour_flood() returns a Scale object", {
  expect_s3_class(scale_colour_flood(), "Scale")
})

test_that("QC scales take codes, labels or both, and label them alike", {
  labels <- c("Good", "Estimated", "Suspect", "Rejected", "No data", "Below detection")
  forms  <- list(as.character(1:6), labels, paste(1:6, labels))
  for (make in list(scale_colour_qc, scale_fill_qc, scale_shape_qc)) {
    mapped <- lapply(forms, function(form) {
      s <- make()
      s$train(form)
      expect_equal(unname(s$get_labels(form)), labels)
      unname(s$map(form))
    })
    expect_false(anyNA(mapped[[1L]]))
    expect_identical(mapped[[2L]], mapped[[1L]])
    expect_identical(mapped[[3L]], mapped[[1L]])
  }
})

test_that("every flag, rating, tier and group has a colour of its own", {
  for (set in list(.QC_COLOURS, .QC_FILLS, .CONDITION_COLOURS, .TIER_COLOURS, .FLOOD_DISCRETE)) {
    expect_false(anyDuplicated(set) > 0)
  }
})

test_that("the condition legend holds only the ratings present, best first", {
  s <- scale_colour_condition()
  s$train(c("Critical", "Good"))
  expect_equal(s$get_limits(), c("Good", "Critical"))
})
