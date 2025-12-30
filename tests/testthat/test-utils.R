# Test Utility Functions

test_that("validate_path rejects empty paths", {
  expect_error(validate_path(""), "Path cannot be empty")
  expect_error(validate_path(NULL), "Path cannot be empty")
})

test_that("validate_path normalizes paths", {
  result <- validate_path("/tmp/test.R")
  # Compare as character to handle fs_path class

  expect_equal(as.character(result), "/tmp/test.R")
})

test_that("validate_path handles directory traversal with base_dir", {
  expect_error(
    validate_path("../../../etc/passwd", base_dir = "/home/user"),
    "Path escapes allowed directory"
  )
})

test_that("validate_path allows valid relative paths with base_dir", {
  # Create a temp directory for testing
  temp_dir <- tempdir()
  subdir <- file.path(temp_dir, "subdir")
  dir.create(subdir, showWarnings = FALSE)

  # This should work - path within base_dir
  result <- validate_path(file.path(subdir, "test.R"), base_dir = temp_dir)
  expect_type(result, "character")
})

test_that("mcp_error creates proper error structure", {
  result <- mcp_error(code = -32600, message = "Invalid Request")

  expect_type(result, "list")
  expect_true("error" %in% names(result))
  expect_equal(result$error$code, -32600)
  expect_equal(result$error$message, "Invalid Request")
})

test_that("mcp_error includes optional data", {
  result <- mcp_error(
    code = -32602,
    message = "Invalid params",
    data = list(param = "code", reason = "missing")
  )

  expect_true("data" %in% names(result$error))
  expect_equal(result$error$data$param, "code")
})

test_that("mcp_success wraps content correctly", {
  result <- mcp_success("Test message")

  expect_type(result, "list")
  expect_true("content" %in% names(result))
  expect_equal(length(result$content), 1)
  expect_equal(result$content[[1]]$type, "text")
  expect_equal(result$content[[1]]$text, "Test message")
})

test_that("mcp_success handles list content", {
  content <- list(success = TRUE, value = 42)
  result <- mcp_success(content)

  expect_type(result, "list")
  expect_true("content" %in% names(result))
  # Should be JSON encoded
  expect_true(grepl("success", result$content[[1]]$text))
  expect_true(grepl("42", result$content[[1]]$text))
})

test_that("safe_json handles normal objects", {
  obj <- list(a = 1, b = "test")
  result <- safe_json(obj)

  expect_type(result, "character")
  parsed <- jsonlite::fromJSON(result)
  expect_equal(parsed$a, 1)
  expect_equal(parsed$b, "test")
})
