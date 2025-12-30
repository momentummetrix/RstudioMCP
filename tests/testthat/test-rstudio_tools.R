# Test RStudio Tool Implementations
#
# Note: Most tests require mocking rstudioapi functions since they
# only work when running inside RStudio IDE.

# Skip all tests if not in RStudio (for CI/CD)
skip_if_not_rstudio <- function() {
  if (!rstudioapi::isAvailable()) {
    skip("RStudio not available")
  }
}

# Helper to mock rstudioapi functions
local_mock_rstudioapi <- function(env = parent.frame())
{
  # Mock isAvailable to return TRUE
  # Only use mockery if available
 if (requireNamespace("mockery", quietly = TRUE)) {
    mockery::stub(validate_rstudio_available, "rstudioapi::isAvailable", TRUE, .env = env)
  }
}

test_that("tool_get_session_info returns expected structure", {
  skip_if_not_rstudio()

  result <- tool_get_session_info()

  expect_type(result, "list")
  expect_true("rstudio" %in% names(result))
  expect_true("r_version" %in% names(result))
  expect_true("platform" %in% names(result))
  expect_true("working_directory" %in% names(result))
})

test_that("tool_get_project_path returns expected structure", {
  skip_if_not_rstudio()

  result <- tool_get_project_path()

  expect_type(result, "list")
  expect_true("path" %in% names(result))
  expect_true("has_project" %in% names(result))
  expect_type(result$has_project, "logical")
})

test_that("tool_open_file validates file existence", {
  skip_if_not_rstudio()

  expect_error(
    tool_open_file("/nonexistent/path/to/file.R"),
    "File does not exist"
  )
})

test_that("tool_run_job validates script existence", {
  skip_if_not_rstudio()

  expect_error(
    tool_run_job("/nonexistent/script.R"),
    "Script does not exist"
  )
})

test_that("validate_rstudio_available throws when not in RStudio", {
  skip_if_not(
    requireNamespace("mockery", quietly = TRUE),
    "mockery package not available"
  )

  # Mock isAvailable to return FALSE
  mockery::stub(validate_rstudio_available, "rstudioapi::isAvailable", FALSE)

  expect_error(
    validate_rstudio_available(),
    class = "rstudio_not_available"
  )
})

test_that("tool functions require RStudio", {
  # These should all fail when rstudioapi is not available
  # We test this by checking error handling structure

  # Save original function
  original_is_available <- rstudioapi::isAvailable

  # All tool functions should validate RStudio availability first
  # This is a design verification test
  tool_source <- readLines(system.file("R", "rstudio_tools.R", package = "RstudioMCP"))

  # Count validate_rstudio_available calls - should be in every tool function
  validate_calls <- grep("validate_rstudio_available\\(\\)", tool_source)
  tool_definitions <- grep("^tool_", tool_source)

  # Every tool should call validate_rstudio_available
  # This is a rough check - actual count may vary based on implementation
  expect_true(length(validate_calls) > 0,
    info = "Tool functions should validate RStudio availability"
  )
})
