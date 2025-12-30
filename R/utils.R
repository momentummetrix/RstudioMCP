#' Utility Functions
#'
#' Helper functions for the RStudio MCP server.
#'
#' @name utils
NULL

#' Validate RStudio is available
#'
#' @return TRUE if available, otherwise throws error
#' @keywords internal
validate_rstudio_available <- function() {
  if (!rstudioapi::isAvailable()) {
    rlang::abort(
      message = "RStudio is not available",
      class = "rstudio_not_available"
    )
  }
  return(invisible(TRUE))
}

#' Validate file path for security
#'
#' Checks that a path doesn't contain directory traversal attempts
#' and is within allowed directories.
#'
#' @param path Path to validate
#' @param base_dir Optional base directory to restrict access to
#'
#' @return Normalized path if valid, otherwise throws error
#' @keywords internal
validate_path <- function(path, base_dir = NULL) {
  if (is.null(path) || path == "") {
    rlang::abort("Path cannot be empty")
  }

  # Normalize the path
  normalized <- fs::path_norm(path)

  # Check for directory traversal attempts
 if (grepl("\\.\\.", path)) {
    # Allow .. but verify the resolved path is safe
    if (!is.null(base_dir)) {
      abs_path <- fs::path_abs(path)
      abs_base <- fs::path_abs(base_dir)
      if (!fs::path_has_parent(abs_path, abs_base)) {
        rlang::abort(
          message = "Path escapes allowed directory",
          class = "path_escape"
        )
      }
    }
  }

  return(normalized)
}

#' Safe JSON encoding
#'
#' @param x Object to encode
#' @param ... Additional arguments to jsonlite::toJSON
#'
#' @return JSON string
#' @keywords internal
safe_json <- function(x, ...) {
  tryCatch(
    jsonlite::toJSON(x, auto_unbox = TRUE, ...),
    error = function(e) {
      jsonlite::toJSON(list(error = "Failed to serialize response"), auto_unbox = TRUE)
    }
  )
}

#' Create MCP error response
#'
#' @param code Error code
#' @param message Error message
#' @param data Optional additional data
#'
#' @return List formatted as MCP error
#' @keywords internal
mcp_error <- function(code, message, data = NULL) {
  error <- list(
    code = code,
    message = message
  )

  if (!is.null(data)) {
    error$data <- data
  }

  return(list(error = error))
}

#' Create MCP success response
#'
#' @param content Response content (will be wrapped in text content block)
#'
#' @return List formatted as MCP tool result
#' @keywords internal
mcp_success <- function(content) {
  text <- if (is.character(content)) {
    content
  } else {
    jsonlite::toJSON(content, auto_unbox = TRUE, pretty = TRUE)
  }

  return(list(
    content = list(
      list(
        type = "text",
        text = text
      )
    )
  ))
}

#' Log with context
#'
#' @param level Log level
#' @param message Message template
#' @param ... Additional arguments for glue
#'
#' @keywords internal
log_with_context <- function(level = "INFO", message, ...) {
  formatted <- glue::glue(message, ..., .envir = parent.frame())

  switch(level,
    "DEBUG" = logger::log_debug(formatted),
    "INFO" = logger::log_info(formatted),
    "WARN" = logger::log_warn(formatted),
    "ERROR" = logger::log_error(formatted),
    logger::log_info(formatted)
  )
}
