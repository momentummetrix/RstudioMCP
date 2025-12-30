#' RStudio MCP Server - Plumber API
#'
#' HTTP endpoints implementing the Model Context Protocol.

library(plumber)

#* @apiTitle RStudio MCP Server
#* @apiDescription Model Context Protocol server for RStudio IDE control
#* @apiVersion 0.1.0

# Enable CORS for local development
#* @filter cors
function(req, res) {
  res$setHeader("Access-Control-Allow-Origin", "*")
  res$setHeader("Access-Control-Allow-Methods", "GET, POST, OPTIONS")
  res$setHeader("Access-Control-Allow-Headers", "Content-Type")

  if (req$REQUEST_METHOD == "OPTIONS") {
    res$status <- 200
    return(list())
  }

  plumber::forward()
}

# -----------------------------------------------------------------------------
# MCP Protocol Endpoints
# -----------------------------------------------------------------------------

#* Health check endpoint
#* @get /health
function() {
  list(
    status = "ok",
    server = "rstudio-mcp",
    rstudio_available = rstudioapi::isAvailable()
  )
}

#* MCP initialize
#* @post /mcp/initialize
#* @param req The request object
function(req) {
  body <- req$body

  params <- body$params %||% list()

  result <- RstudioMCP::mcp_initialize(params)

  list(
    jsonrpc = "2.0",
    id = body$id,
    result = result
  )
}

#* List available tools
#* @post /mcp/tools/list
#* @param req The request object
function(req) {
  body <- req$body

  params <- body$params %||% list()

  result <- RstudioMCP::mcp_list_tools(params)

  list(
    jsonrpc = "2.0",
    id = body$id,
    result = result
  )
}

#* Call a tool
#* @post /mcp/tools/call
#* @param req The request object
function(req) {
  body <- req$body

  params <- body$params %||% list()

  result <- RstudioMCP::mcp_call_tool(params)

  list(
    jsonrpc = "2.0",
    id = body$id,
    result = result
  )
}

# -----------------------------------------------------------------------------
# Convenience Endpoints (non-MCP, for direct HTTP access)
# -----------------------------------------------------------------------------

#* Execute R code
#* @post /api/execute
#* @param code:str R code to execute
#* @param echo:bool Whether to echo code (default TRUE)
function(code, echo = TRUE) {
  tryCatch(
    {
      RstudioMCP:::tool_execute_code(code = code, echo = echo)
    },
    error = function(e) {
      list(success = FALSE, error = e$message)
    }
  )
}

#* Get active document
#* @get /api/document
function() {
  tryCatch(
    {
      RstudioMCP:::tool_get_active_document()
    },
    error = function(e) {
      list(success = FALSE, error = e$message)
    }
  )
}

#* Open a file
#* @post /api/open
#* @param path:str File path to open
#* @param line:int Line number (optional)
#* @param column:int Column number (optional)
function(path, line = NULL, column = NULL) {
  tryCatch(
    {
      RstudioMCP:::tool_open_file(path = path, line = line, column = column)
    },
    error = function(e) {
      list(success = FALSE, error = e$message)
    }
  )
}

#* Get session info
#* @get /api/session
function() {
  tryCatch(
    {
      RstudioMCP:::tool_get_session_info()
    },
    error = function(e) {
      list(success = FALSE, error = e$message)
    }
  )
}

#* Get project info
#* @get /api/project
function() {
  tryCatch(
    {
      RstudioMCP:::tool_get_project_path()
    },
    error = function(e) {
      list(success = FALSE, error = e$message)
    }
  )
}

#* Shutdown server (for background jobs)
#* @get /shutdown
#* @post /shutdown
function(res) {
  res$status <- 200
  # Schedule quit after response is sent
  later::later(function() {
    quit(save = "no", status = 0)
  }, delay = 0.5)
  list(status = "shutting_down", message = "Server will stop in 0.5 seconds")
}

# -----------------------------------------------------------------------------
# Error Handler
# -----------------------------------------------------------------------------

#* @plumber
function(pr) {
  pr |>
    pr_set_serializer(serializer_unboxed_json()) |>
    pr_set_error(function(req, res, err) {
      res$status <- 500
      list(
        jsonrpc = "2.0",
        error = list(
          code = -32603,
          message = conditionMessage(err)
        )
      )
    })
}

#' Custom JSON serializer that unboxes single values
serializer_unboxed_json <- function() {
  plumber::serializer_json(auto_unbox = TRUE)
}

# Null coalescing (in case not loaded from package)
`%||%` <- function(x, y) if (is.null(x)) y else x
