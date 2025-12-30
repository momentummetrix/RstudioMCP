#' Start the RStudio MCP Server
#'
#' Launches the MCP server that exposes RStudio functionality to AI assistants.
#'
#' @param port Integer. Port number for HTTP transport (default: 8787)
#' @param transport Character. Either "http" or "stdio" (default: "http")
#' @param host Character. Host address to bind to (default: "127.0.0.1")
#' @param log_level Character. Logging level: "DEBUG", "INFO", "WARN", "ERROR"
#' @param background Logical. If TRUE, run server as background job (default: FALSE)
#'
#' @return Invisibly returns the server object (or job ID if background = TRUE)
#' @export
#'
#' @examples
#' \dontrun{
#' # Start HTTP server (blocks console)
#' start_server(port = 8787)
#'
#' # Start as background job (console stays free)
#' start_server(port = 8787, background = TRUE)
#'
#' # Start stdio server for Claude Desktop
#' start_server(transport = "stdio")
#' }
start_server <- function(port = 8787,
                         transport = c("http", "stdio"),
                         host = "127.0.0.1",
                         log_level = "INFO",
                         background = FALSE) {
  transport <- match.arg(transport)

  # Check if running inside RStudio
  if (!rstudioapi::isAvailable()) {
    cli::cli_abort(c(
      "RStudio is not available",
      "i" = "This server must be run from within RStudio IDE",
      "i" = "Start RStudio and run this function from the console"
    ))
  }

  # Background mode - run as RStudio job

  if (background && transport == "http") {
    return(start_server_background(port = port, host = host, log_level = log_level))
  }

  # Set up logging
  logger::log_threshold(log_level)
  logger::log_info("Starting RStudio MCP Server")

  rstudio_version <- rstudioapi::versionInfo()
  logger::log_info("RStudio version: {rstudio_version$version}")

  if (transport == "stdio") {
    return(run_stdio_server())
  }

  return(run_http_server(host = host, port = port))
}

#' Start MCP Server as Background Job
#'
#' Runs the MCP server in a background job, keeping the R console free.
#' The server runs in the same R session context, so it has access to
#' rstudioapi functions.
#'
#' @param port Integer. Port number (default: 8787)
#' @param host Character. Host address (default: "127.0.0.1")
#' @param log_level Character. Logging level
#'
#' @return Job ID string
#' @export
#'
#' @examples
#' \dontrun{
#' # Start server in background
#' job_id <- start_server(background = TRUE)
#'
#' # Check server status
#' server_status()
#'
#' # Stop the server
#' stop_server()
#' }
start_server_background <- function(port = 8787,
                                    host = "127.0.0.1",
                                    log_level = "INFO") {

  # Create a temporary script to run the server
  script_content <- sprintf('
# MCP Server Background Job
library(RstudioMCP)

# Configure logging
logger::log_threshold("%s")
logger::log_info("Starting MCP Server in background on %s:%d")

# Store server info in global option for status checks
options(rstudio_mcp_server = list(
  host = "%s",
  port = %d,

  started = Sys.time(),
  pid = Sys.getpid()
))

# Run the HTTP server (this blocks the job, not the console)
api_path <- system.file("plumber", "api.R", package = "RstudioMCP")
if (api_path == "") {
  api_path <- fs::path_package("RstudioMCP", "inst", "plumber", "api.R")
}

pr <- plumber::plumb(api_path)
pr$run(host = "%s", port = %d)
', log_level, host, port, host, port, host, port)

  # Write to temp file
  script_path <- tempfile(pattern = "mcp_server_", fileext = ".R")
  writeLines(script_content, script_path)

  # Start as RStudio job
  job_id <- rstudioapi::jobRunScript(
    path = script_path,
    name = sprintf("MCP Server (:%d)", port),
    workingDir = getwd(),
    importEnv = FALSE,
    exportEnv = ""
  )

  # Store job info for later reference
  .mcp_env$server_job_id <- job_id
  .mcp_env$server_port <- port
  .mcp_env$server_host <- host
  .mcp_env$server_script <- script_path

  cli::cli_alert_success("MCP Server starting in background on {host}:{port}")
  cli::cli_alert_info("Job ID: {job_id}")
  cli::cli_alert_info("Use {.code server_status()} to check status")
  cli::cli_alert_info("Use {.code stop_server()} to stop")

  # Wait briefly and check if server started
  Sys.sleep(2)

  # Try to connect
  tryCatch({
    con <- url(sprintf("http://%s:%d/health", host, port))
    result <- readLines(con, warn = FALSE)
    close(con)
    cli::cli_alert_success("Server is running and responding")
  }, error = function(e) {
    cli::cli_alert_warning("Server may still be starting, check {.code server_status()}")
  })

  return(invisible(job_id))
}

# Package environment for storing server state
.mcp_env <- new.env(parent = emptyenv())

#' Stop the MCP Server
#'
#' Stops the MCP server if running as a background job.
#'
#' @return Invisibly returns TRUE on success
#' @export
stop_server <- function() {
  if (is.null(.mcp_env$server_job_id)) {
    cli::cli_alert_warning("No background server found to stop")
    cli::cli_alert_info("If server is running in foreground, use Ctrl+C or Escape")
    return(invisible(FALSE))
  }

  job_id <- .mcp_env$server_job_id
  port <- .mcp_env$server_port

  # Try to stop the job
  tryCatch({
    # RStudio doesn't have a direct job stop API, but we can try to
    # send a request to the server's shutdown endpoint if we add one,

    # or just inform the user

    # Check if server is still running
    status <- server_status(quiet = TRUE)

    if (status$running) {
      # Send shutdown request to server
      tryCatch({
        con <- url(sprintf("http://%s:%d/shutdown", .mcp_env$server_host, port))
        result <- readLines(con, warn = FALSE)
        close(con)
      }, error = function(e) {
        # Shutdown endpoint may not exist or server already stopped
      })

      cli::cli_alert_info("Server stop requested on port {port}")
      cli::cli_alert_info("Check Jobs pane to confirm job has stopped")
    } else {
      cli::cli_alert_info("Server was not running")
    }

    # Clear stored info
    .mcp_env$server_job_id <- NULL
    .mcp_env$server_port <- NULL
    .mcp_env$server_host <- NULL

    # Clean up temp script
    if (!is.null(.mcp_env$server_script) && file.exists(.mcp_env$server_script)) {
      unlink(.mcp_env$server_script)
      .mcp_env$server_script <- NULL
    }

    return(invisible(TRUE))

  }, error = function(e) {
    cli::cli_alert_danger("Error stopping server: {e$message}")
    return(invisible(FALSE))
  })
}

#' Check MCP Server Status
#'
#' Reports whether the MCP server is running and responsive.
#'
#' @param quiet Logical. If TRUE, suppress console output (default: FALSE)
#'
#' @return List with status information
#' @export
#'
#' @examples
#' \dontrun
#' server_status()
#' }
server_status <- function(quiet = FALSE) {
  host <- .mcp_env$server_host %||% "127.0.0.1"
  port <- .mcp_env$server_port %||% 8787
  job_id <- .mcp_env$server_job_id

  result <- list(
    running = FALSE,
    host = host,
    port = port,
    job_id = job_id,
    url = sprintf("http://%s:%d", host, port),
    health_check = NULL
  )

  # Try to connect to server
  tryCatch({
    con <- url(sprintf("http://%s:%d/health", host, port), open = "r")
    response <- readLines(con, warn = FALSE)
    close(con)

    result$running <- TRUE
    result$health_check <- jsonlite::fromJSON(paste(response, collapse = ""))

    if (!quiet) {
      cli::cli_alert_success("MCP Server is running on {host}:{port}")
      if (!is.null(job_id)) {
        cli::cli_alert_info("Job ID: {job_id}")
      }
      cli::cli_alert_info("Health: {result$health_check$status}")
    }

  }, error = function(e) {
    result$running <- FALSE

    if (!quiet) {
      cli::cli_alert_danger("MCP Server is not responding on {host}:{port}")
      if (!is.null(job_id)) {
        cli::cli_alert_info("Job ID {job_id} may have stopped - check Jobs pane")
      } else {
        cli::cli_alert_info("Start with: {.code start_server(background = TRUE)}")
      }
    }
  })

  return(invisible(result))
}

#' Run HTTP-based MCP server using plumber
#'
#' @param host Host address
#' @param port Port number
#'
#' @return Plumber server object
#' @keywords internal
run_http_server <- function(host, port) {
  logger::log_info("Starting HTTP server on {host}:{port}")


  api_path <- system.file("plumber", "api.R", package = "RstudioMCP")


  if (api_path == "") {
    # Fallback for development

    api_path <- fs::path_package("RstudioMCP", "inst", "plumber", "api.R")
    if (!fs::file_exists(api_path)) {
      cli::cli_abort("Could not find plumber API definition")
    }
  }


  pr <- plumber::plumb(api_path)
  pr$run(host = host, port = port)

  return(invisible(pr))
}

#' Run stdio-based MCP server
#'
#' @return NULL (runs until terminated)
#' @keywords internal
run_stdio_server <- function() {
  logger::log_info("Starting stdio server")


  # Read from stdin, write to stdout

  while (TRUE) {
    line <- readLines(con = stdin(), n = 1, warn = FALSE)

    if (length(line) == 0) {
      # EOF reached

      break
    }

    response <- handle_mcp_message(line)

    if (!is.null(response)) {
      cat(response, "\n", sep = "")
      flush(stdout())
    }

  }

  return(invisible(NULL))
}

#' Handle incoming MCP message
#'
#' @param message JSON string containing MCP request
#'
#' @return JSON string containing MCP response
#' @keywords internal
handle_mcp_message <- function(message) {
  tryCatch(
    {
      request <- jsonlite::fromJSON(message, simplifyVector = FALSE)

      method <- request$method
      params <- request$params %||% list()
      id <- request$id


      result <- switch(method,
        "initialize" = mcp_initialize(params),
        "tools/list" = mcp_list_tools(params),
        "tools/call" = mcp_call_tool(params),
        "notifications/initialized" = NULL,
        {
          logger::log_warn("Unknown method: {method}")
          list(error = list(code = -32601, message = "Method not found"))
        }
      )

      if (is.null(result)) {
        return(NULL)
      }

      response <- list(
        jsonrpc = "2.0",
        id = id,
        result = result
      )

      return(jsonlite::toJSON(response, auto_unbox = TRUE))
    },
    error = function(e) {
      logger::log_error("Error handling message: {e$message}")
      error_response <- list(
        jsonrpc = "2.0",
        id = NULL,
        error = list(
          code = -32603,
          message = e$message
        )
      )
      return(jsonlite::toJSON(error_response, auto_unbox = TRUE))
    }
  )
}
