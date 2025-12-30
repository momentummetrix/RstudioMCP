#' MCP Protocol Handlers
#'
#' Functions implementing the Model Context Protocol specification.
#'
#' @name mcp_protocol
NULL

#' Handle MCP initialize request
#'
#' @param params List of initialization parameters from client
#'
#' @return List containing server info and capabilities
#' @export
mcp_initialize <- function(params = list()) {
  logger::log_info("MCP initialize request received")

  client_info <- params$clientInfo
  if (!is.null(client_info)) {
    logger::log_info("Client: {client_info$name} v{client_info$version}")
  }

  return(list(
    protocolVersion = "2024-11-05",
    serverInfo = list(
      name = "rstudio-mcp",
      version = as.character(utils::packageVersion("RstudioMCP"))
    ),
    capabilities = list(
      tools = list()
    )
  ))
}

#' Handle MCP tools/list request
#'
#' @param params List of request parameters (currently unused)
#'
#' @return List containing available tools
#' @export
mcp_list_tools <- function(params = list()) {
  logger::log_debug("tools/list request received")

  return(list(
    tools = get_tool_definitions()
  ))
}

#' Handle MCP tools/call request
#'
#' @param params List containing tool name and arguments
#'
#' @return List containing tool execution result
#' @export
mcp_call_tool <- function(params = list()) {
  tool_name <- params$name
  arguments <- params$arguments %||% list()

  logger::log_info("tools/call: {tool_name}")
  logger::log_debug("Arguments: {jsonlite::toJSON(arguments, auto_unbox = TRUE)}")

  # Get available tools
  tools <- get_tool_registry()

  if (!tool_name %in% names(tools)) {
    return(list(
      isError = TRUE,
      content = list(
        list(
          type = "text",
          text = paste("Unknown tool:", tool_name)
        )
      )
    ))
  }

  # Execute the tool
  tryCatch(
    {
      tool_fn <- tools[[tool_name]]
      result <- do.call(tool_fn, arguments)

      return(list(
        content = list(
          list(
            type = "text",
            text = if (is.character(result)) result else jsonlite::toJSON(result, auto_unbox = TRUE, pretty = TRUE)
          )
        )
      ))
    },
    error = function(e) {
      logger::log_error("Tool execution error: {e$message}")
      return(list(
        isError = TRUE,
        content = list(
          list(
            type = "text",
            text = paste("Error:", e$message)
          )
        )
      ))
    }
  )
}

#' Null coalescing operator
#'
#' @param x Value to test
#' @param y Default value if x is NULL
#'
#' @return x if not NULL, otherwise y
#' @keywords internal
`%||%` <- function(x, y) {
  if (is.null(x)) y else x
}
