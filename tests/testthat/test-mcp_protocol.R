# Test MCP Protocol Handlers

test_that("mcp_initialize returns correct structure", {
  result <- mcp_initialize()

  expect_type(result, "list")
  expect_true("protocolVersion" %in% names(result))
  expect_true("serverInfo" %in% names(result))
  expect_true("capabilities" %in% names(result))

  expect_equal(result$serverInfo$name, "rstudio-mcp")
  expect_true("tools" %in% names(result$capabilities))
})

test_that("mcp_initialize handles client info", {
  params <- list(
    clientInfo = list(
      name = "test-client",
      version = "1.0.0"
    )
  )

  result <- mcp_initialize(params)

  expect_type(result, "list")
  expect_equal(result$serverInfo$name, "rstudio-mcp")
})

test_that("mcp_list_tools returns tool definitions", {
  result <- mcp_list_tools()

  expect_type(result, "list")
  expect_true("tools" %in% names(result))
  expect_type(result$tools, "list")
  expect_true(length(result$tools) > 0)

  # Check first tool has required fields
  first_tool <- result$tools[[1]]
  expect_true("name" %in% names(first_tool))
  expect_true("description" %in% names(first_tool))
  expect_true("inputSchema" %in% names(first_tool))
})

test_that("mcp_call_tool returns error for unknown tool", {
  params <- list(
    name = "nonexistent_tool",
    arguments = list()
  )

  result <- mcp_call_tool(params)

  expect_type(result, "list")
  expect_true(result$isError)
})

test_that("tool definitions have valid JSON schemas", {
  tools <- get_tool_definitions()

  for (tool in tools) {
    expect_true("name" %in% names(tool), info = "Tool missing name")
    expect_true("description" %in% names(tool), info = paste("Tool", tool$name, "missing description"))
    expect_true("inputSchema" %in% names(tool), info = paste("Tool", tool$name, "missing inputSchema"))

    schema <- tool$inputSchema
    expect_equal(schema$type, "object", info = paste("Tool", tool$name, "schema type should be object"))
    expect_true("properties" %in% names(schema), info = paste("Tool", tool$name, "schema missing properties"))
    expect_true("required" %in% names(schema), info = paste("Tool", tool$name, "schema missing required"))
  }
})

test_that("tool registry matches tool definitions", {
  definitions <- get_tool_definitions()
  registry <- get_tool_registry()

  definition_names <- vapply(definitions, function(x) x$name, character(1))
  registry_names <- names(registry)

  # Every defined tool should have an implementation
 for (name in definition_names) {
    expect_true(name %in% registry_names,
      info = paste("Tool", name, "defined but not in registry")
    )
  }

  # Every implementation should have a definition
  for (name in registry_names) {
    expect_true(name %in% definition_names,
      info = paste("Tool", name, "in registry but not defined")
    )
  }
})
