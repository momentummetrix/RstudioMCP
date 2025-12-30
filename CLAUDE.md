# RStudio MCP Server

## Project Overview

This project creates a Model Context Protocol (MCP) server that enables Claude Code and Claude Desktop App to interact with and control RStudio IDE. The server exposes RStudio API functionality through MCP tools, allowing AI assistants to execute R code, manage files, navigate the IDE, and automate workflows.

## Architecture

```
┌─────────────────┐     ┌─────────────────┐     ┌─────────────────┐
│  Claude Code /  │────▶│   MCP Server    │────▶│    RStudio      │
│  Claude Desktop │     │   (Plumber/R)   │     │    (rstudioapi) │
└─────────────────┘     └─────────────────┘     └─────────────────┘
        │                       │
        │    stdio bridge       │
        └───────────────────────┘
              (Node.js)
```

### Key Components

1. **MCP Server** - R-based server using `{plumber}` that implements the MCP protocol
2. **RStudio API Bridge** - Functions wrapping `{rstudioapi}` for IDE control
3. **Tool Definitions** - MCP tool schemas exposing RStudio capabilities
4. **Stdio Bridge** - Node.js script bridging stdio transport to HTTP server

## Technology Stack

| Component | Technology | Purpose |
|-----------|------------|---------|
| Server Framework | `{plumber}` | HTTP API endpoints |
| IDE Interface | `{rstudioapi}` | RStudio IDE control |
| JSON Handling | `{jsonlite}` | MCP protocol serialization |
| Logging | `{logger}` | Server logging |
| Stdio Bridge | Node.js | Claude Code/Desktop compatibility |

## MCP Tools (58 total)

### Code Execution
- `rstudio_execute_code` - Execute R code with captured output, messages, warnings, and errors

### Document Operations
- `rstudio_get_active_document` - Get current document content
- `rstudio_set_document_contents` - Replace document content
- `rstudio_insert_text` - Insert text at cursor/position
- `rstudio_save_document` - Save active/specified document
- `rstudio_create_document` - Create new document

### File Operations
- `rstudio_open_file` - Open file in editor
- `rstudio_list_files` - List files with metadata (size, date, type)
- `rstudio_file_info` - Get detailed file information
- `rstudio_create_folder` - Create directories

### Navigation
- `rstudio_get_cursor_position` - Get current cursor location
- `rstudio_set_cursor_position` - Set cursor location
- `rstudio_get_selection` - Get selected text

### Project Management
- `rstudio_get_project_path` - Get active project directory

### Terminal Operations
- `rstudio_terminal_execute` - Run command in terminal
- `rstudio_terminal_list` - List available terminals

### Job Management
- `rstudio_run_job` - Run R script as background job
- `rstudio_list_jobs` - List running jobs

### Session Operations
- `rstudio_restart_session` - Restart R session
- `rstudio_get_session_info` - Get session and R version info

### Source and Package Operations
- `rstudio_source_file` - Source an R script
- `rstudio_install_packages` - Install R packages from CRAN
- `rstudio_load_packages` - Load R packages with library()

### Working Directory
- `rstudio_get_working_directory` - Get current working directory
- `rstudio_set_working_directory` - Set working directory

### Environment and Objects
- `rstudio_list_objects` - List objects in R environment
- `rstudio_remove_objects` - Remove objects from environment
- `rstudio_get_object_info` - Get object class, dimensions, structure

### Help and Documentation
- `rstudio_show_help` - Show R help for function/topic
- `rstudio_search_help` - Search R help documentation

### Data Operations
- `rstudio_read_data` - Read data from file (CSV, RDS, Excel, etc.)
- `rstudio_view_data` - Open data frame in RStudio viewer
- `rstudio_data_summary` - Get data frame summary

### Diagnostics
- `rstudio_get_last_error` - Get last error message and traceback
- `rstudio_get_warnings` - Get recent warning messages

### Build Tools
- `rstudio_build_package` - Build R package
- `rstudio_check_package` - Run R CMD check
- `rstudio_test_package` - Run testthat tests
- `rstudio_document_package` - Generate roxygen2 documentation
- `rstudio_load_all` - Load all package code with devtools

### Quarto/RMarkdown
- `rstudio_render_document` - Render .qmd or .Rmd files

### Plots
- `rstudio_save_plot` - Save current plot to file

### Git Integration
- `rstudio_git_status` - Get git status (branch, staged, modified, untracked)
- `rstudio_git_diff` - Get git diff output
- `rstudio_git_log` - Get commit history
- `rstudio_git_branch` - Get current and all branches

### Console History
- `rstudio_get_console_history` - Get recent console commands

### Code Snippets
- `rstudio_insert_snippet` - Insert code templates (function_def, roxygen_header, test_that, shiny_module, tryCatch_block, ggplot_template, pipe_chain)

### Debugging
- `rstudio_set_breakpoint` - Navigate to breakpoint location
- `rstudio_debug_function` - Enable debug mode for a function
- `rstudio_undebug_function` - Disable debug mode
- `rstudio_list_debugged` - List debugged functions

### Database/Connections
- `rstudio_list_connections` - List active DBI connections
- `rstudio_execute_sql` - Execute SQL queries
- `rstudio_list_tables` - List database tables

### Environment Snapshots
- `rstudio_save_environment` - Save workspace to .RData
- `rstudio_load_environment` - Load workspace snapshot
- `rstudio_compare_environment` - Compare current vs saved environment

## File Structure

```
RstudioMCP/
├── CLAUDE.md                 # This file
├── DESCRIPTION               # Package metadata
├── NAMESPACE                 # Package exports
├── LICENSE                   # MIT license
├── config.yaml               # Server configuration
├── R/
│   ├── server.R              # Main server (HTTP & stdio)
│   ├── mcp_protocol.R        # MCP protocol handlers
│   ├── rstudio_tools.R       # rstudioapi wrappers (38 tools)
│   ├── tool_definitions.R    # MCP tool schemas
│   └── utils.R               # Helper functions
├── bin/
│   └── rstudio-mcp-stdio     # Node.js stdio bridge
├── inst/
│   └── plumber/
│       └── api.R             # Plumber HTTP API
├── tests/
│   └── testthat/
│       ├── test-mcp_protocol.R
│       ├── test-rstudio_tools.R
│       └── test-utils.R
└── examples/
    ├── claude-code-config.json
    └── claude-desktop-config.json
```

## Quick Start

### 1. Install Dependencies

```r
install.packages(c("plumber", "rstudioapi", "jsonlite", "logger", "cli", "rlang", "fs"))
```

### 2. Start Server in RStudio

```r
devtools::load_all()

# Option A: Background mode (recommended - keeps console free)
start_server(port = 8787, background = TRUE)

# Option B: Foreground mode (blocks console)
start_server(port = 8787)
```

#### Server Management

```r
# Check server status
server_status()

# Stop background server
stop_server()
```

### 3. Configure Claude Code

Add to `~/.claude.json`:

```json
{
  "mcpServers": {
    "rstudio": {
      "command": "node",
      "args": ["/path/to/RstudioMCP/bin/rstudio-mcp-stdio"],
      "env": {
        "RSTUDIO_MCP_HOST": "127.0.0.1",
        "RSTUDIO_MCP_PORT": "8787"
      }
    }
  }
}
```

### 4. Test Connection

```bash
# Health check
curl http://127.0.0.1:8787/health

# List tools
curl -X POST http://127.0.0.1:8787/mcp/tools/list \
  -H "Content-Type: application/json" \
  -d '{"jsonrpc":"2.0","id":1,"params":{}}'

# Execute code
curl -X POST http://127.0.0.1:8787/mcp/tools/call \
  -H "Content-Type: application/json" \
  -d '{"jsonrpc":"2.0","id":1,"params":{"name":"rstudio_execute_code","arguments":{"code":"print(1+1)"}}}'
```

## Development Guidelines

### R Code Style
- Use tidyverse style guide (snake_case, pipes `|>`)
- Use `{cli}` for user-facing messages
- Use `{rlang}` for error handling with `abort()`, `warn()`, `inform()`
- All functions must have roxygen2 documentation
- Explicit `return()` statements in all functions

### Adding New Tools

1. Add tool schema in `R/tool_definitions.R` in `get_tool_definitions()`
2. Add tool function mapping in `get_tool_registry()`
3. Implement tool function in `R/rstudio_tools.R`
4. Restart the plumber server to pick up changes

### Security Considerations
- Validate all file paths (prevent directory traversal)
- Sanitize code execution inputs
- Log all operations for audit trail
- Server runs on localhost only by default

## Important Constraints

- `rstudioapi` functions only work when called from within RStudio
- The HTTP server must be started from the RStudio console
- Background jobs have separate R sessions
- Some functions require user interaction (dialogs)

## Commands

```bash
# Run tests
Rscript -e "devtools::test()"
Rscript -e "devtools::check()"

# Start server (from within RStudio console)
devtools::load_all()
start_server(port = 8787)

# Test stdio bridge
echo '{"jsonrpc":"2.0","id":1,"method":"initialize","params":{}}' | \
  node bin/rstudio-mcp-stdio
```

## Resources

- [MCP Specification](https://modelcontextprotocol.io/specification)
- [rstudioapi documentation](https://rstudio.github.io/rstudioapi/)
- [Plumber documentation](https://www.rplumber.io/)
- [Claude MCP docs](https://docs.anthropic.com/en/docs/mcp)
