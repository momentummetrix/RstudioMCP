#' Tool Definitions
#'
#' MCP tool schemas and registry for RStudio operations.
#'
#' @name tool_definitions
NULL

#' Get all tool definitions for MCP
#'
#' @return List of tool definitions with JSON Schema
#' @keywords internal
get_tool_definitions <- function() {
  list(
    # Code Execution
    list(
      name = "rstudio_execute_code",
      description = "Execute R code and capture output, messages, warnings, and errors. Returns the result value and any printed output.",
      inputSchema = list(
        type = "object",
        properties = list(
          code = list(
            type = "string",
            description = "R code to execute"
          ),
          echo = list(
            type = "boolean",
            description = "Whether to echo the code in the console (default: TRUE)",
            default = TRUE
          ),
          capture = list(
            type = "boolean",
            description = "Whether to capture and return output (default: TRUE). Set to FALSE for faster execution without output capture.",
            default = TRUE
          )
        ),
        required = list("code")
      )
    ),

    # Document Operations
    list(
      name = "rstudio_get_active_document",
      description = "Get the content and metadata of the currently active document in RStudio editor.",
      inputSchema = list(
        type = "object",
        properties = list(),
        required = list()
      )
    ),
    list(
      name = "rstudio_set_document_contents",
      description = "Replace the entire contents of the active document or a specified document.",
      inputSchema = list(
        type = "object",
        properties = list(
          text = list(
            type = "string",
            description = "New content for the document"
          ),
          id = list(
            type = "string",
            description = "Document ID (optional, defaults to active document)"
          )
        ),
        required = list("text")
      )
    ),
    list(
      name = "rstudio_insert_text",
      description = "Insert text at the current cursor position or a specified location.",
      inputSchema = list(
        type = "object",
        properties = list(
          text = list(
            type = "string",
            description = "Text to insert"
          ),
          line = list(
            type = "integer",
            description = "Line number (1-indexed, optional)"
          ),
          column = list(
            type = "integer",
            description = "Column number (1-indexed, optional)"
          )
        ),
        required = list("text")
      )
    ),
    list(
      name = "rstudio_save_document",
      description = "Save the active document or a specified document.",
      inputSchema = list(
        type = "object",
        properties = list(
          id = list(
            type = "string",
            description = "Document ID (optional, defaults to active document)"
          )
        ),
        required = list()
      )
    ),

    # File Operations
    list(
      name = "rstudio_open_file",
      description = "Open a file in the RStudio editor.",
      inputSchema = list(
        type = "object",
        properties = list(
          path = list(
            type = "string",
            description = "Path to the file to open"
          ),
          line = list(
            type = "integer",
            description = "Line number to navigate to (optional)"
          ),
          column = list(
            type = "integer",
            description = "Column number to navigate to (optional)"
          )
        ),
        required = list("path")
      )
    ),
    list(
      name = "rstudio_create_document",
      description = "Create a new document in RStudio.",
      inputSchema = list(
        type = "object",
        properties = list(
          text = list(
            type = "string",
            description = "Initial content for the document (optional)",
            default = ""
          ),
          type = list(
            type = "string",
            description = "Document type: 'r', 'rmarkdown', 'sql', etc.",
            default = "r"
          )
        ),
        required = list()
      )
    ),

    # Navigation
    list(
      name = "rstudio_get_cursor_position",
      description = "Get the current cursor position in the active document.",
      inputSchema = list(
        type = "object",
        properties = list(),
        required = list()
      )
    ),
    list(
      name = "rstudio_set_cursor_position",
      description = "Set the cursor position in the active document.",
      inputSchema = list(
        type = "object",
        properties = list(
          line = list(
            type = "integer",
            description = "Line number (1-indexed)"
          ),
          column = list(
            type = "integer",
            description = "Column number (1-indexed)"
          )
        ),
        required = list("line", "column")
      )
    ),
    list(
      name = "rstudio_get_selection",
      description = "Get the currently selected text in the active document.",
      inputSchema = list(
        type = "object",
        properties = list(),
        required = list()
      )
    ),

    # Project Operations
    list(
      name = "rstudio_get_project_path",
      description = "Get the path of the currently active RStudio project.",
      inputSchema = list(
        type = "object",
        properties = list(),
        required = list()
      )
    ),

    # Terminal Operations
    list(
      name = "rstudio_terminal_execute",
      description = "Execute a command in the RStudio terminal.",
      inputSchema = list(
        type = "object",
        properties = list(
          command = list(
            type = "string",
            description = "Command to execute in the terminal"
          ),
          show = list(
            type = "boolean",
            description = "Whether to show the terminal pane (default: TRUE)",
            default = TRUE
          )
        ),
        required = list("command")
      )
    ),
    list(
      name = "rstudio_terminal_list",
      description = "List all available terminals in RStudio.",
      inputSchema = list(
        type = "object",
        properties = list(),
        required = list()
      )
    ),
    list(
      name = "rstudio_terminal_create",
      description = "Create a new terminal in RStudio.",
      inputSchema = list(
        type = "object",
        properties = list(
          show = list(
            type = "boolean",
            description = "Whether to bring terminal to front (default: TRUE)",
            default = TRUE
          )
        ),
        required = list()
      )
    ),
    list(
      name = "rstudio_terminal_send",
      description = "Send text to a terminal without executing (use for interactive input).",
      inputSchema = list(
        type = "object",
        properties = list(
          id = list(
            type = "string",
            description = "Terminal ID (from terminal_list or terminal_create)"
          ),
          text = list(
            type = "string",
            description = "Text to send to terminal"
          )
        ),
        required = list("id", "text")
      )
    ),
    list(
      name = "rstudio_terminal_buffer",
      description = "Get the output buffer contents from a terminal.",
      inputSchema = list(
        type = "object",
        properties = list(
          id = list(
            type = "string",
            description = "Terminal ID"
          )
        ),
        required = list("id")
      )
    ),
    list(
      name = "rstudio_terminal_kill",
      description = "Kill (terminate) a terminal.",
      inputSchema = list(
        type = "object",
        properties = list(
          id = list(
            type = "string",
            description = "Terminal ID to kill"
          )
        ),
        required = list("id")
      )
    ),
    list(
      name = "rstudio_terminal_clear",
      description = "Clear the terminal buffer.",
      inputSchema = list(
        type = "object",
        properties = list(
          id = list(
            type = "string",
            description = "Terminal ID to clear"
          )
        ),
        required = list("id")
      )
    ),
    list(
      name = "rstudio_terminal_activate",
      description = "Bring a terminal to the front (activate it).",
      inputSchema = list(
        type = "object",
        properties = list(
          id = list(
            type = "string",
            description = "Terminal ID to activate"
          )
        ),
        required = list("id")
      )
    ),
    list(
      name = "rstudio_terminal_context",
      description = "Get terminal context including working directory, shell, and status.",
      inputSchema = list(
        type = "object",
        properties = list(
          id = list(
            type = "string",
            description = "Terminal ID"
          )
        ),
        required = list("id")
      )
    ),
    list(
      name = "rstudio_terminal_exit_code",
      description = "Get the exit code of the last command run in a terminal.",
      inputSchema = list(
        type = "object",
        properties = list(
          id = list(
            type = "string",
            description = "Terminal ID"
          )
        ),
        required = list("id")
      )
    ),

    # Job Operations
    list(
      name = "rstudio_run_job",
      description = "Run an R script as a background job.",
      inputSchema = list(
        type = "object",
        properties = list(
          path = list(
            type = "string",
            description = "Path to the R script to run"
          ),
          name = list(
            type = "string",
            description = "Display name for the job (optional)"
          ),
          working_dir = list(
            type = "string",
            description = "Working directory for the job (optional)"
          )
        ),
        required = list("path")
      )
    ),
    list(
      name = "rstudio_list_jobs",
      description = "List all running and completed background jobs.",
      inputSchema = list(
        type = "object",
        properties = list(),
        required = list()
      )
    ),

    # Session Operations
    list(
      name = "rstudio_restart_session",
      description = "Restart the R session. WARNING: This will clear the environment.",
      inputSchema = list(
        type = "object",
        properties = list(),
        required = list()
      )
    ),
    list(
      name = "rstudio_get_session_info",
      description = "Get information about the current RStudio session and R version.",
      inputSchema = list(
        type = "object",
        properties = list(),
        required = list()
      )
    ),

    # Source and Package Operations
    list(
      name = "rstudio_source_file",
      description = "Source (execute) an R script file.",
      inputSchema = list(
        type = "object",
        properties = list(
          path = list(
            type = "string",
            description = "Path to the R script to source"
          ),
          echo = list(
            type = "boolean",
            description = "Whether to echo the code (default: TRUE)",
            default = TRUE
          ),
          local = list(
            type = "boolean",
            description = "Whether to source in local environment (default: FALSE)",
            default = FALSE
          )
        ),
        required = list("path")
      )
    ),
    list(
      name = "rstudio_install_packages",
      description = "Install R packages from CRAN.",
      inputSchema = list(
        type = "object",
        properties = list(
          packages = list(
            type = "array",
            items = list(type = "string"),
            description = "Package names to install"
          ),
          repos = list(
            type = "string",
            description = "Repository URL (default: CRAN)",
            default = "https://cloud.r-project.org"
          )
        ),
        required = list("packages")
      )
    ),
    list(
      name = "rstudio_load_packages",
      description = "Load R packages using library().",
      inputSchema = list(
        type = "object",
        properties = list(
          packages = list(
            type = "array",
            items = list(type = "string"),
            description = "Package names to load"
          )
        ),
        required = list("packages")
      )
    ),

    # Working Directory
    list(
      name = "rstudio_get_working_directory",
      description = "Get the current working directory and project path.",
      inputSchema = list(
        type = "object",
        properties = list(),
        required = list()
      )
    ),
    list(
      name = "rstudio_set_working_directory",
      description = "Set the current working directory. Use 'project' to switch to the RStudio project root.",
      inputSchema = list(
        type = "object",
        properties = list(
          path = list(
            type = "string",
            description = "Path to set as working directory. Use 'project' to switch to project root."
          )
        ),
        required = list("path")
      )
    ),

    # Environment and Objects
    list(
      name = "rstudio_list_objects",
      description = "List objects in the current R environment.",
      inputSchema = list(
        type = "object",
        properties = list(
          pattern = list(
            type = "string",
            description = "Regex pattern to filter object names (optional)"
          ),
          all_names = list(
            type = "boolean",
            description = "Include hidden objects starting with dot (default: FALSE)",
            default = FALSE
          )
        ),
        required = list()
      )
    ),
    list(
      name = "rstudio_remove_objects",
      description = "Remove objects from the R environment.",
      inputSchema = list(
        type = "object",
        properties = list(
          objects = list(
            type = "array",
            items = list(type = "string"),
            description = "Object names to remove"
          ),
          all = list(
            type = "boolean",
            description = "Remove ALL objects (use with caution)",
            default = FALSE
          )
        ),
        required = list()
      )
    ),
    list(
      name = "rstudio_get_object_info",
      description = "Get information about an R object (class, dimensions, structure).",
      inputSchema = list(
        type = "object",
        properties = list(
          name = list(
            type = "string",
            description = "Name of the object"
          )
        ),
        required = list("name")
      )
    ),

    # Help and Documentation
    list(
      name = "rstudio_show_help",
      description = "Show R help for a function or topic.",
      inputSchema = list(
        type = "object",
        properties = list(
          topic = list(
            type = "string",
            description = "Function name or help topic"
          ),
          package = list(
            type = "string",
            description = "Package name (optional)"
          )
        ),
        required = list("topic")
      )
    ),
    list(
      name = "rstudio_search_help",
      description = "Search R help documentation.",
      inputSchema = list(
        type = "object",
        properties = list(
          pattern = list(
            type = "string",
            description = "Search pattern"
          )
        ),
        required = list("pattern")
      )
    ),

    # Data Operations
    list(
      name = "rstudio_read_data",
      description = "Read data from a file (CSV, RDS, Excel, etc.).",
      inputSchema = list(
        type = "object",
        properties = list(
          path = list(
            type = "string",
            description = "Path to the data file"
          ),
          assign_to = list(
            type = "string",
            description = "Variable name to assign the data to"
          )
        ),
        required = list("path", "assign_to")
      )
    ),
    list(
      name = "rstudio_view_data",
      description = "Open a data frame in RStudio's data viewer.",
      inputSchema = list(
        type = "object",
        properties = list(
          name = list(
            type = "string",
            description = "Name of the data frame to view"
          )
        ),
        required = list("name")
      )
    ),
    list(
      name = "rstudio_data_summary",
      description = "Get a summary of a data frame (dimensions, column types, head).",
      inputSchema = list(
        type = "object",
        properties = list(
          name = list(
            type = "string",
            description = "Name of the data frame"
          ),
          n_rows = list(
            type = "integer",
            description = "Number of rows to show (default: 6)",
            default = 6
          )
        ),
        required = list("name")
      )
    ),

    # Diagnostics and Errors
    list(
      name = "rstudio_get_last_error",
      description = "Get the last error message and traceback.",
      inputSchema = list(
        type = "object",
        properties = list(),
        required = list()
      )
    ),
    list(
      name = "rstudio_get_warnings",
      description = "Get recent warning messages.",
      inputSchema = list(
        type = "object",
        properties = list(),
        required = list()
      )
    ),

    # Build Tools
    list(
      name = "rstudio_build_package",
      description = "Build an R package (runs R CMD build).",
      inputSchema = list(
        type = "object",
        properties = list(
          path = list(
            type = "string",
            description = "Path to package directory (default: current project)"
          )
        ),
        required = list()
      )
    ),
    list(
      name = "rstudio_check_package",
      description = "Check an R package (runs R CMD check).",
      inputSchema = list(
        type = "object",
        properties = list(
          path = list(
            type = "string",
            description = "Path to package directory (default: current project)"
          )
        ),
        required = list()
      )
    ),
    list(
      name = "rstudio_test_package",
      description = "Run package tests using testthat.",
      inputSchema = list(
        type = "object",
        properties = list(
          path = list(
            type = "string",
            description = "Path to package directory (default: current project)"
          )
        ),
        required = list()
      )
    ),
    list(
      name = "rstudio_document_package",
      description = "Generate package documentation using roxygen2.",
      inputSchema = list(
        type = "object",
        properties = list(
          path = list(
            type = "string",
            description = "Path to package directory (default: current project)"
          )
        ),
        required = list()
      )
    ),
    list(
      name = "rstudio_load_all",
      description = "Load all package code using devtools::load_all().",
      inputSchema = list(
        type = "object",
        properties = list(
          path = list(
            type = "string",
            description = "Path to package directory (default: current project)"
          )
        ),
        required = list()
      )
    ),

    # Quarto/RMarkdown
    list(
      name = "rstudio_render_document",
      description = "Render a Quarto or RMarkdown document.",
      inputSchema = list(
        type = "object",
        properties = list(
          path = list(
            type = "string",
            description = "Path to the .qmd or .Rmd file"
          ),
          output_format = list(
            type = "string",
            description = "Output format (e.g., 'html', 'pdf', 'docx')"
          )
        ),
        required = list("path")
      )
    ),

    # Plots
    list(
      name = "rstudio_save_plot",
      description = "Save the current plot to a file.",
      inputSchema = list(
        type = "object",
        properties = list(
          path = list(
            type = "string",
            description = "Output file path (e.g., 'plot.png', 'figure.pdf')"
          ),
          width = list(
            type = "number",
            description = "Width in inches (default: 7)",
            default = 7
          ),
          height = list(
            type = "number",
            description = "Height in inches (default: 7)",
            default = 7
          ),
          dpi = list(
            type = "integer",
            description = "Resolution in DPI (default: 300)",
            default = 300
          )
        ),
        required = list("path")
      )
    ),

    # File Browser Tools
    list(
      name = "rstudio_list_files",
      description = "List files in a directory with metadata (size, modified date, type). Defaults to project directory if available.",
      inputSchema = list(
        type = "object",
        properties = list(
          path = list(
            type = "string",
            description = "Directory path (defaults to project directory, or working directory if no project)"
          ),
          pattern = list(
            type = "string",
            description = "Regex pattern to filter files (optional)"
          ),
          recursive = list(
            type = "boolean",
            description = "Include subdirectories (default: FALSE)",
            default = FALSE
          ),
          full_names = list(
            type = "boolean",
            description = "Return full paths (default: TRUE)",
            default = TRUE
          )
        ),
        required = list()
      )
    ),
    list(
      name = "rstudio_file_info",
      description = "Get detailed information about a file (size, dates, permissions, line count for text files).",
      inputSchema = list(
        type = "object",
        properties = list(
          path = list(
            type = "string",
            description = "Path to the file"
          )
        ),
        required = list("path")
      )
    ),
    list(
      name = "rstudio_create_folder",
      description = "Create a new folder/directory.",
      inputSchema = list(
        type = "object",
        properties = list(
          path = list(
            type = "string",
            description = "Path for the new folder"
          ),
          recursive = list(
            type = "boolean",
            description = "Create parent directories if needed (default: TRUE)",
            default = TRUE
          )
        ),
        required = list("path")
      )
    ),
    list(
      name = "rstudio_create_file",
      description = "Create a new file with optional template. Supports: qmd, rmd, r, test, shiny, function_r templates.",
      inputSchema = list(
        type = "object",
        properties = list(
          path = list(
            type = "string",
            description = "File path (relative to project or absolute)"
          ),
          content = list(
            type = "string",
            description = "Initial file content (optional, overrides template)"
          ),
          template = list(
            type = "string",
            description = "Template type: 'qmd', 'rmd', 'r', 'test', 'shiny', 'function_r'",
            enum = list("qmd", "rmd", "r", "test", "shiny", "function_r")
          ),
          open = list(
            type = "boolean",
            description = "Open file in RStudio after creation (default: TRUE)",
            default = TRUE
          ),
          overwrite = list(
            type = "boolean",
            description = "Overwrite if file exists (default: FALSE)",
            default = FALSE
          )
        ),
        required = list("path")
      )
    ),
    list(
      name = "rstudio_read_file",
      description = "Read contents of a file. For large files, use start_line and end_line to read portions.",
      inputSchema = list(
        type = "object",
        properties = list(
          path = list(
            type = "string",
            description = "File path (relative to project or absolute)"
          ),
          start_line = list(
            type = "integer",
            description = "Starting line number (1-indexed, optional)"
          ),
          end_line = list(
            type = "integer",
            description = "Ending line number (optional)"
          )
        ),
        required = list("path")
      )
    ),
    list(
      name = "rstudio_write_file",
      description = "Write content to a file. Creates parent directories if needed.",
      inputSchema = list(
        type = "object",
        properties = list(
          path = list(
            type = "string",
            description = "File path (relative to project or absolute)"
          ),
          content = list(
            type = "string",
            description = "Content to write"
          ),
          append = list(
            type = "boolean",
            description = "Append to file instead of overwriting (default: FALSE)",
            default = FALSE
          )
        ),
        required = list("path", "content")
      )
    ),
    list(
      name = "rstudio_delete_file",
      description = "Delete a file or folder.",
      inputSchema = list(
        type = "object",
        properties = list(
          path = list(
            type = "string",
            description = "Path to delete (relative to project or absolute)"
          ),
          recursive = list(
            type = "boolean",
            description = "For folders, delete contents recursively (default: FALSE)",
            default = FALSE
          )
        ),
        required = list("path")
      )
    ),
    list(
      name = "rstudio_rename_file",
      description = "Rename or move a file/folder.",
      inputSchema = list(
        type = "object",
        properties = list(
          from = list(
            type = "string",
            description = "Source path"
          ),
          to = list(
            type = "string",
            description = "Destination path"
          )
        ),
        required = list("from", "to")
      )
    ),
    list(
      name = "rstudio_copy_file",
      description = "Copy a file or folder.",
      inputSchema = list(
        type = "object",
        properties = list(
          from = list(
            type = "string",
            description = "Source path"
          ),
          to = list(
            type = "string",
            description = "Destination path"
          ),
          overwrite = list(
            type = "boolean",
            description = "Overwrite if destination exists (default: FALSE)",
            default = FALSE
          )
        ),
        required = list("from", "to")
      )
    ),
    list(
      name = "rstudio_find_in_files",
      description = "Search for text pattern across project files.",
      inputSchema = list(
        type = "object",
        properties = list(
          pattern = list(
            type = "string",
            description = "Regex pattern to search for"
          ),
          path = list(
            type = "string",
            description = "Directory to search (defaults to project)"
          ),
          file_pattern = list(
            type = "string",
            description = "File name pattern to filter (e.g., '\\\\.R$' for R files)"
          ),
          ignore_case = list(
            type = "boolean",
            description = "Case insensitive search (default: FALSE)",
            default = FALSE
          ),
          max_results = list(
            type = "integer",
            description = "Maximum results to return (default: 100)",
            default = 100
          )
        ),
        required = list("pattern")
      )
    ),
    list(
      name = "rstudio_send_to_console",
      description = "Send code to the console without executing it (for user to run manually).",
      inputSchema = list(
        type = "object",
        properties = list(
          code = list(
            type = "string",
            description = "Code to send to console"
          ),
          execute = list(
            type = "boolean",
            description = "Execute the code (default: FALSE, just paste)",
            default = FALSE
          ),
          echo = list(
            type = "boolean",
            description = "Echo the code (default: TRUE)",
            default = TRUE
          )
        ),
        required = list("code")
      )
    ),

    # Git Integration Tools
    list(
      name = "rstudio_git_status",
      description = "Get git repository status (branch, staged, modified, untracked files).",
      inputSchema = list(
        type = "object",
        properties = list(
          path = list(
            type = "string",
            description = "Repository path (defaults to project directory)"
          )
        ),
        required = list()
      )
    ),
    list(
      name = "rstudio_git_diff",
      description = "Get git diff output for changes.",
      inputSchema = list(
        type = "object",
        properties = list(
          path = list(
            type = "string",
            description = "Repository path (defaults to project directory)"
          ),
          file = list(
            type = "string",
            description = "Specific file to diff (optional)"
          ),
          staged = list(
            type = "boolean",
            description = "Show staged changes instead of unstaged (default: FALSE)",
            default = FALSE
          )
        ),
        required = list()
      )
    ),
    list(
      name = "rstudio_git_log",
      description = "Get git commit history.",
      inputSchema = list(
        type = "object",
        properties = list(
          path = list(
            type = "string",
            description = "Repository path (defaults to project directory)"
          ),
          n = list(
            type = "integer",
            description = "Number of commits to show (default: 10)",
            default = 10
          ),
          oneline = list(
            type = "boolean",
            description = "Use compact one-line format (default: TRUE)",
            default = TRUE
          )
        ),
        required = list()
      )
    ),
    list(
      name = "rstudio_git_branch",
      description = "Get current branch and list all branches.",
      inputSchema = list(
        type = "object",
        properties = list(
          path = list(
            type = "string",
            description = "Repository path (defaults to project directory)"
          )
        ),
        required = list()
      )
    ),
    list(
      name = "rstudio_git_add",
      description = "Stage files for commit (git add).",
      inputSchema = list(
        type = "object",
        properties = list(
          files = list(
            type = "array",
            items = list(type = "string"),
            description = "Files to stage (NULL for all changes)"
          ),
          path = list(
            type = "string",
            description = "Repository path (defaults to project directory)"
          )
        ),
        required = list()
      )
    ),
    list(
      name = "rstudio_git_commit",
      description = "Commit staged changes.",
      inputSchema = list(
        type = "object",
        properties = list(
          message = list(
            type = "string",
            description = "Commit message"
          ),
          path = list(
            type = "string",
            description = "Repository path (defaults to project directory)"
          )
        ),
        required = list("message")
      )
    ),
    list(
      name = "rstudio_git_push",
      description = "Push commits to remote repository.",
      inputSchema = list(
        type = "object",
        properties = list(
          remote = list(
            type = "string",
            description = "Remote name (default: origin)",
            default = "origin"
          ),
          branch = list(
            type = "string",
            description = "Branch to push (default: current branch)"
          ),
          path = list(
            type = "string",
            description = "Repository path (defaults to project directory)"
          )
        ),
        required = list()
      )
    ),
    list(
      name = "rstudio_git_pull",
      description = "Pull changes from remote repository.",
      inputSchema = list(
        type = "object",
        properties = list(
          remote = list(
            type = "string",
            description = "Remote name (default: origin)",
            default = "origin"
          ),
          branch = list(
            type = "string",
            description = "Branch to pull (default: current branch)"
          ),
          path = list(
            type = "string",
            description = "Repository path (defaults to project directory)"
          )
        ),
        required = list()
      )
    ),
    list(
      name = "rstudio_git_checkout",
      description = "Switch branches or restore files. Can also create new branches with create=true.",
      inputSchema = list(
        type = "object",
        properties = list(
          target = list(
            type = "string",
            description = "Branch name or file path to checkout"
          ),
          create = list(
            type = "boolean",
            description = "If true, create new branch (-b flag)",
            default = FALSE
          ),
          path = list(
            type = "string",
            description = "Repository path (defaults to project directory)"
          )
        ),
        required = list("target")
      )
    ),
    list(
      name = "rstudio_git_create_branch",
      description = "Create a new branch without switching to it.",
      inputSchema = list(
        type = "object",
        properties = list(
          name = list(
            type = "string",
            description = "Name for the new branch"
          ),
          start_point = list(
            type = "string",
            description = "Starting point (commit, branch, or tag)"
          ),
          path = list(
            type = "string",
            description = "Repository path (defaults to project directory)"
          )
        ),
        required = list("name")
      )
    ),
    list(
      name = "rstudio_git_delete_branch",
      description = "Delete a branch.",
      inputSchema = list(
        type = "object",
        properties = list(
          name = list(
            type = "string",
            description = "Branch name to delete"
          ),
          force = list(
            type = "boolean",
            description = "Force delete even if not merged (-D flag)",
            default = FALSE
          ),
          path = list(
            type = "string",
            description = "Repository path (defaults to project directory)"
          )
        ),
        required = list("name")
      )
    ),
    list(
      name = "rstudio_git_merge",
      description = "Merge a branch into the current branch.",
      inputSchema = list(
        type = "object",
        properties = list(
          branch = list(
            type = "string",
            description = "Branch to merge into current branch"
          ),
          no_ff = list(
            type = "boolean",
            description = "Create merge commit even for fast-forward",
            default = FALSE
          ),
          message = list(
            type = "string",
            description = "Merge commit message"
          ),
          path = list(
            type = "string",
            description = "Repository path (defaults to project directory)"
          )
        ),
        required = list("branch")
      )
    ),
    list(
      name = "rstudio_git_stash",
      description = "Stash changes. Actions: push (save), pop (restore and remove), apply (restore), list (show stashes), drop (remove).",
      inputSchema = list(
        type = "object",
        properties = list(
          action = list(
            type = "string",
            description = "Stash action",
            enum = list("push", "pop", "apply", "list", "drop"),
            default = "push"
          ),
          message = list(
            type = "string",
            description = "Stash message (for push action)"
          ),
          index = list(
            type = "integer",
            description = "Stash index (for pop, apply, drop actions)"
          ),
          path = list(
            type = "string",
            description = "Repository path (defaults to project directory)"
          )
        ),
        required = list()
      )
    ),
    list(
      name = "rstudio_git_reset",
      description = "Reset HEAD to a commit. Modes: soft (keep changes staged), mixed (unstage changes), hard (discard changes).",
      inputSchema = list(
        type = "object",
        properties = list(
          target = list(
            type = "string",
            description = "Commit, file, or ref to reset to"
          ),
          mode = list(
            type = "string",
            description = "Reset mode",
            enum = list("soft", "mixed", "hard"),
            default = "mixed"
          ),
          path = list(
            type = "string",
            description = "Repository path (defaults to project directory)"
          )
        ),
        required = list()
      )
    ),
    list(
      name = "rstudio_git_fetch",
      description = "Fetch changes from remote without merging.",
      inputSchema = list(
        type = "object",
        properties = list(
          remote = list(
            type = "string",
            description = "Remote name (default: origin)",
            default = "origin"
          ),
          prune = list(
            type = "boolean",
            description = "Prune deleted remote branches",
            default = FALSE
          ),
          all = list(
            type = "boolean",
            description = "Fetch all remotes",
            default = FALSE
          ),
          path = list(
            type = "string",
            description = "Repository path (defaults to project directory)"
          )
        ),
        required = list()
      )
    ),
    list(
      name = "rstudio_git_remote",
      description = "Manage remotes. Actions: list, add, remove, get-url.",
      inputSchema = list(
        type = "object",
        properties = list(
          action = list(
            type = "string",
            description = "Remote action",
            enum = list("list", "add", "remove", "get-url"),
            default = "list"
          ),
          name = list(
            type = "string",
            description = "Remote name (for add, remove, get-url)"
          ),
          url = list(
            type = "string",
            description = "Remote URL (for add action)"
          ),
          path = list(
            type = "string",
            description = "Repository path (defaults to project directory)"
          )
        ),
        required = list()
      )
    ),

    # Clipboard Tools
    list(
      name = "rstudio_get_clipboard",
      description = "Get current clipboard contents.",
      inputSchema = list(
        type = "object",
        properties = list(),
        required = list()
      )
    ),
    list(
      name = "rstudio_set_clipboard",
      description = "Copy content to clipboard.",
      inputSchema = list(
        type = "object",
        properties = list(
          content = list(
            type = "string",
            description = "Content to copy to clipboard"
          )
        ),
        required = list("content")
      )
    ),

    # Plot Tools
    list(
      name = "rstudio_get_plot",
      description = "Get the current plot as a base64 encoded image.",
      inputSchema = list(
        type = "object",
        properties = list(
          format = list(
            type = "string",
            description = "Image format: png, jpeg, or svg (default: png)",
            enum = list("png", "jpeg", "svg"),
            default = "png"
          ),
          width = list(
            type = "integer",
            description = "Width in pixels (default: 800)",
            default = 800
          ),
          height = list(
            type = "integer",
            description = "Height in pixels (default: 600)",
            default = 600
          )
        ),
        required = list()
      )
    ),

    # Console History
    list(
      name = "rstudio_get_console_history",
      description = "Get recent console command history.",
      inputSchema = list(
        type = "object",
        properties = list(
          n = list(
            type = "integer",
            description = "Number of recent commands to retrieve (default: 50)",
            default = 50
          ),
          pattern = list(
            type = "string",
            description = "Pattern to filter commands (optional)"
          )
        ),
        required = list()
      )
    ),
    list(
      name = "rstudio_replay_last_command",
      description = "Replay last command(s) from history with full output capture. Useful for debugging when you need to see error details.",
      inputSchema = list(
        type = "object",
        properties = list(
          n = list(
            type = "integer",
            description = "Number of commands to replay (default: 1)",
            default = 1
          ),
          skip_pattern = list(
            type = "string",
            description = "Regex pattern of commands to skip (e.g., '^library|^rm\\\\(')"
          )
        ),
        required = list()
      )
    ),

    # Snippet/Template Tools
    list(
      name = "rstudio_insert_snippet",
      description = "Insert a code snippet/template at the cursor position.",
      inputSchema = list(
        type = "object",
        properties = list(
          snippet_type = list(
            type = "string",
            description = "Type of snippet: function_def, roxygen_header, test_that, shiny_module, tryCatch_block, ggplot_template, pipe_chain",
            enum = list("function_def", "roxygen_header", "test_that", "shiny_module", "tryCatch_block", "ggplot_template", "pipe_chain")
          ),
          params = list(
            type = "object",
            description = "Parameters for the snippet (e.g., {name: 'myFunc', args: 'x, y'} for function_def)"
          )
        ),
        required = list("snippet_type")
      )
    ),

    # Debugging Tools
    list(
      name = "rstudio_set_breakpoint",
      description = "Navigate to a file location for setting a breakpoint.",
      inputSchema = list(
        type = "object",
        properties = list(
          file = list(
            type = "string",
            description = "Path to the R file"
          ),
          line = list(
            type = "integer",
            description = "Line number for the breakpoint"
          )
        ),
        required = list("file", "line")
      )
    ),
    list(
      name = "rstudio_debug_function",
      description = "Enable debug mode for a function (step through execution).",
      inputSchema = list(
        type = "object",
        properties = list(
          function_name = list(
            type = "string",
            description = "Name of the function to debug"
          )
        ),
        required = list("function_name")
      )
    ),
    list(
      name = "rstudio_undebug_function",
      description = "Disable debug mode for a function.",
      inputSchema = list(
        type = "object",
        properties = list(
          function_name = list(
            type = "string",
            description = "Name of the function to undebug"
          )
        ),
        required = list("function_name")
      )
    ),
    list(
      name = "rstudio_list_debugged",
      description = "List all functions currently in debug mode.",
      inputSchema = list(
        type = "object",
        properties = list(),
        required = list()
      )
    ),

    # Connection/Database Tools
    list(
      name = "rstudio_list_connections",
      description = "List active database connections in the environment.",
      inputSchema = list(
        type = "object",
        properties = list(),
        required = list()
      )
    ),
    list(
      name = "rstudio_execute_sql",
      description = "Execute a SQL query on a database connection.",
      inputSchema = list(
        type = "object",
        properties = list(
          connection_name = list(
            type = "string",
            description = "Name of the connection object in the environment"
          ),
          query = list(
            type = "string",
            description = "SQL query to execute"
          ),
          fetch_results = list(
            type = "boolean",
            description = "Fetch results (for SELECT queries, default: TRUE)",
            default = TRUE
          ),
          n_max = list(
            type = "integer",
            description = "Maximum rows to return (default: 1000)",
            default = 1000
          )
        ),
        required = list("connection_name", "query")
      )
    ),
    list(
      name = "rstudio_list_tables",
      description = "List tables in a database connection.",
      inputSchema = list(
        type = "object",
        properties = list(
          connection_name = list(
            type = "string",
            description = "Name of the connection object in the environment"
          )
        ),
        required = list("connection_name")
      )
    ),

    # Environment Snapshot Tools
    list(
      name = "rstudio_save_environment",
      description = "Save the current R environment to a file.",
      inputSchema = list(
        type = "object",
        properties = list(
          path = list(
            type = "string",
            description = "Path to save the snapshot (.RData file)"
          ),
          objects = list(
            type = "array",
            items = list(type = "string"),
            description = "Specific objects to save (NULL for all)"
          )
        ),
        required = list("path")
      )
    ),
    list(
      name = "rstudio_load_environment",
      description = "Load an environment snapshot from a file.",
      inputSchema = list(
        type = "object",
        properties = list(
          path = list(
            type = "string",
            description = "Path to the snapshot file"
          )
        ),
        required = list("path")
      )
    ),
    list(
      name = "rstudio_compare_environment",
      description = "Compare current environment with a saved snapshot.",
      inputSchema = list(
        type = "object",
        properties = list(
          path = list(
            type = "string",
            description = "Path to the snapshot file to compare"
          )
        ),
        required = list("path")
      )
    )
  )
}

#' Get tool function registry
#'
#' @return Named list mapping tool names to their implementation functions
#' @keywords internal
get_tool_registry <- function() {
  list(
    # Core operations
    rstudio_execute_code = tool_execute_code,
    rstudio_get_active_document = tool_get_active_document,
    rstudio_set_document_contents = tool_set_document_contents,
    rstudio_insert_text = tool_insert_text,
    rstudio_save_document = tool_save_document,
    rstudio_open_file = tool_open_file,
    rstudio_create_document = tool_create_document,
    rstudio_get_cursor_position = tool_get_cursor_position,
    rstudio_set_cursor_position = tool_set_cursor_position,
    rstudio_get_selection = tool_get_selection,
    rstudio_get_project_path = tool_get_project_path,
    rstudio_terminal_execute = tool_terminal_execute,
    rstudio_terminal_list = tool_terminal_list,
    rstudio_terminal_create = tool_terminal_create,
    rstudio_terminal_send = tool_terminal_send,
    rstudio_terminal_buffer = tool_terminal_buffer,
    rstudio_terminal_kill = tool_terminal_kill,
    rstudio_terminal_clear = tool_terminal_clear,
    rstudio_terminal_activate = tool_terminal_activate,
    rstudio_terminal_context = tool_terminal_context,
    rstudio_terminal_exit_code = tool_terminal_exit_code,
    rstudio_run_job = tool_run_job,
    rstudio_list_jobs = tool_list_jobs,
    rstudio_restart_session = tool_restart_session,
    rstudio_get_session_info = tool_get_session_info,

    # Source and packages
    rstudio_source_file = tool_source_file,
    rstudio_install_packages = tool_install_packages,
    rstudio_load_packages = tool_load_packages,

    # Working directory
    rstudio_get_working_directory = tool_get_working_directory,
    rstudio_set_working_directory = tool_set_working_directory,

    # Environment and objects
    rstudio_list_objects = tool_list_objects,
    rstudio_remove_objects = tool_remove_objects,
    rstudio_get_object_info = tool_get_object_info,

    # Help
    rstudio_show_help = tool_show_help,
    rstudio_search_help = tool_search_help,

    # Data operations
    rstudio_read_data = tool_read_data,
    rstudio_view_data = tool_view_data,
    rstudio_data_summary = tool_data_summary,

    # Diagnostics
    rstudio_get_last_error = tool_get_last_error,
    rstudio_get_warnings = tool_get_warnings,

    # Build tools
    rstudio_build_package = tool_build_package,
    rstudio_check_package = tool_check_package,
    rstudio_test_package = tool_test_package,
    rstudio_document_package = tool_document_package,
    rstudio_load_all = tool_load_all,

    # Quarto/RMarkdown
    rstudio_render_document = tool_render_document,

    # Plots
    rstudio_save_plot = tool_save_plot,

    # File browser
    rstudio_list_files = tool_list_files,
    rstudio_file_info = tool_file_info,
    rstudio_create_folder = tool_create_folder,
    rstudio_create_file = tool_create_file,
    rstudio_read_file = tool_read_file,
    rstudio_write_file = tool_write_file,
    rstudio_delete_file = tool_delete_file,
    rstudio_rename_file = tool_rename_file,
    rstudio_copy_file = tool_copy_file,
    rstudio_find_in_files = tool_find_in_files,
    rstudio_send_to_console = tool_send_to_console,

    # Git integration
    rstudio_git_status = tool_git_status,
    rstudio_git_diff = tool_git_diff,
    rstudio_git_log = tool_git_log,
    rstudio_git_branch = tool_git_branch,
    rstudio_git_add = tool_git_add,
    rstudio_git_commit = tool_git_commit,
    rstudio_git_push = tool_git_push,
    rstudio_git_pull = tool_git_pull,
    rstudio_git_checkout = tool_git_checkout,
    rstudio_git_create_branch = tool_git_create_branch,
    rstudio_git_delete_branch = tool_git_delete_branch,
    rstudio_git_merge = tool_git_merge,
    rstudio_git_stash = tool_git_stash,
    rstudio_git_reset = tool_git_reset,
    rstudio_git_fetch = tool_git_fetch,
    rstudio_git_remote = tool_git_remote,

    # Clipboard
    rstudio_get_clipboard = tool_get_clipboard,
    rstudio_set_clipboard = tool_set_clipboard,

    # Plot capture
    rstudio_get_plot = tool_get_plot,

    # Console history
    rstudio_get_console_history = tool_get_console_history,
    rstudio_replay_last_command = tool_replay_last_command,

    # Snippets
    rstudio_insert_snippet = tool_insert_snippet,

    # Debugging
    rstudio_set_breakpoint = tool_set_breakpoint,
    rstudio_debug_function = tool_debug_function,
    rstudio_undebug_function = tool_undebug_function,
    rstudio_list_debugged = tool_list_debugged,

    # Database/Connections
    rstudio_list_connections = tool_list_connections,
    rstudio_execute_sql = tool_execute_sql,
    rstudio_list_tables = tool_list_tables,

    # Environment snapshots
    rstudio_save_environment = tool_save_environment,
    rstudio_load_environment = tool_load_environment,
    rstudio_compare_environment = tool_compare_environment
  )
}
