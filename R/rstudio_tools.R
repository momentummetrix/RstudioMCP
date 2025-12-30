#' RStudio Tool Implementations
#'
#' Functions that wrap rstudioapi to provide MCP tool functionality.
#'
#' @name rstudio_tools
NULL

# -----------------------------------------------------------------------------
# Code Execution
# -----------------------------------------------------------------------------

#' Execute R code and capture output
#'
#' @param code R code to execute
#' @param echo Whether to echo the code
#' @param capture Whether to capture output (slower but returns results)
#'
#' @return Result with output, value, messages, and warnings
#' @keywords internal
tool_execute_code <- function(code, echo = TRUE, capture = TRUE) {

  validate_rstudio_available()


  if (!capture) {
    # Fast path: just send to console without capturing
    rstudioapi::sendToConsole(code, execute = TRUE, echo = echo)
    return(list(
      success = TRUE,
      message = "Code sent to console for execution"
    ))
  }

  # Capture output, messages, warnings, and errors
  output <- character(0)
  messages <- character(0)
  warnings_list <- character(0)
  error_msg <- NULL
  result_value <- NULL

  # Capture output
  output_con <- textConnection("output_text", "w", local = TRUE)

  tryCatch(
    {
      # Capture warnings and messages
      result_value <- withCallingHandlers(
        {
          sink(output_con)
          on.exit(sink(), add = TRUE)
          eval(parse(text = code), envir = .GlobalEnv)
        },
        message = function(m) {
          messages <<- c(messages, conditionMessage(m))
          invokeRestart("muffleMessage")
        },
        warning = function(w) {
          warnings_list <<- c(warnings_list, conditionMessage(w))
          invokeRestart("muffleWarning")
        }
      )
    },
    error = function(e) {
      error_msg <<- conditionMessage(e)
    },
    finally = {
      close(output_con)
    }
  )

  # Get captured output
  output <- if (exists("output_text")) output_text else character(0)

  # Format result value for return
  result_str <- NULL
  if (!is.null(result_value) && is.null(error_msg)) {
    result_str <- tryCatch(
      {
        utils::capture.output(print(result_value))
      },
      error = function(e) {
        paste("<", class(result_value)[1], ">")
      }
    )
  }

  # Also send to console for visibility
  if (echo) {
    rstudioapi::sendToConsole(code, execute = FALSE, echo = TRUE)
  }

  return(list(
    success = is.null(error_msg),
    output = output,
    result = result_str,
    messages = messages,
    warnings = warnings_list,
    error = error_msg
  ))
}

# -----------------------------------------------------------------------------
# Document Operations
# -----------------------------------------------------------------------------

#' Get active document content
#'
#' @return Document context including content, path, and selection
#' @keywords internal
tool_get_active_document <- function() {
  validate_rstudio_available()

  ctx <- rstudioapi::getActiveDocumentContext()

  return(list(
    id = ctx$id,
    path = ctx$path,
    contents = paste(ctx$contents, collapse = "\n"),
    selection = lapply(ctx$selection, function(sel) {
      list(
        text = sel$text,
        range = list(
          start = list(row = sel$range$start[1], column = sel$range$start[2]),
          end = list(row = sel$range$end[1], column = sel$range$end[2])
        )
      )
    })
  ))
}

#' Set document contents
#'
#' @param text New content
#' @param id Document ID (optional)
#'
#' @return Success status
#' @keywords internal
tool_set_document_contents <- function(text, id = NULL) {
  validate_rstudio_available()

  if (is.null(id)) {
    ctx <- rstudioapi::getActiveDocumentContext()
    id <- ctx$id
  }

  rstudioapi::setDocumentContents(text, id = id)

  return(list(
    success = TRUE,
    message = "Document contents updated"
  ))
}

#' Insert text at position
#'
#' @param text Text to insert
#' @param line Line number (optional)
#' @param column Column number (optional)
#'
#' @return Success status
#' @keywords internal
tool_insert_text <- function(text, line = NULL, column = NULL) {
  validate_rstudio_available()

  if (!is.null(line) && !is.null(column)) {
    location <- rstudioapi::document_position(line, column)
    rstudioapi::insertText(location, text)
  } else {
    rstudioapi::insertText(text)
  }

  return(list(
    success = TRUE,
    message = "Text inserted"
  ))
}

#' Save document
#'
#' @param id Document ID (optional)
#'
#' @return Success status
#' @keywords internal
tool_save_document <- function(id = NULL) {
  validate_rstudio_available()

  rstudioapi::documentSave(id = id)

  return(list(
    success = TRUE,
    message = "Document saved"
  ))
}

# -----------------------------------------------------------------------------
# File Operations
# -----------------------------------------------------------------------------

#' Open file in editor
#'
#' @param path File path
#' @param line Line number (optional)
#' @param column Column number (optional)
#'
#' @return Success status
#' @keywords internal
tool_open_file <- function(path, line = NULL, column = NULL) {
  validate_rstudio_available()
  validate_path(path)

  if (!fs::file_exists(path)) {
    rlang::abort(paste("File does not exist:", path))
  }

  line <- line %||% 1
  column <- column %||% 1

  rstudioapi::navigateToFile(path, line = line, column = column)

  return(list(
    success = TRUE,
    message = paste("Opened:", path)
  ))
}

#' Create new document
#'
#' @param text Initial content
#' @param type Document type
#'
#' @return Success status with document ID
#' @keywords internal
tool_create_document <- function(text = "", type = "r") {
  validate_rstudio_available()

  id <- rstudioapi::documentNew(text = text, type = type)

  return(list(
    success = TRUE,
    document_id = id,
    message = paste("Created new", type, "document")
  ))
}

# -----------------------------------------------------------------------------
# Navigation
# -----------------------------------------------------------------------------

#' Get cursor position
#'
#' @return Cursor position info
#' @keywords internal
tool_get_cursor_position <- function() {
  validate_rstudio_available()

  ctx <- rstudioapi::getActiveDocumentContext()

  if (length(ctx$selection) == 0) {
    return(list(
      line = 1,
      column = 1
    ))
  }

  pos <- ctx$selection[[1]]$range$start

  return(list(
    line = pos[1],
    column = pos[2]
  ))
}

#' Set cursor position
#'
#' @param line Line number
#' @param column Column number
#'
#' @return Success status
#' @keywords internal
tool_set_cursor_position <- function(line, column) {
  validate_rstudio_available()

  position <- rstudioapi::document_position(line, column)
  rstudioapi::setCursorPosition(position)

  return(list(
    success = TRUE,
    message = paste("Cursor moved to line", line, "column", column)
  ))
}

#' Get selected text
#'
#' @return Selection info
#' @keywords internal
tool_get_selection <- function() {
  validate_rstudio_available()

  ctx <- rstudioapi::getActiveDocumentContext()

  selections <- lapply(ctx$selection, function(sel) {
    list(
      text = sel$text,
      range = list(
        start = list(row = sel$range$start[1], column = sel$range$start[2]),
        end = list(row = sel$range$end[1], column = sel$range$end[2])
      )
    )
  })

  return(list(
    selections = selections,
    primary_text = if (length(ctx$selection) > 0) ctx$selection[[1]]$text else ""
  ))
}

# -----------------------------------------------------------------------------
# Project Operations
# -----------------------------------------------------------------------------

#' Get project path
#'
#' @return Project path or NULL
#' @keywords internal
tool_get_project_path <- function() {
  validate_rstudio_available()

  project <- rstudioapi::getActiveProject()

  return(list(
    path = project,
    has_project = !is.null(project)
  ))
}

# -----------------------------------------------------------------------------
# Terminal Operations
# -----------------------------------------------------------------------------

#' Execute terminal command
#'
#' @param command Command to execute
#' @param show Whether to show terminal
#'
#' @return Execution info
#' @keywords internal
tool_terminal_execute <- function(command, show = TRUE) {
  validate_rstudio_available()

  # Create terminal if needed and execute
  result <- rstudioapi::terminalExecute(command, show = show)

  return(list(
    success = TRUE,
    terminal_id = result,
    message = paste("Executing command:", command)
  ))
}

#' List terminals
#'
#' @return List of terminal info
#' @keywords internal
tool_terminal_list <- function() {
  validate_rstudio_available()

  terminals <- rstudioapi::terminalList()

  terminal_info <- lapply(terminals, function(id) {
    list(
      id = id,
      running = rstudioapi::terminalRunning(id),
      busy = rstudioapi::terminalBusy(id)
    )
  })

  return(list(
    terminals = terminal_info,
    count = length(terminals)
  ))
}

#' Create a new terminal
#'
#' @param show If TRUE, bring terminal to front
#'
#' @return Terminal ID
#' @keywords internal
tool_terminal_create <- function(show = TRUE) {
  validate_rstudio_available()

  terminal_id <- rstudioapi::terminalCreate(show = show)

  return(list(
    success = TRUE,
    terminal_id = terminal_id,
    message = "Terminal created"
  ))
}

#' Send text to terminal (without executing)
#'
#' @param id Terminal ID
#' @param text Text to send
#'
#' @return Success status
#' @keywords internal
tool_terminal_send <- function(id, text) {
  validate_rstudio_available()

  rstudioapi::terminalSend(id, text)

  return(list(
    success = TRUE,
    terminal_id = id,
    text_sent = text
  ))
}

#' Get terminal output buffer
#'
#' @param id Terminal ID
#'
#' @return Terminal buffer contents
#' @keywords internal
tool_terminal_buffer <- function(id) {
  validate_rstudio_available()

  buffer <- rstudioapi::terminalBuffer(id)

  return(list(
    success = TRUE,
    terminal_id = id,
    buffer = paste(buffer, collapse = "\n"),
    lines = length(buffer)
  ))
}

#' Kill a terminal
#'
#' @param id Terminal ID
#'
#' @return Success status
#' @keywords internal
tool_terminal_kill <- function(id) {
  validate_rstudio_available()

  rstudioapi::terminalKill(id)

  return(list(
    success = TRUE,
    terminal_id = id,
    message = "Terminal killed"
  ))
}

#' Clear terminal
#'
#' @param id Terminal ID
#'
#' @return Success status
#' @keywords internal
tool_terminal_clear <- function(id) {
  validate_rstudio_available()

  rstudioapi::terminalClear(id)

  return(list(
    success = TRUE,
    terminal_id = id,
    message = "Terminal cleared"
  ))
}

#' Activate (bring to front) a terminal
#'
#' @param id Terminal ID
#'
#' @return Success status
#' @keywords internal
tool_terminal_activate <- function(id) {
  validate_rstudio_available()

  rstudioapi::terminalActivate(id)

  return(list(
    success = TRUE,
    terminal_id = id,
    message = "Terminal activated"
  ))
}

#' Get terminal context (working directory, etc.)
#'
#' @param id Terminal ID
#'
#' @return Terminal context info
#' @keywords internal
tool_terminal_context <- function(id) {
  validate_rstudio_available()

  context <- rstudioapi::terminalContext(id)

  return(list(
    success = TRUE,
    terminal_id = id,
    handle = context$handle,
    caption = context$caption,
    title = context$title,
    working_directory = context$workingDirectory,
    shell = context$shell,
    running = context$running,
    busy = context$busy,
    exit_code = context$exitCode
  ))
}

#' Get terminal exit code
#'
#' @param id Terminal ID
#'
#' @return Exit code
#' @keywords internal
tool_terminal_exit_code <- function(id) {
  validate_rstudio_available()

  exit_code <- rstudioapi::terminalExitCode(id)

  return(list(
    success = TRUE,
    terminal_id = id,
    exit_code = exit_code
  ))
}

# -----------------------------------------------------------------------------
# Job Operations
# -----------------------------------------------------------------------------

#' Run script as job
#'
#' @param path Script path
#' @param name Job name
#' @param working_dir Working directory
#'
#' @return Job info
#' @keywords internal
tool_run_job <- function(path, name = NULL, working_dir = NULL) {
  validate_rstudio_available()
  validate_path(path)

  if (!fs::file_exists(path)) {
    rlang::abort(paste("Script does not exist:", path))
  }

  name <- name %||% basename(path)
  working_dir <- working_dir %||% dirname(path)

  job_id <- rstudioapi::jobRunScript(
    path = path,
    name = name,
    workingDir = working_dir
  )

  return(list(
    success = TRUE,
    job_id = job_id,
    message = paste("Job started:", name)
  ))
}

#' List jobs
#'
#' @return List of jobs
#' @keywords internal
tool_list_jobs <- function() {
  validate_rstudio_available()

  jobs <- rstudioapi::jobList()

  return(list(
    jobs = jobs,
    count = length(jobs)
  ))
}

# -----------------------------------------------------------------------------
# Session Operations
# -----------------------------------------------------------------------------

#' Restart R session
#'
#' @return Success message (returned before restart)
#' @keywords internal
tool_restart_session <- function() {
  validate_rstudio_available()

  # Note: This will actually restart the session
  rstudioapi::restartSession()

  return(list(
    success = TRUE,
    message = "R session restart initiated"
  ))
}

#' Get session info
#'
#' @return Session and version info
#' @keywords internal
tool_get_session_info <- function() {
  validate_rstudio_available()

  rstudio_info <- rstudioapi::versionInfo()

  return(list(
    rstudio = list(
      version = as.character(rstudio_info$version),
      mode = rstudio_info$mode
    ),
    r_version = paste(R.version$major, R.version$minor, sep = "."),
    platform = R.version$platform,
    working_directory = getwd()
  ))
}

# -----------------------------------------------------------------------------
# Source and Package Operations
# -----------------------------------------------------------------------------

#' Source an R script
#'
#' @param path Path to R script
#' @param echo Echo code to console
#' @param local Source in local environment
#'
#' @return Success status
#' @keywords internal
tool_source_file <- function(path, echo = TRUE, local = FALSE) {
  validate_rstudio_available()
  validate_path(path)

  if (!fs::file_exists(path)) {
    rlang::abort(paste("File does not exist:", path))
  }

  source(path, echo = echo, local = local)

  return(list(
    success = TRUE,
    message = paste("Sourced:", path)
  ))
}

#' Install R packages
#'
#' @param packages Package names
#' @param repos Repository URL
#'
#' @return Success status
#' @keywords internal
tool_install_packages <- function(packages, repos = "https://cloud.r-project.org") {
  validate_rstudio_available()

  utils::install.packages(packages, repos = repos)

  return(list(
    success = TRUE,
    packages = packages,
    message = paste("Installed:", paste(packages, collapse = ", "))
  ))
}

#' Load R packages
#'
#' @param packages Package names to load
#'
#' @return Success status with load results
#' @keywords internal
tool_load_packages <- function(packages) {
  validate_rstudio_available()

  results <- lapply(packages, function(pkg) {
    tryCatch(
      {
        library(pkg, character.only = TRUE)
        list(package = pkg, loaded = TRUE, error = NULL)
      },
      error = function(e) {
        list(package = pkg, loaded = FALSE, error = e$message)
      }
    )
  })

  return(list(
    success = all(vapply(results, function(x) x$loaded, logical(1))),
    results = results
  ))
}

# -----------------------------------------------------------------------------
# Working Directory
# -----------------------------------------------------------------------------

#' Get working directory
#'
#' @return Current working directory
#' @keywords internal
tool_get_working_directory <- function() {
  project_path <- rstudioapi::getActiveProject()
  return(list(
    working_directory = getwd(),
    project_path = project_path,
    has_project = !is.null(project_path)
  ))
}

#' Set working directory
#'
#' @param path New working directory. Use "project" to switch to project root.
#'
#' @return Success status
#' @keywords internal
tool_set_working_directory <- function(path) {
  # Handle special "project" keyword to switch to project directory
 if (identical(path, "project") || identical(path, "proj")) {
    project_path <- rstudioapi::getActiveProject()
    if (is.null(project_path)) {
      rlang::abort("No active RStudio project")
    }
    path <- project_path
  }

  validate_path(path)

  if (!fs::dir_exists(path)) {
    rlang::abort(paste("Directory does not exist:", path))
  }

  old_wd <- getwd()
  setwd(path)

  return(list(
    success = TRUE,
    previous_directory = old_wd,
    current_directory = getwd(),
    message = paste("Working directory changed to:", path)
  ))
}

# -----------------------------------------------------------------------------
# Environment and Objects
# -----------------------------------------------------------------------------

#' List objects in environment
#'
#' @param pattern Regex pattern to filter
#' @param all_names Include hidden objects
#'
#' @return List of objects
#' @keywords internal
tool_list_objects <- function(pattern = NULL, all_names = FALSE) {
  # Handle JSON null/empty string conversion
  if (is.null(pattern) || identical(pattern, "") || identical(pattern, "null")) {
    pattern <- NULL
  }
  objects <- ls(envir = .GlobalEnv, pattern = pattern, all.names = all_names)

  object_info <- lapply(objects, function(name) {
    obj <- get(name, envir = .GlobalEnv)
    list(
      name = name,
      class = class(obj)[1],
      size = format(object.size(obj), units = "auto")
    )
  })

  return(list(
    objects = object_info,
    count = length(objects)
  ))
}

#' Remove objects from environment
#'
#' @param objects Object names to remove
#' @param all Remove all objects
#'
#' @return Success status
#' @keywords internal
tool_remove_objects <- function(objects = NULL, all = FALSE) {
  if (all) {
    rm(list = ls(envir = .GlobalEnv), envir = .GlobalEnv)
    return(list(
      success = TRUE,
      message = "All objects removed from global environment"
    ))
  }

  if (is.null(objects) || length(objects) == 0) {
    return(list(
      success = FALSE,
      message = "No objects specified to remove"
    ))
  }

  existing <- objects[objects %in% ls(envir = .GlobalEnv)]
  rm(list = existing, envir = .GlobalEnv)

  return(list(
    success = TRUE,
    removed = existing,
    message = paste("Removed:", paste(existing, collapse = ", "))
  ))
}

#' Get object info
#'
#' @param name Object name
#'
#' @return Object information
#' @keywords internal
tool_get_object_info <- function(name) {
  if (!exists(name, envir = .GlobalEnv)) {
    rlang::abort(paste("Object does not exist:", name))
  }

  obj <- get(name, envir = .GlobalEnv)

  info <- list(
    name = name,
    class = class(obj),
    typeof = typeof(obj),
    length = length(obj),
    size = format(object.size(obj), units = "auto")
  )

  # Add dimensions if applicable
  if (!is.null(dim(obj))) {
    info$dimensions <- dim(obj)
    info$nrow <- nrow(obj)
    info$ncol <- ncol(obj)
  }

  # Add names if applicable
  if (!is.null(names(obj))) {
    info$names <- head(names(obj), 20)  # Limit to first 20
  }

  # For data frames, add column info
  if (is.data.frame(obj)) {
    info$columns <- lapply(names(obj), function(col) {
      list(name = col, class = class(obj[[col]])[1])
    })
  }

  return(info)
}

# -----------------------------------------------------------------------------
# Help and Documentation
# -----------------------------------------------------------------------------

#' Show help for topic
#'
#' @param topic Help topic
#' @param package Package name
#'
#' @return Success status
#' @keywords internal
tool_show_help <- function(topic, package = NULL) {
  validate_rstudio_available()

  if (!is.null(package)) {
    utils::help(topic, package = (package))
  } else {
    utils::help(topic)
  }

  return(list(
    success = TRUE,
    message = paste("Showing help for:", topic)
  ))
}

#' Search help
#'
#' @param pattern Search pattern
#'
#' @return Search results
#' @keywords internal
tool_search_help <- function(pattern) {
  results <- utils::help.search(pattern)

  matches <- if (length(results$matches) > 0) {
    lapply(seq_len(min(20, nrow(results$matches))), function(i) {
      list(
        topic = results$matches[i, "Topic"],
        package = results$matches[i, "Package"],
        title = results$matches[i, "Title"]
      )
    })
  } else {
    list()
  }

  return(list(
    pattern = pattern,
    matches = matches,
    count = nrow(results$matches)
  ))
}

# -----------------------------------------------------------------------------
# Data Operations
# -----------------------------------------------------------------------------

#' Read data from file
#'
#' @param path File path
#' @param assign_to Variable name to assign to
#'
#' @return Success status
#' @keywords internal
tool_read_data <- function(path, assign_to) {
  validate_path(path)

  if (!fs::file_exists(path)) {
    rlang::abort(paste("File does not exist:", path))
  }

  ext <- tolower(tools::file_ext(path))

  data <- switch(ext,
    "csv" = utils::read.csv(path),
    "tsv" = utils::read.delim(path),
    "rds" = readRDS(path),
    "rdata" = ,
    "rda" = {
      env <- new.env()
      load(path, envir = env)
      as.list(env)[[1]]
    },
    "xlsx" = ,
    "xls" = {
      if (!requireNamespace("readxl", quietly = TRUE)) {
        rlang::abort("Package 'readxl' required for Excel files")
      }
      readxl::read_excel(path)
    },
    "json" = jsonlite::fromJSON(path),
    rlang::abort(paste("Unsupported file format:", ext))
  )

  assign(assign_to, data, envir = .GlobalEnv)

  return(list(
    success = TRUE,
    variable = assign_to,
    class = class(data)[1],
    dimensions = if (!is.null(dim(data))) dim(data) else length(data),
    message = paste("Data loaded into:", assign_to)
  ))
}

#' View data in RStudio viewer
#'
#' @param name Data frame name
#'
#' @return Success status
#' @keywords internal
tool_view_data <- function(name) {
  validate_rstudio_available()

  if (!exists(name, envir = .GlobalEnv)) {
    rlang::abort(paste("Object does not exist:", name))
  }

  obj <- get(name, envir = .GlobalEnv)

  if (!is.data.frame(obj) && !is.matrix(obj)) {
    rlang::abort("Object must be a data frame or matrix")
  }

  View(obj, title = name)

  return(list(
    success = TRUE,
    message = paste("Viewing:", name)
  ))
}

#' Get data summary
#'
#' @param name Data frame name
#' @param n_rows Number of rows to preview
#'
#' @return Data summary
#' @keywords internal
tool_data_summary <- function(name, n_rows = 6) {
  if (!exists(name, envir = .GlobalEnv)) {
    rlang::abort(paste("Object does not exist:", name))
  }

  obj <- get(name, envir = .GlobalEnv)

  if (!is.data.frame(obj)) {
    rlang::abort("Object must be a data frame")
  }

  summary_info <- list(
    name = name,
    dimensions = list(rows = nrow(obj), cols = ncol(obj)),
    columns = lapply(names(obj), function(col) {
      list(
        name = col,
        class = class(obj[[col]])[1],
        n_missing = sum(is.na(obj[[col]])),
        n_unique = length(unique(obj[[col]]))
      )
    }),
    head = utils::capture.output(print(utils::head(obj, n_rows)))
  )

  return(summary_info)
}

# -----------------------------------------------------------------------------
# Diagnostics and Errors
# -----------------------------------------------------------------------------

#' Get last error
#'
#' @return Last error info
#' @keywords internal
tool_get_last_error <- function() {
  last_error <- geterrmessage()
  traceback_info <- utils::capture.output(traceback())

 # Get the last error condition if available
  last_condition <- tryCatch(
    {
      cond <- .Last.value
      if (inherits(cond, "error")) {
        list(
          class = class(cond),
          call = if (!is.null(cond$call)) deparse(cond$call) else NULL
        )
      } else {
        NULL
      }
    },
    error = function(e) NULL
  )

  # Try to get more context from rlang if available
  rlang_trace <- NULL
  if (requireNamespace("rlang", quietly = TRUE)) {
    tryCatch(
      {
        trace <- rlang::last_trace()
        if (!is.null(trace)) {
          rlang_trace <- utils::capture.output(print(trace))
        }
      },
      error = function(e) NULL
    )
  }

  return(list(
    message = if (nchar(last_error) > 0) last_error else "No recent error",
    traceback = if (length(traceback_info) > 0 && traceback_info[1] != "No traceback available") traceback_info else NULL,
    rlang_trace = rlang_trace,
    condition = last_condition,
    has_error = nchar(last_error) > 0
  ))
}

#' Get warnings
#'
#' @return Recent warnings
#' @keywords internal
tool_get_warnings <- function() {
  warns <- warnings()

  if (length(warns) == 0) {
    return(list(
      warnings = list(),
      count = 0
    ))
  }

  warning_list <- lapply(seq_along(warns), function(i) {
    list(
      message = names(warns)[i],
      call = deparse(warns[[i]])
    )
  })

  return(list(
    warnings = warning_list,
    count = length(warns)
  ))
}

# -----------------------------------------------------------------------------
# Build Tools
# -----------------------------------------------------------------------------

#' Build package
#'
#' @param path Package path
#'
#' @return Build result
#' @keywords internal
tool_build_package <- function(path = NULL) {
  validate_rstudio_available()

  path <- path %||% rstudioapi::getActiveProject()

  if (is.null(path)) {
    rlang::abort("No package path specified and no active project")
  }

  if (!requireNamespace("devtools", quietly = TRUE)) {
    rlang::abort("Package 'devtools' is required")
  }

  result <- devtools::build(path)

  return(list(
    success = TRUE,
    output = result,
    message = "Package built successfully"
  ))
}

#' Check package
#'
#' @param path Package path
#'
#' @return Check results
#' @keywords internal
tool_check_package <- function(path = NULL) {
  validate_rstudio_available()

  path <- path %||% rstudioapi::getActiveProject()

  if (is.null(path)) {
    rlang::abort("No package path specified and no active project")
  }

  if (!requireNamespace("devtools", quietly = TRUE)) {
    rlang::abort("Package 'devtools' is required")
  }

  result <- devtools::check(path)

  return(list(
    success = length(result$errors) == 0,
    errors = result$errors,
    warnings = result$warnings,
    notes = result$notes
  ))
}

#' Test package
#'
#' @param path Package path
#'
#' @return Test results
#' @keywords internal
tool_test_package <- function(path = NULL) {
  validate_rstudio_available()

  path <- path %||% rstudioapi::getActiveProject()

  if (is.null(path)) {
    rlang::abort("No package path specified and no active project")
  }

  if (!requireNamespace("devtools", quietly = TRUE)) {
    rlang::abort("Package 'devtools' is required")
  }

  result <- devtools::test(path)

  return(list(
    success = TRUE,
    message = "Tests completed"
  ))
}

#' Document package
#'
#' @param path Package path
#'
#' @return Documentation result
#' @keywords internal
tool_document_package <- function(path = NULL) {
  validate_rstudio_available()

  path <- path %||% rstudioapi::getActiveProject()

  if (is.null(path)) {
    rlang::abort("No package path specified and no active project")
  }

  if (!requireNamespace("devtools", quietly = TRUE)) {
    rlang::abort("Package 'devtools' is required")
  }

  devtools::document(path)

  return(list(
    success = TRUE,
    message = "Documentation generated"
  ))
}

#' Load all package code
#'
#' @param path Package path
#'
#' @return Load result
#' @keywords internal
tool_load_all <- function(path = NULL) {
  validate_rstudio_available()

  path <- path %||% rstudioapi::getActiveProject()

  if (is.null(path)) {
    rlang::abort("No package path specified and no active project")
  }

  if (!requireNamespace("devtools", quietly = TRUE)) {
    rlang::abort("Package 'devtools' is required")
  }

  devtools::load_all(path)

  return(list(
    success = TRUE,
    message = paste("Loaded package from:", path)
  ))
}

# -----------------------------------------------------------------------------
# Quarto/RMarkdown
# -----------------------------------------------------------------------------

#' Render document
#'
#' @param path Document path
#' @param output_format Output format
#'
#' @return Render result
#' @keywords internal
tool_render_document <- function(path, output_format = NULL) {
  validate_rstudio_available()
  validate_path(path)

  if (!fs::file_exists(path)) {
    rlang::abort(paste("File does not exist:", path))
  }

  ext <- tolower(tools::file_ext(path))

  if (ext == "qmd") {
    if (!requireNamespace("quarto", quietly = TRUE)) {
      rlang::abort("Package 'quarto' is required for .qmd files")
    }
    if (!is.null(output_format)) {
      quarto::quarto_render(path, output_format = output_format)
    } else {
      quarto::quarto_render(path)
    }
  } else if (ext %in% c("rmd", "rmarkdown")) {
    if (!requireNamespace("rmarkdown", quietly = TRUE)) {
      rlang::abort("Package 'rmarkdown' is required")
    }
    if (!is.null(output_format)) {
      rmarkdown::render(path, output_format = output_format)
    } else {
      rmarkdown::render(path)
    }
  } else {
    rlang::abort("File must be .qmd or .Rmd")
  }

  return(list(
    success = TRUE,
    message = paste("Rendered:", path)
  ))
}

# -----------------------------------------------------------------------------
# Plots
# -----------------------------------------------------------------------------

#' Save current plot
#'
#' @param path Output path
#' @param width Width in inches
#' @param height Height in inches
#' @param dpi Resolution
#'
#' @return Save result
#' @keywords internal
tool_save_plot <- function(path, width = 7, height = 7, dpi = 300) {
  validate_path(path)

  ext <- tolower(tools::file_ext(path))

  if (ext == "pdf") {
    grDevices::dev.copy2pdf(file = path, width = width, height = height)
  } else if (ext %in% c("png", "jpg", "jpeg", "tiff", "bmp")) {
    ggplot2::ggsave(path, width = width, height = height, dpi = dpi)
  } else {
    rlang::abort(paste("Unsupported format:", ext))
  }

  return(list(
    success = TRUE,
    path = path,
    message = paste("Plot saved to:", path)
  ))
}

# -----------------------------------------------------------------------------
# File Browser Tools
# -----------------------------------------------------------------------------

#' List files in a directory
#'
#' @param path Directory path (defaults to working directory)
#' @param pattern Regex pattern to filter files
#' @param recursive Include subdirectories
#' @param full_names Return full paths
#'
#' @return List of files with metadata
#' @keywords internal
tool_list_files <- function(path = NULL, pattern = NULL, recursive = FALSE,
                            full_names = TRUE) {
  # Default to project path if available, otherwise working directory
  if (is.null(path) || identical(path, "") || identical(path, "null")) {
    project_path <- rstudioapi::getActiveProject()
    path <- if (!is.null(project_path)) project_path else getwd()
  }

  if (!fs::dir_exists(path)) {
    rlang::abort(paste("Directory does not exist:", path))
  }

  files <- list.files(
    path = path,
    pattern = pattern,
    recursive = recursive,
    full.names = full_names
  )

  # Get file info for each

  file_info <- lapply(files, function(f) {
    info <- fs::file_info(f)
    list(
      path = f,
      name = basename(f),
      type = if (fs::is_dir(f)) "directory" else "file",
      size = format(info$size, units = "auto"),
      modified = as.character(info$modification_time),
      extension = if (fs::is_file(f)) tools::file_ext(f) else NULL
    )
  })

  return(list(
    directory = path,
    files = file_info,
    count = length(files)
  ))
}

#' Get detailed file information
#'
#' @param path File path
#'
#' @return Detailed file information
#' @keywords internal
tool_file_info <- function(path) {
  validate_path(path)

  if (!fs::file_exists(path)) {
    rlang::abort(paste("File does not exist:", path))
  }

  info <- fs::file_info(path)

  result <- list(
    path = path,
    name = basename(path),
    type = if (fs::is_dir(path)) "directory" else "file",
    size_bytes = as.numeric(info$size),
    size = format(info$size, units = "auto"),
    created = as.character(info$birth_time),
    modified = as.character(info$modification_time),
    accessed = as.character(info$access_time),
    permissions = as.character(info$permissions)
  )

  if (fs::is_file(path)) {
    result$extension <- tools::file_ext(path)

    # For text files, get line count
    ext <- tolower(tools::file_ext(path))
    if (ext %in% c("r", "rmd", "qmd", "txt", "md", "csv", "json", "yaml", "yml")) {
      tryCatch(
        {
          lines <- readLines(path, warn = FALSE)
          result$line_count <- length(lines)
        },
        error = function(e) NULL
      )
    }
  }

  return(result)
}

#' Create a new folder
#'
#' @param path Folder path to create
#' @param recursive Create parent directories if needed
#'
#' @return Success status
#' @keywords internal
tool_create_folder <- function(path, recursive = TRUE) {
  validate_path(path)

  if (fs::dir_exists(path)) {
    return(list(
      success = TRUE,
      message = paste("Directory already exists:", path)
    ))
  }

  fs::dir_create(path, recurse = recursive)

  return(list(
    success = TRUE,
    path = path,
    message = paste("Created directory:", path)
  ))
}

#' Delete a file or folder
#'
#' @param path Path to delete
#' @param recursive For folders, delete contents recursively
#'
#' @return Success status
#' @keywords internal
tool_delete_file <- function(path, recursive = FALSE) {
  # Resolve path relative to project if not absolute
  if (!fs::is_absolute_path(path)) {
    project_path <- rstudioapi::getActiveProject()
    if (!is.null(project_path)) {
      path <- fs::path(project_path, path)
    } else {
      path <- fs::path(getwd(), path)
    }
  }

  if (!fs::file_exists(path) && !fs::dir_exists(path)) {
    rlang::abort(paste("Path does not exist:", path))
  }

  is_dir <- fs::is_dir(path)

  if (is_dir && !recursive) {
    # Check if directory is empty
    contents <- list.files(path, all.files = TRUE, no.. = TRUE)
    if (length(contents) > 0) {
      rlang::abort("Directory is not empty. Use recursive=TRUE to delete contents.")
    }
  }

  if (is_dir) {
    fs::dir_delete(path)
  } else {
    fs::file_delete(path)
  }

  return(list(
    success = TRUE,
    path = as.character(path),
    type = if (is_dir) "directory" else "file",
    message = paste("Deleted:", path)
  ))
}

#' Rename or move a file/folder
#'
#' @param from Source path
#' @param to Destination path
#'
#' @return Success status
#' @keywords internal
tool_rename_file <- function(from, to) {
  # Resolve paths relative to project if not absolute
  resolve_path <- function(p) {
    if (!fs::is_absolute_path(p)) {
      project_path <- rstudioapi::getActiveProject()
      if (!is.null(project_path)) {
        return(fs::path(project_path, p))
      } else {
        return(fs::path(getwd(), p))
      }
    }
    return(p)
  }

  from <- resolve_path(from)
  to <- resolve_path(to)

  if (!fs::file_exists(from) && !fs::dir_exists(from)) {
    rlang::abort(paste("Source path does not exist:", from))
  }

  if (fs::file_exists(to) || fs::dir_exists(to)) {
    rlang::abort(paste("Destination already exists:", to))
  }

  # Ensure parent directory exists
  parent_dir <- dirname(to)
  if (!fs::dir_exists(parent_dir)) {
    fs::dir_create(parent_dir, recurse = TRUE)
  }

  fs::file_move(from, to)

  return(list(
    success = TRUE,
    from = as.character(from),
    to = as.character(to),
    message = paste("Moved:", from, "->", to)
  ))
}

#' Copy a file or folder
#'
#' @param from Source path
#' @param to Destination path
#' @param overwrite Overwrite if destination exists
#'
#' @return Success status
#' @keywords internal
tool_copy_file <- function(from, to, overwrite = FALSE) {
  # Resolve paths relative to project if not absolute
  resolve_path <- function(p) {
    if (!fs::is_absolute_path(p)) {
      project_path <- rstudioapi::getActiveProject()
      if (!is.null(project_path)) {
        return(fs::path(project_path, p))
      } else {
        return(fs::path(getwd(), p))
      }
    }
    return(p)
  }

  from <- resolve_path(from)
  to <- resolve_path(to)

  if (!fs::file_exists(from) && !fs::dir_exists(from)) {
    rlang::abort(paste("Source path does not exist:", from))
  }

  if ((fs::file_exists(to) || fs::dir_exists(to)) && !overwrite) {
    rlang::abort(paste("Destination already exists:", to, "- use overwrite=TRUE"))
  }

  # Ensure parent directory exists
  parent_dir <- dirname(to)
  if (!fs::dir_exists(parent_dir)) {
    fs::dir_create(parent_dir, recurse = TRUE)
  }

  if (fs::is_dir(from)) {
    fs::dir_copy(from, to, overwrite = overwrite)
  } else {
    fs::file_copy(from, to, overwrite = overwrite)
  }

  return(list(
    success = TRUE,
    from = as.character(from),
    to = as.character(to),
    message = paste("Copied:", from, "->", to)
  ))
}

#' Find text in files across project
#'
#' @param pattern Regex pattern to search for
#' @param path Directory to search in (defaults to project)
#' @param file_pattern File name pattern (e.g., "\\.R$" for R files)
#' @param ignore_case Case insensitive search
#' @param max_results Maximum number of results to return
#'
#' @return List of matches with file, line number, and content
#' @keywords internal
tool_find_in_files <- function(pattern, path = NULL, file_pattern = NULL,
                                ignore_case = FALSE, max_results = 100) {
  # Default to project path
  if (is.null(path)) {
    path <- rstudioapi::getActiveProject() %||% getwd()
  }

  if (!fs::dir_exists(path)) {
    rlang::abort(paste("Directory does not exist:", path))
  }

  # Get all files
  all_files <- list.files(path, recursive = TRUE, full.names = TRUE)

  # Filter by file pattern if provided
  if (!is.null(file_pattern)) {
    all_files <- all_files[grepl(file_pattern, all_files)]
  }

  # Only search text files
  text_extensions <- c("r", "rmd", "qmd", "md", "txt", "csv", "json", "yaml",
                       "yml", "xml", "html", "css", "js", "sql", "sh", "py")
  all_files <- all_files[tolower(tools::file_ext(all_files)) %in% text_extensions]

  results <- list()
  result_count <- 0

  for (file in all_files) {
    if (result_count >= max_results) break

    tryCatch({
      lines <- readLines(file, warn = FALSE)
      matches <- grep(pattern, lines, ignore.case = ignore_case)

      for (line_num in matches) {
        if (result_count >= max_results) break

        result_count <- result_count + 1
        results[[result_count]] <- list(
          file = file,
          line = line_num,
          content = trimws(lines[line_num])
        )
      }
    }, error = function(e) NULL)
  }

  return(list(
    success = TRUE,
    pattern = pattern,
    path = path,
    matches = results,
    count = length(results),
    truncated = result_count >= max_results
  ))
}

#' Send code to console without executing
#'
#' @param code Code to send
#' @param execute Whether to execute (FALSE = just paste, TRUE = execute)
#' @param echo Whether to echo the code
#'
#' @return Success status
#' @keywords internal
tool_send_to_console <- function(code, execute = FALSE, echo = TRUE) {
  validate_rstudio_available()

  rstudioapi::sendToConsole(code, execute = execute, echo = echo)

  return(list(
    success = TRUE,
    code = code,
    executed = execute,
    message = if (execute) "Code executed in console" else "Code sent to console (not executed)"
  ))
}

#' Create a new file with optional template
#'
#' @param path File path to create
#' @param content Initial content (optional)
#' @param template Template type: 'qmd', 'rmd', 'r', 'test', 'shiny' (optional)
#' @param open Open file in RStudio after creation (default TRUE)
#' @param overwrite Overwrite if file exists (default FALSE)
#'
#' @return Success status
#' @keywords internal
tool_create_file <- function(path, content = NULL, template = NULL,
                              open = TRUE, overwrite = FALSE) {
  validate_rstudio_available()

  # Resolve path relative to project if not absolute
  if (!fs::is_absolute_path(path)) {
    project_path <- rstudioapi::getActiveProject()
    if (!is.null(project_path)) {
      path <- fs::path(project_path, path)
    } else {
      path <- fs::path(getwd(), path)
    }
  }

  # Check if file exists
  if (fs::file_exists(path) && !overwrite) {
    rlang::abort(paste("File already exists:", path, "- use overwrite=TRUE to replace"))
  }

  # Ensure parent directory exists
  parent_dir <- dirname(path)
  if (!fs::dir_exists(parent_dir)) {
    fs::dir_create(parent_dir, recurse = TRUE)
  }

  # Get content from template if not provided
  if (is.null(content) && !is.null(template)) {
    content <- get_file_template(template, basename(path))
  }
  content <- content %||% ""

  # Write file
  writeLines(content, path)

  # Open in RStudio if requested
  if (open) {
    rstudioapi::navigateToFile(path)
  }

  return(list(
    success = TRUE,
    path = as.character(path),
    template = template,
    opened = open,
    message = paste("Created file:", path)
  ))
}

#' Read file contents
#'
#' @param path File path
#' @param start_line Starting line (optional)
#' @param end_line Ending line (optional)
#'
#' @return File contents
#' @keywords internal
tool_read_file <- function(path, start_line = NULL, end_line = NULL) {
  # Resolve path relative to project if not absolute
  if (!fs::is_absolute_path(path)) {
    project_path <- rstudioapi::getActiveProject()
    if (!is.null(project_path)) {
      path <- fs::path(project_path, path)
    } else {
      path <- fs::path(getwd(), path)
    }
  }

  if (!fs::file_exists(path)) {
    rlang::abort(paste("File does not exist:", path))
  }

  # Read all lines
  lines <- readLines(path, warn = FALSE)
  total_lines <- length(lines)

  # Handle line range
  start_line <- start_line %||% 1
  end_line <- end_line %||% total_lines

  # Validate range
  start_line <- max(1, min(start_line, total_lines))
  end_line <- max(start_line, min(end_line, total_lines))

  # Extract requested lines
  selected_lines <- lines[start_line:end_line]

  return(list(
    path = as.character(path),
    content = paste(selected_lines, collapse = "\n"),
    total_lines = total_lines,
    start_line = start_line,
    end_line = end_line,
    lines_returned = length(selected_lines)
  ))
}

#' Write content to file
#'
#' @param path File path
#' @param content Content to write
#' @param append Append instead of overwrite
#'
#' @return Success status
#' @keywords internal
tool_write_file <- function(path, content, append = FALSE) {
  # Resolve path relative to project if not absolute
  if (!fs::is_absolute_path(path)) {
    project_path <- rstudioapi::getActiveProject()
    if (!is.null(project_path)) {
      path <- fs::path(project_path, path)
    } else {
      path <- fs::path(getwd(), path)
    }
  }

  # Ensure parent directory exists
  parent_dir <- dirname(path)
  if (!fs::dir_exists(parent_dir)) {
    fs::dir_create(parent_dir, recurse = TRUE)
  }

  # Write content
  if (append) {
    cat(content, file = path, append = TRUE)
  } else {
    writeLines(content, path)
  }

  # Get file info
  info <- fs::file_info(path)

  return(list(
    success = TRUE,
    path = as.character(path),
    size = format(info$size, units = "auto"),
    append = append,
    message = if (append) paste("Appended to:", path) else paste("Wrote to:", path)
  ))
}

#' Get file template content
#' @keywords internal
get_file_template <- function(template, filename = "untitled") {
  name <- tools::file_path_sans_ext(filename)

  templates <- list(
    qmd = paste0(
      '---
title: "', name, '"
author: ""
date: today
format: html
execute:
  echo: true
  warning: false
---

## Introduction

```{r}
#| label: setup
library(tidyverse)
```

## Analysis

```{r}

```
'),
    rmd = paste0(
      '---
title: "', name, '"
author: ""
date: "`r Sys.Date()`"
output: html_document
---

```{r setup, include=FALSE}
knitr::opts_chunk$set(echo = TRUE)
library(tidyverse)
```

## Introduction

## Analysis

```{r}

```
'),
    r = paste0(
      '# ', name, '
# Author:
# Date: ', Sys.Date(), '

# Load packages
library(tidyverse)

# Main code

'),
    test = paste0(
      '# Test: ', name, '

test_that("', name, ' works", {
  expect_true(TRUE)
})
'),
    shiny = paste0(
      '# Shiny App: ', name, '

library(shiny)

ui <- fluidPage(
  titlePanel("', name, '"),
  sidebarLayout(
    sidebarPanel(
      # Inputs here
    ),
    mainPanel(
      # Outputs here
    )
  )
)

server <- function(input, output, session) {
  # Server logic here
}

shinyApp(ui, server)
'),
    function_r = paste0(
      "#' Title
#'
#' @param x Description
#'
#' @return Description
#' @export
#'
#' @examples
#' ", name, "(x)
", name, " <- function(x) {
  # Function body
}
")
  )

  template <- tolower(template)
  if (template %in% names(templates)) {
    return(templates[[template]])
  }

  # Return empty string for unknown templates
  return("")
}

# -----------------------------------------------------------------------------
# Git Integration Tools
# -----------------------------------------------------------------------------

#' Get git status
#'
#' @param path Repository path (defaults to project directory)
#'
#' @return Git status information
#' @keywords internal
tool_git_status <- function(path = NULL) {
  path <- path %||% rstudioapi::getActiveProject() %||% getwd()

  if (!fs::dir_exists(fs::path(path, ".git"))) {
    return(list(
      success = FALSE,
      is_repo = FALSE,
      message = "Not a git repository"
    ))
  }

  # Run git status
  old_wd <- getwd()
  on.exit(setwd(old_wd))
  setwd(path)

  status_output <- tryCatch(
    system2("git", c("status", "--porcelain"), stdout = TRUE, stderr = TRUE),
    error = function(e) NULL
  )

  branch_output <- tryCatch(
    system2("git", c("branch", "--show-current"), stdout = TRUE, stderr = TRUE),
    error = function(e) "unknown"
  )

  # Parse status
  staged <- character(0)
  modified <- character(0)
  untracked <- character(0)

  if (!is.null(status_output) && length(status_output) > 0) {
    for (line in status_output) {
      if (nchar(line) >= 3) {
        status_code <- substr(line, 1, 2)
        file_name <- trimws(substr(line, 4, nchar(line)))

        if (grepl("^[MADRC]", status_code)) {
          staged <- c(staged, file_name)
        }
        if (grepl(".[MADRC]$", status_code)) {
          modified <- c(modified, file_name)
        }
        if (status_code == "??") {
          untracked <- c(untracked, file_name)
        }
      }
    }
  }

  return(list(
    success = TRUE,
    is_repo = TRUE,
    branch = trimws(branch_output[1]),
    staged = staged,
    modified = modified,
    untracked = untracked,
    clean = length(staged) == 0 && length(modified) == 0 && length(untracked) == 0
  ))
}

#' Get git diff
#'
#' @param path Repository path
#' @param file Specific file to diff (optional)
#' @param staged Show staged changes
#'
#' @return Git diff output
#' @keywords internal
tool_git_diff <- function(path = NULL, file = NULL, staged = FALSE) {
  path <- path %||% rstudioapi::getActiveProject() %||% getwd()

  if (!fs::dir_exists(fs::path(path, ".git"))) {
    rlang::abort("Not a git repository")
  }

  old_wd <- getwd()
  on.exit(setwd(old_wd))
  setwd(path)

  args <- "diff"
  if (staged) args <- c(args, "--staged")
  if (!is.null(file)) args <- c(args, "--", file)

  diff_output <- tryCatch(
    system2("git", args, stdout = TRUE, stderr = TRUE),
    error = function(e) character(0)
  )

  return(list(
    success = TRUE,
    diff = paste(diff_output, collapse = "\n"),
    staged = staged,
    file = file
  ))
}

#' Get git log
#'
#' @param path Repository path
#' @param n Number of commits to show
#' @param oneline Use oneline format
#'
#' @return Git log
#' @keywords internal
tool_git_log <- function(path = NULL, n = 10, oneline = TRUE) {
  path <- path %||% rstudioapi::getActiveProject() %||% getwd()

  if (!fs::dir_exists(fs::path(path, ".git"))) {
    rlang::abort("Not a git repository")
  }

  old_wd <- getwd()
  on.exit(setwd(old_wd))
  setwd(path)

  args <- c("log", paste0("-", n))
  if (oneline) {
    args <- c(args, "--oneline")
  } else {
    args <- c(args, "--format=%H|%an|%ae|%ad|%s")
  }

  log_output <- tryCatch(
    system2("git", args, stdout = TRUE, stderr = TRUE),
    error = function(e) character(0)
  )

  if (oneline) {
    commits <- lapply(log_output, function(line) {
      parts <- strsplit(line, " ", fixed = TRUE)[[1]]
      list(
        hash = parts[1],
        message = paste(parts[-1], collapse = " ")
      )
    })
  } else {
    commits <- lapply(log_output, function(line) {
      parts <- strsplit(line, "|", fixed = TRUE)[[1]]
      list(
        hash = parts[1],
        author = parts[2],
        email = parts[3],
        date = parts[4],
        message = parts[5]
      )
    })
  }

  return(list(
    success = TRUE,
    commits = commits,
    count = length(commits)
  ))
}

#' Get current git branch
#'
#' @param path Repository path
#'
#' @return Branch information
#' @keywords internal
tool_git_branch <- function(path = NULL) {
  path <- path %||% rstudioapi::getActiveProject() %||% getwd()

  if (!fs::dir_exists(fs::path(path, ".git"))) {
    rlang::abort("Not a git repository")
  }

  old_wd <- getwd()
  on.exit(setwd(old_wd))
  setwd(path)

  # Get current branch
  current <- tryCatch(
    trimws(system2("git", c("branch", "--show-current"), stdout = TRUE)[1]),
    error = function(e) "unknown"
  )

  # Get all branches
  all_branches <- tryCatch(
    system2("git", c("branch", "-a"), stdout = TRUE),
    error = function(e) character(0)
  )

  branches <- lapply(all_branches, function(b) {
    is_current <- grepl("^\\*", b)
    name <- trimws(gsub("^\\*\\s*", "", b))
    list(name = name, current = is_current)
  })

  return(list(
    success = TRUE,
    current = current,
    branches = branches
  ))
}

#' Git add files to staging
#'
#' @param files Files to add (NULL for all changes)
#' @param path Repository path
#'
#' @return Success status
#' @keywords internal
tool_git_add <- function(files = NULL, path = NULL) {
  path <- path %||% rstudioapi::getActiveProject() %||% getwd()

  if (!fs::dir_exists(fs::path(path, ".git"))) {
    rlang::abort("Not a git repository")
  }

  old_wd <- getwd()
  on.exit(setwd(old_wd))
  setwd(path)

  if (is.null(files)) {
    # Add all changes
    result <- tryCatch(
      system2("git", c("add", "-A"), stdout = TRUE, stderr = TRUE),
      error = function(e) e$message
    )
    files_added <- "all changes"
  } else {
    # Add specific files
    result <- tryCatch(
      system2("git", c("add", files), stdout = TRUE, stderr = TRUE),
      error = function(e) e$message
    )
    files_added <- files
  }

  return(list(
    success = TRUE,
    files = files_added,
    message = paste("Added to staging:", paste(files_added, collapse = ", "))
  ))
}

#' Git commit changes
#'
#' @param message Commit message
#' @param path Repository path
#'
#' @return Success status with commit hash
#' @keywords internal
tool_git_commit <- function(message, path = NULL) {
  path <- path %||% rstudioapi::getActiveProject() %||% getwd()

  if (!fs::dir_exists(fs::path(path, ".git"))) {
    rlang::abort("Not a git repository")
  }

  if (is.null(message) || nchar(trimws(message)) == 0) {
    rlang::abort("Commit message is required")
  }

  old_wd <- getwd()
  on.exit(setwd(old_wd))
  setwd(path)

  # Check if there are staged changes
  status <- system2("git", c("diff", "--cached", "--quiet"), stdout = FALSE, stderr = FALSE)
  if (status == 0) {
    return(list(
      success = FALSE,
      message = "No staged changes to commit. Use rstudio_git_add first."
    ))
  }

  # Commit
  result <- tryCatch(
    system2("git", c("commit", "-m", message), stdout = TRUE, stderr = TRUE),
    error = function(e) e$message
  )

  # Get the commit hash
  hash <- tryCatch(
    trimws(system2("git", c("rev-parse", "--short", "HEAD"), stdout = TRUE)[1]),
    error = function(e) "unknown"
  )

  return(list(
    success = TRUE,
    hash = hash,
    message = message,
    output = paste(result, collapse = "\n")
  ))
}

#' Git push to remote
#'
#' @param remote Remote name (default: origin)
#' @param branch Branch to push (default: current branch)
#' @param path Repository path
#'
#' @return Success status
#' @keywords internal
tool_git_push <- function(remote = "origin", branch = NULL, path = NULL) {
  path <- path %||% rstudioapi::getActiveProject() %||% getwd()

  if (!fs::dir_exists(fs::path(path, ".git"))) {
    rlang::abort("Not a git repository")
  }

  old_wd <- getwd()
  on.exit(setwd(old_wd))
  setwd(path)

  # Get current branch if not specified
  if (is.null(branch)) {
    branch <- tryCatch(
      trimws(system2("git", c("branch", "--show-current"), stdout = TRUE)[1]),
      error = function(e) "main"
    )
  }

  result <- tryCatch(
    system2("git", c("push", remote, branch), stdout = TRUE, stderr = TRUE),
    error = function(e) e$message
  )

  return(list(
    success = TRUE,
    remote = remote,
    branch = branch,
    output = paste(result, collapse = "\n")
  ))
}

#' Git pull from remote
#'
#' @param remote Remote name (default: origin)
#' @param branch Branch to pull (default: current branch)
#' @param path Repository path
#'
#' @return Success status
#' @keywords internal
tool_git_pull <- function(remote = "origin", branch = NULL, path = NULL) {
  path <- path %||% rstudioapi::getActiveProject() %||% getwd()

  if (!fs::dir_exists(fs::path(path, ".git"))) {
    rlang::abort("Not a git repository")
  }

  old_wd <- getwd()
  on.exit(setwd(old_wd))
  setwd(path)

  # Get current branch if not specified
  if (is.null(branch)) {
    branch <- tryCatch(
      trimws(system2("git", c("branch", "--show-current"), stdout = TRUE)[1]),
      error = function(e) "main"
    )
  }

  result <- tryCatch(
    system2("git", c("pull", remote, branch), stdout = TRUE, stderr = TRUE),
    error = function(e) e$message
  )

  return(list(
    success = TRUE,
    remote = remote,
    branch = branch,
    output = paste(result, collapse = "\n")
  ))
}

#' Git checkout - switch branches or restore files
#'
#' @param target Branch name or file path to checkout
#' @param create If TRUE, create new branch (-b flag)
#' @param path Repository path
#'
#' @return Checkout result
#' @keywords internal
tool_git_checkout <- function(target, create = FALSE, path = NULL) {
  path <- path %||% rstudioapi::getActiveProject() %||% getwd()

  if (!fs::dir_exists(fs::path(path, ".git"))) {
    rlang::abort("Not a git repository")
  }

  old_wd <- getwd()
  on.exit(setwd(old_wd))
  setwd(path)

  args <- if (create) c("checkout", "-b", target) else c("checkout", target)

  result <- tryCatch(
    system2("git", args, stdout = TRUE, stderr = TRUE),
    error = function(e) e$message
  )

  # Get current branch after checkout

  current_branch <- tryCatch(
    trimws(system2("git", c("branch", "--show-current"), stdout = TRUE)[1]),
    error = function(e) "unknown"
  )

  return(list(
    success = TRUE,
    target = target,
    created = create,
    current_branch = current_branch,
    output = paste(result, collapse = "\n")
  ))
}

#' Git create branch
#'
#' @param name Branch name
#' @param start_point Starting point (commit, branch, tag)
#' @param path Repository path
#'
#' @return Branch creation result
#' @keywords internal
tool_git_create_branch <- function(name, start_point = NULL, path = NULL) {
  path <- path %||% rstudioapi::getActiveProject() %||% getwd()

  if (!fs::dir_exists(fs::path(path, ".git"))) {
    rlang::abort("Not a git repository")
  }

  old_wd <- getwd()
  on.exit(setwd(old_wd))
  setwd(path)

  args <- c("branch", name)
  if (!is.null(start_point)) {
    args <- c(args, start_point)
  }

  result <- tryCatch(
    system2("git", args, stdout = TRUE, stderr = TRUE),
    error = function(e) e$message
  )

  return(list(
    success = TRUE,
    branch = name,
    start_point = start_point,
    output = paste(result, collapse = "\n")
  ))
}

#' Git delete branch
#'
#' @param name Branch name
#' @param force If TRUE, force delete (-D flag)
#' @param path Repository path
#'
#' @return Branch deletion result
#' @keywords internal
tool_git_delete_branch <- function(name, force = FALSE, path = NULL) {
  path <- path %||% rstudioapi::getActiveProject() %||% getwd()

  if (!fs::dir_exists(fs::path(path, ".git"))) {
    rlang::abort("Not a git repository")
  }

  old_wd <- getwd()
  on.exit(setwd(old_wd))
  setwd(path)

  flag <- if (force) "-D" else "-d"
  result <- tryCatch(
    system2("git", c("branch", flag, name), stdout = TRUE, stderr = TRUE),
    error = function(e) e$message
  )

  return(list(
    success = TRUE,
    branch = name,
    force = force,
    output = paste(result, collapse = "\n")
  ))
}

#' Git merge
#'
#' @param branch Branch to merge
#' @param no_ff If TRUE, create merge commit even for fast-forward
#' @param message Merge commit message
#' @param path Repository path
#'
#' @return Merge result
#' @keywords internal
tool_git_merge <- function(branch, no_ff = FALSE, message = NULL, path = NULL) {
  path <- path %||% rstudioapi::getActiveProject() %||% getwd()

  if (!fs::dir_exists(fs::path(path, ".git"))) {
    rlang::abort("Not a git repository")
  }

  old_wd <- getwd()
  on.exit(setwd(old_wd))
  setwd(path)

  args <- c("merge", branch)
  if (no_ff) args <- c(args, "--no-ff")
  if (!is.null(message)) args <- c(args, "-m", message)

  result <- tryCatch(
    system2("git", args, stdout = TRUE, stderr = TRUE),
    error = function(e) e$message
  )

  return(list(
    success = TRUE,
    branch = branch,
    no_ff = no_ff,
    output = paste(result, collapse = "\n")
  ))
}

#' Git stash
#'
#' @param action Action: "push", "pop", "list", "drop", "apply"
#' @param message Stash message (for push)
#' @param index Stash index (for pop, drop, apply)
#' @param path Repository path
#'
#' @return Stash result
#' @keywords internal
tool_git_stash <- function(action = "push", message = NULL, index = NULL, path = NULL) {
  path <- path %||% rstudioapi::getActiveProject() %||% getwd()

  if (!fs::dir_exists(fs::path(path, ".git"))) {
    rlang::abort("Not a git repository")
  }

  old_wd <- getwd()
  on.exit(setwd(old_wd))
  setwd(path)

  args <- c("stash", action)
  if (action == "push" && !is.null(message)) {
    args <- c(args, "-m", message)
  }
  if (action %in% c("pop", "drop", "apply") && !is.null(index)) {
    args <- c(args, paste0("stash@{", index, "}"))
  }

  result <- tryCatch(
    system2("git", args, stdout = TRUE, stderr = TRUE),
    error = function(e) e$message
  )

  return(list(
    success = TRUE,
    action = action,
    output = paste(result, collapse = "\n")
  ))
}

#' Git reset
#'
#' @param target Commit, file, or ref to reset to
#' @param mode Reset mode: "soft", "mixed", "hard"
#' @param path Repository path
#'
#' @return Reset result
#' @keywords internal
tool_git_reset <- function(target = NULL, mode = "mixed", path = NULL) {
  path <- path %||% rstudioapi::getActiveProject() %||% getwd()

  if (!fs::dir_exists(fs::path(path, ".git"))) {
    rlang::abort("Not a git repository")
  }

  old_wd <- getwd()
  on.exit(setwd(old_wd))
  setwd(path)

  args <- c("reset", paste0("--", mode))
  if (!is.null(target)) args <- c(args, target)

  result <- tryCatch(
    system2("git", args, stdout = TRUE, stderr = TRUE),
    error = function(e) e$message
  )

  return(list(
    success = TRUE,
    target = target,
    mode = mode,
    output = paste(result, collapse = "\n")
  ))
}

#' Git fetch
#'
#' @param remote Remote name
#' @param prune If TRUE, prune deleted remote branches
#' @param all If TRUE, fetch all remotes
#' @param path Repository path
#'
#' @return Fetch result
#' @keywords internal
tool_git_fetch <- function(remote = "origin", prune = FALSE, all = FALSE, path = NULL) {
  path <- path %||% rstudioapi::getActiveProject() %||% getwd()

  if (!fs::dir_exists(fs::path(path, ".git"))) {
    rlang::abort("Not a git repository")
  }

  old_wd <- getwd()
  on.exit(setwd(old_wd))
  setwd(path)

  args <- "fetch"
  if (all) {
    args <- c(args, "--all")
  } else {
    args <- c(args, remote)
  }
  if (prune) args <- c(args, "--prune")

  result <- tryCatch(
    system2("git", args, stdout = TRUE, stderr = TRUE),
    error = function(e) e$message
  )

  return(list(
    success = TRUE,
    remote = if (all) "all" else remote,
    prune = prune,
    output = paste(result, collapse = "\n")
  ))
}

#' Git remote operations
#'
#' @param action Action: "list", "add", "remove", "get-url"
#' @param name Remote name (for add, remove, get-url)
#' @param url Remote URL (for add)
#' @param path Repository path
#'
#' @return Remote operation result
#' @keywords internal
tool_git_remote <- function(action = "list", name = NULL, url = NULL, path = NULL) {
  path <- path %||% rstudioapi::getActiveProject() %||% getwd()

  if (!fs::dir_exists(fs::path(path, ".git"))) {
    rlang::abort("Not a git repository")
  }

  old_wd <- getwd()
  on.exit(setwd(old_wd))
  setwd(path)

  args <- switch(action,
    "list" = c("remote", "-v"),
    "add" = c("remote", "add", name, url),
    "remove" = c("remote", "remove", name),
    "get-url" = c("remote", "get-url", name),
    c("remote", "-v")
  )

  result <- tryCatch(
    system2("git", args, stdout = TRUE, stderr = TRUE),
    error = function(e) e$message
  )

  if (action == "list") {
    # Parse remote list
    remotes <- list()
    for (line in result) {
      if (nchar(line) > 0) {
        parts <- strsplit(line, "\\s+")[[1]]
        if (length(parts) >= 2) {
          remotes[[parts[1]]] <- parts[2]
        }
      }
    }
    return(list(
      success = TRUE,
      action = action,
      remotes = remotes,
      output = paste(result, collapse = "\n")
    ))
  }

  return(list(
    success = TRUE,
    action = action,
    name = name,
    url = url,
    output = paste(result, collapse = "\n")
  ))
}

# -----------------------------------------------------------------------------
# Clipboard Tools
# -----------------------------------------------------------------------------

#' Get clipboard contents
#'
#' @return Clipboard contents
#' @keywords internal
tool_get_clipboard <- function() {
  content <- tryCatch({
    if (Sys.info()["sysname"] == "Darwin") {
      system2("pbpaste", stdout = TRUE)
    } else if (Sys.info()["sysname"] == "Windows") {
      utils::readClipboard()
    } else {
      # Linux - try xclip
      system2("xclip", c("-selection", "clipboard", "-o"), stdout = TRUE)
    }
  }, error = function(e) {
    rlang::abort("Failed to read clipboard")
  })

  return(list(
    success = TRUE,
    content = paste(content, collapse = "\n"),
    lines = length(content)
  ))
}

#' Set clipboard contents
#'
#' @param content Content to copy to clipboard
#'
#' @return Success status
#' @keywords internal
tool_set_clipboard <- function(content) {
  tryCatch({
    if (Sys.info()["sysname"] == "Darwin") {
      con <- pipe("pbcopy", "w")
      writeLines(content, con)
      close(con)
    } else if (Sys.info()["sysname"] == "Windows") {
      utils::writeClipboard(content)
    } else {
      # Linux - try xclip
      con <- pipe("xclip -selection clipboard", "w")
      writeLines(content, con)
      close(con)
    }
  }, error = function(e) {
    rlang::abort("Failed to write to clipboard")
  })

  return(list(
    success = TRUE,
    message = "Content copied to clipboard",
    length = nchar(content)
  ))
}

# -----------------------------------------------------------------------------
# Plot Tools
# -----------------------------------------------------------------------------

#' Get current plot as base64 image
#'
#' @param format Image format (png, jpeg, svg)
#' @param width Width in pixels
#' @param height Height in pixels
#'
#' @return Base64 encoded image
#' @keywords internal
tool_get_plot <- function(format = "png", width = 800, height = 600) {
  # Create temp file
  temp_file <- tempfile(fileext = paste0(".", format))
  on.exit(unlink(temp_file), add = TRUE)

  # Save current plot to temp file
  tryCatch({
    if (format == "png") {
      grDevices::dev.copy(grDevices::png, temp_file, width = width, height = height)
    } else if (format == "jpeg") {
      grDevices::dev.copy(grDevices::jpeg, temp_file, width = width, height = height)
    } else if (format == "svg") {
      grDevices::dev.copy(grDevices::svg, temp_file, width = width / 72, height = height / 72)
    } else {
      rlang::abort("Unsupported format. Use: png, jpeg, or svg")
    }
    grDevices::dev.off()
  }, error = function(e) {
    rlang::abort(paste("Failed to capture plot:", e$message))
  })

  # Read and encode as base64
  raw_data <- readBin(temp_file, "raw", file.info(temp_file)$size)
  base64_data <- base64enc::base64encode(raw_data)

  mime_type <- switch(format,
    png = "image/png",
    jpeg = "image/jpeg",
    svg = "image/svg+xml",
    "image/png"
  )

  return(list(
    success = TRUE,
    format = format,
    width = width,
    height = height,
    mime_type = mime_type,
    data = base64_data,
    data_uri = paste0("data:", mime_type, ";base64,", base64_data)
  ))
}

# -----------------------------------------------------------------------------
# Console History Tool
# -----------------------------------------------------------------------------

#' Get console history
#'
#' @param n Number of recent commands to retrieve
#' @param pattern Pattern to filter commands
#'
#' @return Recent console history
#' @keywords internal
tool_get_console_history <- function(n = 50, pattern = NULL) {
  # Get history file
  history_file <- Sys.getenv("R_HISTFILE")
  if (history_file == "") {
    history_file <- file.path(Sys.getenv("HOME"), ".Rhistory")
  }

  if (!fs::file_exists(history_file)) {
    return(list(
      success = FALSE,
      message = "History file not found"
    ))
  }

  history <- readLines(history_file, warn = FALSE)

  # Filter by pattern if provided

  if (!is.null(pattern)) {
    history <- grep(pattern, history, value = TRUE)
  }

  # Get last n entries
  if (length(history) > n) {
    history <- tail(history, n)
  }

  return(list(
    success = TRUE,
    history = history,
    count = length(history)
  ))
}

#' Replay last command(s) with output capture
#'
#' @param n Number of commands to replay (default 1)
#' @param skip_pattern Pattern of commands to skip (e.g., "^library|^rm\\(")
#'
#' @return Captured output from replayed commands
#' @keywords internal
tool_replay_last_command <- function(n = 1, skip_pattern = NULL) {
  # Get recent history
  history_result <- tool_get_console_history(n = n * 2)  # Get extra in case we skip some

  if (!history_result$success || length(history_result$history) == 0) {
    return(list(
      success = FALSE,
      message = "No commands in history to replay"
    ))
  }

  commands <- history_result$history

  # Filter out commands matching skip pattern
  if (!is.null(skip_pattern)) {
    commands <- commands[!grepl(skip_pattern, commands)]
  }

  # Get last n commands
  if (length(commands) > n) {
    commands <- tail(commands, n)
  }

  # Replay each command and capture output
  results <- lapply(commands, function(cmd) {
    # Skip empty commands
    if (nchar(trimws(cmd)) == 0) {
      return(NULL)
    }

    # Execute with capture
    result <- tool_execute_code(cmd, echo = FALSE, capture = TRUE)
    result$command <- cmd
    return(result)
  })

  # Remove NULL entries
  results <- Filter(Negate(is.null), results)

  return(list(
    success = TRUE,
    commands_replayed = length(results),
    results = results
  ))
}

# -----------------------------------------------------------------------------
# Snippet/Template Tools
# -----------------------------------------------------------------------------

#' Insert code snippet
#'
#' @param snippet_type Type of snippet to insert
#' @param params Parameters for the snippet
#'
#' @return Success status
#' @keywords internal
tool_insert_snippet <- function(snippet_type, params = list()) {
  validate_rstudio_available()

  snippets <- list(
    function_def = function(params) {
      name <- params$name %||% "my_function"
      args <- params$args %||% ""
      paste0(
        "#' ", name, "\n",
        "#'\n",
        "#' @param \n",
        "#'\n",
        "#' @return \n",
        "#' @export\n",
        name, " <- function(", args, ") {\n",
        "  \n",
        "}\n"
      )
    },

    roxygen_header = function(params) {
      title <- params$title %||% "Function title"
      paste0(
        "#' ", title, "\n",
        "#'\n",
        "#' @param x Description of parameter\n",
        "#'\n",
        "#' @return Description of return value\n",
        "#' @export\n",
        "#'\n",
        "#' @examples\n",
        "#' # Add examples here\n"
      )
    },

    test_that = function(params) {
      desc <- params$description %||% "test description"
      paste0(
        'test_that("', desc, '", {\n',
        '  expect_equal(1, 1)\n',
        '})\n'
      )
    },

    shiny_module = function(params) {
      name <- params$name %||% "myModule"
      paste0(
        "# UI function\n",
        name, "UI <- function(id) {\n",
        '  ns <- NS(id)\n',
        '  tagList(\n',
        '    # UI elements here\n',
        '  )\n',
        '}\n\n',
        "# Server function\n",
        name, "Server <- function(id) {\n",
        '  moduleServer(id, function(input, output, session) {\n',
        '    # Server logic here\n',
        '  })\n',
        '}\n'
      )
    },

    tryCatch_block = function(params) {
      paste0(
        "tryCatch(\n",
        "  {\n",
        "    # Code that might error\n",
        "  },\n",
        "  error = function(e) {\n",
        '    message("Error: ", e$message)\n',
        "  },\n",
        "  warning = function(w) {\n",
        '    message("Warning: ", w$message)\n',
        "  },\n",
        "  finally = {\n",
        "    # Cleanup code\n",
        "  }\n",
        ")\n"
      )
    },

    ggplot_template = function(params) {
      paste0(
        "ggplot(data, aes(x = x_var, y = y_var)) +\n",
        "  geom_point() +\n",
        "  labs(\n",
        '    title = "Plot Title",\n',
        '    x = "X Label",\n',
        '    y = "Y Label"\n',
        "  ) +\n",
        "  theme_minimal()\n"
      )
    },

    pipe_chain = function(params) {
      paste0(
        "data |>\n",
        "  filter() |>\n",
        "  mutate() |>\n",
        "  group_by() |>\n",
        "  summarise()\n"
      )
    }
  )

  if (!snippet_type %in% names(snippets)) {
    return(list(
      success = FALSE,
      available_snippets = names(snippets),
      message = paste("Unknown snippet type:", snippet_type)
    ))
  }

  snippet_text <- snippets[[snippet_type]](params)
  rstudioapi::insertText(snippet_text)

  return(list(
    success = TRUE,
    snippet_type = snippet_type,
    message = paste("Inserted", snippet_type, "snippet")
  ))
}

# -----------------------------------------------------------------------------
# Debugging Tools
# -----------------------------------------------------------------------------

#' Set a breakpoint in a file
#'
#' @param file File path
#' @param line Line number
#'
#' @return Success status
#' @keywords internal
tool_set_breakpoint <- function(file, line) {
  validate_rstudio_available()
  validate_path(file)

  if (!fs::file_exists(file)) {
    rlang::abort(paste("File does not exist:", file))
  }

  # Use setBreakpoint (works for sourced files)
  tryCatch(
    {
      # Navigate to the file first
      rstudioapi::navigateToFile(file, line = line)

      return(list(
        success = TRUE,
        file = file,
        line = line,
        message = paste("Navigated to breakpoint location:", file, "line", line)
      ))
    },
    error = function(e) {
      return(list(
        success = FALSE,
        message = paste("Could not set breakpoint:", e$message)
      ))
    }
  )
}

#' Debug a function
#'
#' @param function_name Name of function to debug
#'
#' @return Success status
#' @keywords internal
tool_debug_function <- function(function_name) {
  validate_rstudio_available()

  if (!exists(function_name, envir = .GlobalEnv, mode = "function")) {
    # Check in loaded packages
    fn <- tryCatch(
      get(function_name, mode = "function"),
      error = function(e) NULL
    )
    if (is.null(fn)) {
      rlang::abort(paste("Function not found:", function_name))
    }
    debug(fn)
  } else {
    debug(get(function_name, envir = .GlobalEnv))
  }

  return(list(
    success = TRUE,
    function_name = function_name,
    message = paste("Debug mode enabled for:", function_name)
  ))
}

#' Undebug a function
#'
#' @param function_name Name of function to undebug
#'
#' @return Success status
#' @keywords internal
tool_undebug_function <- function(function_name) {
  if (!exists(function_name, envir = .GlobalEnv, mode = "function")) {
    fn <- tryCatch(
      get(function_name, mode = "function"),
      error = function(e) NULL
    )
    if (is.null(fn)) {
      rlang::abort(paste("Function not found:", function_name))
    }
    undebug(fn)
  } else {
    undebug(get(function_name, envir = .GlobalEnv))
  }

  return(list(
    success = TRUE,
    function_name = function_name,
    message = paste("Debug mode disabled for:", function_name)
  ))
}

#' List debugged functions
#'
#' @return List of functions currently in debug mode
#' @keywords internal
tool_list_debugged <- function() {
  # Get all functions in global environment
  fns <- ls(envir = .GlobalEnv)
  debugged <- character(0)

  for (fn_name in fns) {
    fn <- get(fn_name, envir = .GlobalEnv)
    if (is.function(fn)) {
      if (isdebugged(fn)) {
        debugged <- c(debugged, fn_name)
      }
    }
  }

  return(list(
    success = TRUE,
    debugged_functions = debugged,
    count = length(debugged)
  ))
}

# -----------------------------------------------------------------------------
# Connection/Database Tools
# -----------------------------------------------------------------------------

#' List active connections
#'
#' @return List of database connections
#' @keywords internal
tool_list_connections <- function() {
  # Check for DBI connections in global environment
  all_objects <- ls(envir = .GlobalEnv)
  connections <- list()

  for (obj_name in all_objects) {
    obj <- get(obj_name, envir = .GlobalEnv)
    if (inherits(obj, "DBIConnection")) {
      conn_info <- tryCatch(
        {
          list(
            name = obj_name,
            class = class(obj)[1],
            valid = DBI::dbIsValid(obj)
          )
        },
        error = function(e) {
          list(
            name = obj_name,
            class = class(obj)[1],
            valid = FALSE
          )
        }
      )
      connections <- c(connections, list(conn_info))
    }
  }

  return(list(
    success = TRUE,
    connections = connections,
    count = length(connections)
  ))
}

#' Execute SQL query
#'
#' @param connection_name Name of connection object
#' @param query SQL query to execute
#' @param fetch_results Whether to fetch results (for SELECT queries)
#' @param n_max Maximum rows to return
#'
#' @return Query results or status
#' @keywords internal
tool_execute_sql <- function(connection_name, query, fetch_results = TRUE,
                             n_max = 1000) {
  if (!exists(connection_name, envir = .GlobalEnv)) {
    rlang::abort(paste("Connection not found:", connection_name))
  }

  conn <- get(connection_name, envir = .GlobalEnv)

  if (!inherits(conn, "DBIConnection")) {
    rlang::abort(paste(connection_name, "is not a database connection"))
  }

  if (!DBI::dbIsValid(conn)) {
    rlang::abort("Database connection is not valid")
  }

  if (fetch_results) {
    # SELECT query
    result <- tryCatch(
      {
        res <- DBI::dbSendQuery(conn, query)
        on.exit(DBI::dbClearResult(res))
        data <- DBI::dbFetch(res, n = n_max)
        list(
          success = TRUE,
          rows = nrow(data),
          columns = names(data),
          data = utils::capture.output(print(utils::head(data, 20)))
        )
      },
      error = function(e) {
        list(success = FALSE, error = e$message)
      }
    )
  } else {
    # Non-SELECT query (INSERT, UPDATE, DELETE)
    result <- tryCatch(
      {
        rows_affected <- DBI::dbExecute(conn, query)
        list(
          success = TRUE,
          rows_affected = rows_affected,
          message = paste(rows_affected, "rows affected")
        )
      },
      error = function(e) {
        list(success = FALSE, error = e$message)
      }
    )
  }

  return(result)
}

#' List database tables
#'
#' @param connection_name Name of connection object
#'
#' @return List of tables
#' @keywords internal
tool_list_tables <- function(connection_name) {
  if (!exists(connection_name, envir = .GlobalEnv)) {
    rlang::abort(paste("Connection not found:", connection_name))
  }

  conn <- get(connection_name, envir = .GlobalEnv)

  if (!inherits(conn, "DBIConnection")) {
    rlang::abort(paste(connection_name, "is not a database connection"))
  }

  tables <- tryCatch(
    DBI::dbListTables(conn),
    error = function(e) character(0)
  )

  return(list(
    success = TRUE,
    tables = tables,
    count = length(tables)
  ))
}

# -----------------------------------------------------------------------------
# Environment Snapshot Tools
# -----------------------------------------------------------------------------

#' Save environment snapshot
#'
#' @param path Path to save snapshot
#' @param objects Specific objects to save (NULL for all)
#'
#' @return Success status
#' @keywords internal
tool_save_environment <- function(path, objects = NULL) {
  validate_path(path)

  if (is.null(objects)) {
    objects <- ls(envir = .GlobalEnv)
  }

  # Filter to only existing objects
  objects <- objects[objects %in% ls(envir = .GlobalEnv)]

  if (length(objects) == 0) {
    return(list(
      success = FALSE,
      message = "No objects to save"
    ))
  }

  save(list = objects, file = path, envir = .GlobalEnv)

  return(list(
    success = TRUE,
    path = path,
    objects_saved = objects,
    count = length(objects),
    message = paste("Saved", length(objects), "objects to", path)
  ))
}

#' Load environment snapshot
#'
#' @param path Path to snapshot file
#'
#' @return Success status with loaded objects
#' @keywords internal
tool_load_environment <- function(path) {
  validate_path(path)

  if (!fs::file_exists(path)) {
    rlang::abort(paste("File does not exist:", path))
  }

  # Get objects before loading
  before <- ls(envir = .GlobalEnv)

  load(path, envir = .GlobalEnv)

  # Get new objects
  after <- ls(envir = .GlobalEnv)
  loaded <- setdiff(after, before)

  return(list(
    success = TRUE,
    path = path,
    objects_loaded = loaded,
    count = length(loaded),
    message = paste("Loaded", length(loaded), "objects from", path)
  ))
}

#' Compare two environments/snapshots
#'
#' @param path Path to snapshot file to compare with current environment
#'
#' @return Comparison results
#' @keywords internal
tool_compare_environment <- function(path) {
  validate_path(path)

  if (!fs::file_exists(path)) {
    rlang::abort(paste("File does not exist:", path))
  }

  # Load snapshot into temporary environment
  temp_env <- new.env()
  load(path, envir = temp_env)

  snapshot_objects <- ls(envir = temp_env)
  current_objects <- ls(envir = .GlobalEnv)

  # Find differences
  only_in_snapshot <- setdiff(snapshot_objects, current_objects)
  only_in_current <- setdiff(current_objects, snapshot_objects)
  in_both <- intersect(snapshot_objects, current_objects)

  # Check for changed objects
  changed <- character(0)
  for (obj_name in in_both) {
    snapshot_obj <- get(obj_name, envir = temp_env)
    current_obj <- get(obj_name, envir = .GlobalEnv)

    # Compare using digest for efficiency
    if (!identical(snapshot_obj, current_obj)) {
      changed <- c(changed, obj_name)
    }
  }

  return(list(
    success = TRUE,
    snapshot_path = path,
    only_in_snapshot = only_in_snapshot,
    only_in_current = only_in_current,
    changed = changed,
    unchanged = setdiff(in_both, changed)
  ))
}
