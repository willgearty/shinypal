# common server functions ####

#' @title Get the names of all intermediate data.frames for a given step
#' @param ind The index of the step.
#' @importFrom shiny reactiveValuesToList
#' @description
#'   Returns the names of intermediate datasets produced by steps *earlier* than
#'   `ind` in the current workflow order, so a step can only ever consume
#'   upstream output. Used to populate the dataset selectors.
#' @returns A named character vector of intermediate datasets in workflow
#'   order: values are the stable internal ids ([step_varname()], e.g. `data_1`)
#'   and names are the display labels (a custom name if set, otherwise the id).
#'   Empty if none are available upstream.
#' @examples
#' \dontrun{
#' # inside a reactive or observer in a module, after shinypal_setup()
#' get_int_dfs(ind)
#' }
#' @family intermediate data
#' @export
get_int_dfs <- function(ind) {
  shinypal_env <- check_setup()
  req(ind)
  # we want a small, intentional set of reactive dependencies here: the set of
  # stored names, the workflow order (code_chain), and the custom display names
  # (var_names, read below). crucially we list the stored datasets by *name* and
  # never call the reactives: a stored dataset reactive is the tip of its
  # upstream chain, so forcing it would synchronously recompute every earlier
  # step.
  lst <- reactiveValuesToList(shinypal_env$intermediate_list)
  # restrict choices to datasets produced by steps *earlier* than this one in
  # the current workflow order, so a step can never consume a later step's (or
  # its own) output. this keeps the step dependency graph acyclic, preventing
  # reactive infinite loops and out-of-order generated code
  chain_names <- names(shinypal_env$code_chain())
  pos <- match(paste0("step_", ind), chain_names)
  # a step still being built isn't in the chain yet; treat it as appended last
  if (is.na(pos)) pos <- length(chain_names) + 1L
  earlier_inds <- sub("^step_", "", chain_names[seq_len(pos - 1L)])
  lst <- lst[sub(".*_(\\d+)$", "\\1", names(lst)) %in% earlier_inds]
  dfs <- lst |>
    Filter(f = Negate(is.null)) |>
    names()
  # put the ids in workflow order
  dfs <- dfs[order(match(sub(".*_(\\d+)$", "\\1", dfs), earlier_inds))]
  # attach display labels: a custom name from var_names if set, otherwise the
  # id itself
  labels <- vapply(dfs, function(id) {
    nm <- shinypal_env$var_names[[id]]
    if (is.null(nm) || !nzchar(nm)) id else nm
  }, character(1))
  names(dfs) <- labels
  dfs
}

#' @title Show a modal with a reactable data.frame
#' @param ind The index of the step.
#' @param df_name The name of the data.frame to be displayed.
#' @importFrom shiny observeEvent showModal modalDialog
#' @importFrom DT DTOutput renderDataTable datatable
#' @importFrom shinycssloaders withSpinner
#' @description
#'   Installs an observer that opens a modal showing a [DT::datatable()] of the
#'   named intermediate dataset when the step's "view data" button is clicked.
#'   Pair with [df_modal_button()].
#' @returns Called for its side effects; invisibly returns the observer.
#' @examples
#' \dontrun{
#' df_modal_observe(ind, step_varname(ind))
#' }
#' @seealso [df_modal_button()], the button that opens this modal.
#' @family step observers
#' @export
df_modal_observe <- function(ind, df_name) {
  shinypal_env <- check_setup()
  input <- shinypal_env$input
  output <- shinypal_env$output
  req(ind, df_name)
  obs <- observeEvent(input[[paste0("df_modal_", ind)]], {
    showModal(modalDialog(
      withSpinner(DTOutput(paste0("df_", ind))),
      size = "l", easyClose = TRUE
    ))
    output[[paste0("df_", ind)]] <- renderDataTable(datatable(
      isolate(shinypal_env$intermediate_list[[df_name]]()),
      style = "bootstrap5",
      options = list(
        autoWidth = TRUE,
        columnDefs = list(list(width = '25px', targets = 0),
                          list(width = '150px', targets = '_all')),
        scrollX = TRUE,
        scrollY = "70dvh",
        scrollCollapse = TRUE,
        pageLength = 25
      )
    ))
    track_step_output(ind, paste0("df_", ind))
  }, ignoreInit = TRUE)
  track_step_observer(ind, obs)
}

#' @title Keep a `selectInput` of intermediate data.frames up-to-date
#' @param ind The index of the step.
#' @importFrom shiny req observe isolate updateSelectInput
#' @importFrom rlang `%||%`
#' @description
#'   Installs an observer that keeps the step's dataset dropdown
#'   (`dataset_<ind>`) populated with the available upstream datasets,
#'   preserving the current selection where possible and otherwise defaulting to
#'   the most recent one. Updates that wouldn't change the choices or selection
#'   are not sent.
#' @returns Called for its side effects; invisibly returns the observer.
#' @examples
#' \dontrun{
#' df_select_observe(ind)
#' }
#' @seealso [select_dataset_input()], the dropdown this observer updates.
#' @family step observers
#' @export
df_select_observe <- function(ind) {
  shinypal_env <- check_setup()
  input <- shinypal_env$input
  req(ind)
  # the last choices/selection sent to the client, so unchanged updates are
  # skipped (each update makes selectize rebuild its options)
  last_sent <- NULL
  # choices should always include all intermediate data.frames
  obs <- observe({
    choices <- get_int_dfs(ind) %||% character(0)
    # try to preserve the old selected dataset name
    old_df <- isolate(input[[paste0("dataset_", ind)]])
    if (!is.null(old_df) && old_df %in% choices) {
      selected <- old_df
    } else {
      # otherwise default to the most recent dataset (closest above this step)
      selected <- if (length(choices)) choices[[length(choices)]] else NULL
    }
    sent <- list(choices, selected)
    if (identical(sent, last_sent)) return()
    last_sent <<- sent
    # update choices but maintain selected
    updateSelectInput(inputId = paste0("dataset_", ind), choices = choices,
                      selected = selected)
  })
  track_step_observer(ind, obs)
}

#' @title Keep a `varSelectInput` of data.frame column names up-to-date
#' @param ind The index of the step.
#' @param inputId The id of the [shiny::varSelectInput()] object.
#' @importFrom shiny req observe isolate updateVarSelectInput
#' @importFrom rlang as_string
#' @description
#'   Installs an observer that keeps a [shiny::varSelectInput()] of column names
#'   in sync with the dataset currently chosen in the step's `dataset_<ind>`
#'   dropdown. Updates that wouldn't change the column names or selection are
#'   not sent. Pair with [select_dataset_input()] and [select_column_input()].
#' @returns Called for its side effects; invisibly returns the observer.
#' @examples
#' \dontrun{
#' column_select_observe(ind, paste0("column_", ind))
#' }
#' @seealso [select_column_input()], the selector this observer updates.
#' @family step observers
#' @export
column_select_observe <- function(ind, inputId) {
  shinypal_env <- check_setup()
  input <- shinypal_env$input
  req(ind, inputId)
  # the last column names/selection sent to the client, so recomputing the
  # upstream data without changing its columns doesn't resend them
  last_sent <- NULL
  obs <- observe({
    df_name <- input[[paste0("dataset_", ind)]]
    req(df_name)
    df <- get_int_data(df_name)()
    choices <- colnames(df)
    # try to preserve the old selected column name
    old_col <- isolate(input[[inputId]])
    if (!is.null(old_col) && as_string(old_col) %in% choices) {
      selected <- old_col
    } else {
      selected <- NULL
    }
    sent <- list(choices, if (is.null(selected)) NULL else as_string(selected))
    if (identical(sent, last_sent)) return()
    last_sent <<- sent
    updateVarSelectInput(inputId = inputId, data = df, selected = selected)
  })
  track_step_observer(ind, obs)
}

#' @title Add an observer to a copy button
#' @description
#'   Generates an event observer that watches for when a copy button is clicked.
#'   Upon clicking, the `code_expr` is evaluated and copied to the clipboard
#'   using [clipr::write_clip()].
#' @param ind The index of the step.
#' @param code_expr An expression (generated by [rlang::expr()] that, when
#'   evaluated, returns content to be copied (such as the output from
#'   [shinymeta::expandChain()].
#' @importFrom shiny observeEvent
#' @importFrom clipr write_clip
#' @returns Called for its side effects; invisibly returns the observer.
#' @examples
#' \dontrun{
#' clip_observe(ind, rlang::expr(get_chunk(ind)))
#' }
#' @seealso [verbatimTextOutput_copy()], whose copy button it wires.
#' @family step observers
#' @export
clip_observe <- function(ind, code_expr) {
  shinypal_env <- check_setup()
  input <- shinypal_env$input
  obs <- observeEvent(input[[paste0("copy_", ind)]], {
    write_clip(eval(code_expr), allow_non_interactive = TRUE)
  })
  track_step_observer(ind, obs)
}

#' @title Observe a file input to be included in the download bundle
#' @param inputId The id of the [shiny::fileInput()] object whose uploaded file
#'   should be included in the downloadable bundle.
#' @importFrom shiny observeEvent isolate
#' @importFrom rlang inject set_names
#' @description
#'   Installs an observer that records the file uploaded through `inputId` so it
#'   is bundled into the downloadable report archive, keyed by the upload's
#'   original file name.
#' @returns Called for its side effects; invisibly returns the observer.
#' @examples
#' \dontrun{
#' file_observe("user_file")
#' }
#' @family step observers
#' @export
file_observe <- function(inputId) {
  shinypal_env <- check_setup()
  input <- shinypal_env$input
  observeEvent(input[[inputId]], {
    file_obj <- isolate(input[[inputId]])
    shinypal_env$include_files[[inputId]] <-
      set_names(list(file_obj$datapath), file_obj$name)
  }, ignoreInit = TRUE)
}

#' @title Validate and store a custom name for a step's dataset
#' @param ind The index of the step.
#' @importFrom shiny req observeEvent showNotification reactiveValuesToList
#' @description
#'   Installs an observer on the step's `varname_<ind>` text input. A valid,
#'   unique R variable name is recorded in shinypal's `var_names` registry,
#'   becoming the dataset's label in later selectors and its symbol in the
#'   generated script. Pair with [varname_input()].
#' @returns Called for its side effects; invisibly returns the observer.
#' @examples
#' \dontrun{
#' var_name_observe(ind)
#' }
#' @seealso [varname_input()], the input this observer watches.
#' @family step observers
#' @export
var_name_observe <- function(ind) {
  shinypal_env <- check_setup()
  input <- shinypal_env$input
  req(ind)
  id <- step_varname(ind)
  obs <- observeEvent(input[[paste0("varname_", ind)]], {
    proposed <- input[[paste0("varname_", ind)]]
    # an empty entry means "no custom name": fall back to the internal id
    if (is.null(proposed) || !nzchar(trimws(proposed))) {
      shinypal_env$var_names[[id]] <- NULL
      return()
    }
    proposed <- trimws(proposed)
    # must be a syntactically valid R name so the renamed script still parses
    if (make.names(proposed) != proposed) {
      showNotification(
        paste0("\"", proposed, "\" isn't a valid R variable name; ",
               "the name was not applied."),
        type = "error"
      )
      return()
    }
    # must be unique among the other datasets' names (custom or default id) so
    # the generated script never declares two variables with the same name
    others <- setdiff(
      names(reactiveValuesToList(shinypal_env$intermediate_list)), id
    )
    taken <- vapply(others, function(other_id) {
      nm <- shinypal_env$var_names[[other_id]]
      if (is.null(nm) || !nzchar(nm)) other_id else nm
    }, character(1))
    if (proposed %in% taken) {
      showNotification(
        paste0("The name \"", proposed, "\" is already used by another step; ",
               "choose a unique name."),
        type = "error"
      )
      return()
    }
    shinypal_env$var_names[[id]] <- proposed
  }, ignoreInit = TRUE)
  track_step_observer(ind, obs)
}

#' @title Get the expanded code chunk for a registered step
#' @description
#'   Returns the code chunk for `ind`, expanded with a shared context across
#'   all currently-registered steps. Use this inside a reactive consumer
#'   (e.g., `renderPrint()`, `observeEvent()`) to display or copy a step's
#'   code. The consumer is only invalidated when this step's chunk changes, not
#'   whenever another step's code is rebuilt.
#' @param ind The index of the step.
#' @returns A code object suitable for printing or passing to
#'   [shinymeta::displayCodeModal()], or `NULL` if the step is not registered.
#' @examples
#' \dontrun{
#' # inside renderPrint() or observeEvent() in a module
#' get_chunk(ind)
#' }
#' @family generated code
#' @export
get_chunk <- function(ind) {
  shinypal_env <- check_setup()
  step_name <- paste0("step_", ind)
  # read the step's own reactiveVal (kept in sync by shinypal_setup()); fall
  # back to the shared chunks reactive until that reactiveVal exists
  rv <- shinypal_env$chunk_rvs[[step_name]]
  chunk <- if (is.null(rv)) shinypal_env$chunks()[[step_name]] else rv()
  # re-throw any per-step error so the consuming reactive's req()/validate()
  # semantics handle it normally (silent errors stay silent, etc.)
  if (inherits(chunk, "condition")) stop(chunk)
  chunk
}

# Format a code object with shinymeta::formatCode(), caching the result by the
# code's deparsed text so styler (slow and allocation-heavy) runs only once per
# distinct chunk. The key comes from shinymeta's own deparser, the exact input
# formatCode() styles, which it then reuses instead of deparsing again
#' @importFrom shinymeta formatCode deparseCode
#' @keywords internal
#' @noRd
format_chunk <- function(code) {
  shinypal_env <- check_setup()
  # same width as formatCode()'s default
  deparsed <- deparseCode(code, width = 500L)
  key <- paste(deparsed, collapse = "\n")
  # empty code (e.g. no libraries yet) gives an empty key, which an environment
  # can't store, so format it directly
  if (!nzchar(key)) return(formatCode(deparsed))
  formatted <- shinypal_env$fmt_cache[[key]]
  if (is.null(formatted)) {
    formatted <- formatCode(deparsed)
    shinypal_env$fmt_cache[[key]] <- formatted
  }
  formatted
}

#' @title Check whether the workflow has incomplete or errored steps
#' @description
#'   Returns `TRUE` if any step in the current workflow cannot be expanded into
#'   the downloadable script due to failing `req()`/`validate()` checks.
#' @returns A length-one logical.
#' @examples
#' \dontrun{
#' if (workflow_has_errors()) {
#'   shiny::showNotification("Some steps are incomplete.")
#' }
#' }
#' @family generated code
#' @export
workflow_has_errors <- function() {
  shinypal_env <- check_setup()
  any(vapply(shinypal_env$chunks(), inherits, logical(1), "condition"))
}

#' @title Set an intermediate data object
#' @param obj A reactive data object to store.
#' @param name A name to store data object as.
#' @importFrom shiny req
#' @description
#'   Stores a reactive data object in shinypal's intermediate-data registry
#'   under `name`, making it available to later steps and to the assembled
#'   script. Usually called for you by [add_shinypal_data_step()].
#' @returns Called for its side effects; invisibly returns `NULL`.
#' @examples
#' \dontrun{
#' set_int_data(occs, step_varname(ind))
#' }
#' @family intermediate data
#' @export
set_int_data <- function(obj, name) {
  shinypal_env <- check_setup()
  req(obj, name)
  shinypal_env$intermediate_list[[name]] <- obj
}

#' @title Get an intermediate data object
#' @param name The name of the data object to retrieve.
#' @importFrom shiny req
#' @description
#'   Retrieves a stored intermediate data reactive by name (the counterpart to
#'   [set_int_data()]). Call the returned reactive to obtain the data.
#' @returns The stored reactive; call it (e.g. `get_int_data(name)()`) to get
#'   the data. Propagates a `req()` failure if `name` is not registered.
#' @examples
#' \dontrun{
#' df <- get_int_data(input[[paste0("dataset_", ind)]])()
#' }
#' @family intermediate data
#' @export
get_int_data <- function(name) {
  shinypal_env <- check_setup()
  req(name)
  # make sure the item still exists in the list
  req(shinypal_env$intermediate_list[[name]])
  shinypal_env$intermediate_list[[name]]
}

#' @title Get the next workflow step index
#' @description
#'   Returns a unique, monotonically increasing index for a new workflow step.
#'   Each call increments a server-side counter. The counter is initialized by
#'   [shinypal_setup()] and is deliberately never reset while the session is
#'   running.
#' @returns A single positive integer to use as the new step's index.
#' @examples
#' \dontrun{
#' ind <- next_step_index()
#' }
#' @family workflow steps
#' @export
next_step_index <- function() {
  shinypal_env <- check_setup()
  shinypal_env$step_counter <- shinypal_env$step_counter + 1
  shinypal_env$step_counter
}

#' @title Build a data step's internal id and generated variable name
#' @description
#'   Returns the name shinypal uses both as a data step's stored-dataset id and
#'   as the variable it is assigned in the generated script (set `prefix` in
#'   [shinypal_setup()]). A module should pass this as the `varname` of its
#'   [shinymeta::metaReactive2()] so the emitted variable name matches the id
#'   shinypal stores and renames.
#' @param ind The index of the step.
#' @returns A length-1 character string, the prefix followed by `ind`
#'   (e.g., `"data_1"`).
#' @examples
#' \dontrun{
#' # inside a module's add-step observer, after shinypal_setup()
#' step_varname(ind)
#' }
#' @family workflow steps
#' @export
step_varname <- function(ind) {
  shinypal_env <- check_setup()
  paste0(shinypal_env$prefix, ind)
}

clear_workflow <- function() {
  shinypal_env <- check_setup()
  # forget cached formatting so the cache doesn't outlive the workflow
  shinypal_env$fmt_cache <- new.env(parent = emptyenv())
  shinypal_env$report_list(tagList())
  shinypal_env$code_chain(list())
  shinypal_env$libraries_chain(list())
  shinypal_env$ec_subs(list())
  for (name in names(reactiveValuesToList(shinypal_env$intermediate_list))) {
    shinypal_env$intermediate_list[[name]] <- NULL
  }
  for (name in names(reactiveValuesToList(shinypal_env$include_files))) {
    shinypal_env$include_files[[name]] <- NULL
  }
  for (name in names(reactiveValuesToList(shinypal_env$var_names))) {
    shinypal_env$var_names[[name]] <- NULL
  }
  # stop every remaining step's observers and outputs
  for (step_name in union(names(shinypal_env$step_observers),
                          names(shinypal_env$step_outputs))) {
    release_step(sub("^step_", "", step_name))
  }
}

# Record an observer created for step `ind` so release_step() can destroy it
# when the step is removed; returns the observer invisibly
#' @keywords internal
#' @noRd
track_step_observer <- function(ind, obs) {
  shinypal_env <- check_setup()
  step_name <- paste0("step_", ind)
  shinypal_env$step_observers[[step_name]] <-
    c(shinypal_env$step_observers[[step_name]], list(obs))
  invisible(obs)
}

# Record an output id created for step `ind` so release_step() can drop it
#' @keywords internal
#' @noRd
track_step_output <- function(ind, output_id) {
  shinypal_env <- check_setup()
  step_name <- paste0("step_", ind)
  shinypal_env$step_outputs[[step_name]] <-
    union(shinypal_env$step_outputs[[step_name]], output_id)
  invisible(output_id)
}

# Destroy the observers and outputs recorded for step `ind`, so a removed step
# stops reacting and its closures (cached data, plots) can be garbage collected
#' @keywords internal
#' @noRd
release_step <- function(ind) {
  shinypal_env <- check_setup()
  step_name <- paste0("step_", ind)
  for (obs in shinypal_env$step_observers[[step_name]]) obs$destroy()
  # assigning NULL destroys the output's observer
  for (output_id in shinypal_env$step_outputs[[step_name]]) {
    shinypal_env$output[[output_id]] <- NULL
  }
  shinypal_env$step_observers[[step_name]] <- NULL
  shinypal_env$step_outputs[[step_name]] <- NULL
}
