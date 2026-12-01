#' @title Add a step to the report, workflow, and the code chain
#' @description
#'   Registers a single step with shinypal's reactive state. It inserts the
#'   step's panel into the workflow accordion, appends the step's block to
#'   the report, adds the step's quoted code to the code chain used to
#'   assemble the reproducible script, and records any packages the step
#'   needs. When `ec_subs` is supplied, it also registers an expansion-context
#'   substitution so the downloadable script can swap in alternate code (for
#'   example, fully-qualified calls).
#'
#'   Most data-producing steps should instead use [add_shinypal_data_step()],
#'   which wraps this together with the data storage, code output, and selector
#'   boilerplate. Call `add_shinypal_step()` directly for steps that don't fit
#'   that pattern.
#' @param ind The index of the step.
#' @param fun_workflow A function that generates the UI elements for the
#'   workflow.
#' @param fun_report A function that generates the UI elements for the report.
#' @param code_chain_list A list of quoted code bits that will be added to
#'   code_chain().
#' @param libs A character vector of R packages required for this step.
#' @param ec_subs An optional list of length 2, where the first element is a
#'   metaReactive object and the second element is a callback function. This is
#'   used to substitute expansion contexts in the code chain.
#' @returns Called for its side effects and returns `NULL` invisibly. The step
#'   is registered with shinypal's reactive state (its panel is inserted into
#'   the workflow accordion, its block appended to the report, its quoted code
#'   added to the code chain, and its packages recorded), and a remove-button
#'   observer is installed for it. Removing the step destroys the observers and
#'   outputs that shinypal's helpers created for it (such as
#'   [df_select_observe()] and the step's code output); observers or outputs a
#'   module creates on its own are not tracked.
#' @examples
#' \dontrun{
#' # inside a module's server.R, which shinypal_setup() sources with local = TRUE
#' ind <- next_step_index()
#' add_shinypal_step(
#'   ind,
#'   fun_workflow = function(ind) accordion_panel_remove_button(ind, "Head"),
#'   fun_report = function(ind) verbatimTextOutput_copy(ind),
#'   code_chain_list = list(quote(head(mtcars))),
#'   libs = "utils"
#' )
#' }
#' @importFrom shiny observeEvent showNotification insertUI removeUI
#' @importFrom shiny reactiveValuesToList
#' @importFrom rlang check_required
#' @importFrom htmltools div tags HTML
#' @importFrom bslib accordion_panel_insert accordion_panel_open
#' @importFrom bslib accordion_panel_remove
#' @family workflow steps
#' @export
add_shinypal_step <- function(ind, fun_workflow, fun_report,
                              code_chain_list, libs = character(0),
                              ec_subs = NULL) {
  shinypal_env <- check_setup()
  input <- shinypal_env$input
  check_required(ind)
  check_required(fun_workflow)
  check_required(fun_report)
  check_required(code_chain_list)
  check_required(libs)

  colors <- get_colors(ind)

  # add the UI elements to the workflow
  accordion_panel_insert("workflow_accordion", panel = tagList(
    fun_workflow(ind),
    # color this step's header, then scroll the freshly inserted panel into view
    tags$script(HTML(paste0(
      "$('[data-rank-id=step_", ind, "] .accordion-button')",
      ".css('background-color', '", colors$background, "')",
      ".css('color', '", colors$color, "');",
      "(function(){",
      "var item=$('[data-rank-id=step_", ind, "]')[0];if(!item)return;",
      "var reduce=window.matchMedia('(prefers-reduced-motion: reduce)').matches;",
      "var go=function(){item.scrollIntoView(",
      "{behavior:reduce?'auto':'smooth',block:'start'});};",
      "var box=item.querySelector('.accordion-collapse');",
      "if(reduce||!box){requestAnimationFrame(go);return;}",
      "var done=false,finish=function(){if(!done){done=true;go();}};",
      "box.addEventListener('transitionend',function h(e){",
      "if(e.target===box&&e.propertyName==='height'){",
      "box.removeEventListener('transitionend',h);finish();}});",
      "setTimeout(finish,500);",
      "})();"
    )))
  ))
  accordion_panel_open("workflow_accordion", values = paste0("step_", ind))

  # add the UI elements to the report
  tmp_list <- shinypal_env$report_list()
  tmp_list[[paste0("step_", ind)]] <- div(
    id = paste0("report_step_", ind),
    fun_report(ind),
    # scroll this step's report block into view
    tags$script(HTML(paste0(
      "(function(){",
      "var el=document.getElementById('report_step_", ind, "');if(!el)return;",
      "var reduce=window.matchMedia('(prefers-reduced-motion: reduce)').matches;",
      "requestAnimationFrame(function(){",
      "el.scrollIntoView({behavior:reduce?'auto':'smooth',block:'start'});});",
      "})();"
    ))),
    style = paste0("border-left: 5px solid ", colors$background, "; ",
                   "border-radius: 0.375rem;")
  )
  shinypal_env$report_list(tmp_list)
  # insert only this step's block so existing blocks (and their outputs) are
  # left alone
  insertUI("#shinypal_report_steps", where = "beforeEnd",
           ui = tmp_list[[paste0("step_", ind)]])

  # add the code to the code chain
  tmp_list <- shinypal_env$code_chain()
  tmp_list[[paste0("step_", ind)]] <- code_chain_list
  shinypal_env$code_chain(tmp_list)

  # add the packages to the libraries chain
  tmp_list <- shinypal_env$libraries_chain()
  tmp_list[[paste0("step_", ind)]] <-
    lapply(libs, function(lib) call("library", as.symbol(lib)))
  shinypal_env$libraries_chain(tmp_list)

  # add the expansion context substitutions
  if (!is.null(ec_subs)) {
    # check for proper format
    if (length(ec_subs) != 2) {
      stop("ec_subs, if not NULL, must be a list of length 2, where the first ",
           "element is a reactive and the second element is a function.")
    }
    if (!inherits(ec_subs[[1]], "shinymeta_reactive")) {
      stop("Attempted to substitute an object that wasn't a metaReactive",
           call. = FALSE)
    }
    if (!is.function(ec_subs[[2]]) || length(formals(ec_subs[[2]])) != 0) {
      stop("Substitution callback should be a function that takes 0 args",
           call. = FALSE)
    }
    tmp_list <- shinypal_env$ec_subs()
    tmp_list[[paste0("step_", ind)]] <- ec_subs
    shinypal_env$ec_subs(tmp_list)
  }

  # handle removing this step from the report and workflow
  remove_obs <- observeEvent(input[[paste0("remove_step_", ind)]], {
    # refuse to remove a step whose output another step still consumes
    my_dfs <- grep(paste0("_", ind, "$"),
                   names(reactiveValuesToList(shinypal_env$intermediate_list)),
                   value = TRUE)
    dependents <- Filter(function(step_name) {
      if (is.na(step_name)) return(FALSE)
      other_ind <- sub("^step_", "", step_name)
      if (identical(other_ind, as.character(ind))) return(FALSE)
      sel <- input[[paste0("dataset_", other_ind)]]
      !is.null(sel) && sel %in% my_dfs
    }, names(shinypal_env$code_chain()))
    if (length(dependents) > 0) {
      showNotification(
        paste0("Can't remove this step: its data is used by ",
               length(dependents),
               if (length(dependents) > 1) " later steps." else " later step.",
               " Repoint or remove those first."),
        type = "warning"
      )
      return()
    }
    accordion_panel_remove("workflow_accordion",
                           target = paste0("step_", ind))
    removeUI(paste0("#report_step_", ind))
    for (fun in c(shinypal_env$report_list,
                  shinypal_env$code_chain,
                  shinypal_env$libraries_chain,
                  shinypal_env$ec_subs)) {
      tmp_list <- fun()
      tmp_list[[paste0("step_", ind)]] <- NULL
      fun(tmp_list)
    }
    # remove any intermediate objects for this step
    for (name in grep(paste0("_", ind, "$"),
                      names(reactiveValuesToList(
                        shinypal_env$intermediate_list
                      )),
                      value = TRUE)) {
      shinypal_env$intermediate_list[[name]] <- NULL
    }
    # remove included files
    for (name in grep(paste0("_", ind, "$"),
                      names(reactiveValuesToList(shinypal_env$include_files)),
                      value = TRUE)) {
      shinypal_env$include_files[[name]] <- NULL
    }
    # remove any custom name recorded for this step
    for (name in grep(paste0("_", ind, "$"),
                      names(reactiveValuesToList(shinypal_env$var_names)),
                      value = TRUE)) {
      shinypal_env$var_names[[name]] <- NULL
    }
    # stop this step's observers (including this one) and outputs
    release_step(ind)
    # if there are no steps left, clear the workflow as a final precaution
    if (length(shinypal_env$report_list()) == 0) {
      clear_workflow()
    }
  }, ignoreInit = TRUE)
  track_step_observer(ind, remove_obs)
}

#' @title Register a complete data-producing step
#' @description
#'   Convenience wrapper around the boilerplate shared by every step that
#'   produces an intermediate dataset: it stores the data reactive, wires
#'   the data-preview modal, registers the step via [add_shinypal_step()],
#'   and (optionally) keeps the dataset dropdown and column selectors in
#'   sync. A module only supplies the `data` reactive and its UI/report
#'   functions.
#' @param ind The index of the step.
#' @param data A [shinymeta::metaReactive2()] object produced by the step. It
#'   should use `varname = step_varname(ind)` so its generated variable name
#'   matches the stored name.
#' @param fun_workflow A function that generates the UI elements for the
#'   workflow.
#' @param fun_report A function that generates the UI elements for the report.
#' @param libs A character vector of R packages required for this step.
#' @param code_guard An optional zero-argument function evaluated inside the
#'   code output before [get_chunk()]. Use it to surface step-specific
#'   `validate()` messages; plain `req()`s inside `data` already propagate
#'   through [get_chunk()], so simple steps can leave this `NULL`.
#' @param ec_subs An optional list of length 2, where the first element is a
#'   metaReactive object and the second element is a callback function. This is
#'   used to substitute expansion contexts in the code chain.
#' @param select_dataset Whether the step consumes an upstream dataset (and thus
#'   needs a [df_select_observe()] to keep its dataset dropdown current).
#' @param column_ids A character vector of column-selector input ids to keep in
#'   sync via [column_select_observe()] (one per [select_column_input()]).
#' @param rename Whether to render a [varname_input()] text field in the step's
#'   panel (and install [var_name_observe()]) so the user can give this step's
#'   dataset a custom name, used as its label in later selectors and its
#'   variable name in the generated script. Defaults to `TRUE`.
#' @returns Called for its side effects and returns `NULL` invisibly. Stores the
#'   step's data reactive under its [step_varname()] id (e.g. `data_1`), wires
#'   its code output and data-preview modal, registers the step via
#'   [add_shinypal_step()], and (when requested) installs the dataset/column
#'   selector observers and, when `rename = TRUE`, the dataset-rename field and
#'   its observer.
#' @examples
#' \dontrun{
#' # inside a module's server.R
#' ind <- next_step_index()
#' occs <- shinymeta::metaReactive2(varname = step_varname(ind), {
#'   shinymeta::metaExpr(head(mtcars, input[[paste0("n_", ind)]]))
#' })
#' add_shinypal_data_step(
#'   ind, data = occs,
#'   fun_workflow = function(ind) accordion_panel_remove_button(ind, "Subset"),
#'   fun_report = function(ind) verbatimTextOutput_copy(ind)
#' )
#' }
#' @importFrom shiny renderPrint
#' @importFrom rlang expr inject !! check_required
#' @importFrom htmltools tagQuery
#' @family workflow steps
#' @export
add_shinypal_data_step <- function(ind, data,
                                   fun_workflow, fun_report,
                                   libs = character(0), code_guard = NULL,
                                   ec_subs = NULL, select_dataset = FALSE,
                                   column_ids = character(0), rename = TRUE) {
  shinypal_env <- check_setup()
  output <- shinypal_env$output
  # validate that the required args were supplied
  check_required(ind)
  check_required(data)
  check_required(fun_workflow)
  check_required(fun_report)
  # optionally let the user name this step's output dataset: inject a name field
  # into the panel body and install the observer that validates it and records
  # the name
  if (rename) {
    inner_fun_workflow <- fun_workflow
    fun_workflow <- function(ind) {
      q <- tagQuery(inner_fun_workflow(ind))
      anchor <- paste0("#df_modal_", ind)
      if (length(q$find(anchor)$selectedTags()) == 0) {
        anchor <- paste0("#remove_step_", ind)
      }
      q$resetSelected()$find(anchor)$before(varname_input(ind))$allTags()
    }
    var_name_observe(ind)
  }
  # every data step stores its result under step_varname(ind) and previews it
  # the same way
  name <- step_varname(ind)
  set_int_data(data, name)

  # render the step's generated code; run the optional guard first so any
  # step-specific validate() messages show before get_chunk() is reached, and
  # reuse cached formatting so unchanged code isn't re-styled
  output[[paste0("code_", ind)]] <- renderPrint({
    if (!is.null(code_guard)) code_guard()
    print(format_chunk(get_chunk(ind)))
  })
  track_step_output(ind, paste0("code_", ind))

  clip_observe(ind, expr(get_chunk(ind)))
  df_modal_observe(ind, name)

  # register the step with the standard "materialize this step's data" preview
  add_shinypal_step(
    ind, fun_workflow, fun_report,
    list(inject(quote(invisible(get_int_data(!!name)())))),
    libs, ec_subs
  )

  # keep the dataset dropdown and any column selectors up to date
  if (select_dataset) df_select_observe(ind)
  for (id in column_ids) column_select_observe(ind, id)
}

#' @title Register a complete plot-producing step
#' @description
#'   Convenience wrapper around the boilerplate shared by every step that
#'   renders a plot: it assigns the rendered plot to its output slot, renders
#'   the step's generated code, registers the step via [add_shinypal_step()],
#'   and (optionally) keeps the dataset dropdown and column selectors in sync. A
#'   module only supplies the `plot` render and its UI/report functions.
#'
#'   Unlike [add_shinypal_data_step()], a plot step does not store an
#'   intermediate dataset or show a data-preview modal; its result is a figure,
#'   not a selectable data.frame.
#' @param ind The index of the step.
#' @param plot A [shinymeta::metaRender2()] object that renders the plot.
#' @param fun_workflow A function that generates the UI elements for the
#'   workflow.
#' @param fun_report A function that generates the UI elements for the report.
#' @param libs A character vector of R packages required for this step.
#' @param code_guard An optional zero-argument function evaluated inside the
#'   code output before [get_chunk()]. Use it to surface step-specific
#'   `validate()` messages.
#' @param output_prefix The prefix for the plot's output slot, combined with
#'   `ind` to form the id (default `"plot_"`, giving `plot_<ind>`). Must match
#'   the [shiny::plotOutput()] id used in `fun_report` (e.g. `"map_"`).
#' @param select_dataset Whether the step consumes an upstream dataset (and thus
#'   needs a [df_select_observe()] to keep its dataset dropdown current).
#' @param column_ids A character vector of column-selector input ids to keep in
#'   sync via [column_select_observe()] (one per [select_column_input()]).
#' @returns Called for its side effects and returns `NULL` invisibly. Assigns
#'   the rendered plot to `output[[<output_prefix><ind>]]`, renders the step's
#'   generated code, registers the step via [add_shinypal_step()], and (when
#'   requested) installs the dataset/column selector observers.
#' @examples
#' \dontrun{
#' # inside a module's server.R
#' ind <- next_step_index()
#' p <- shinymeta::metaRender2(shiny::renderPlot, {
#'   df <- get_int_data(input[[paste0("dataset_", ind)]])()
#'   shinymeta::metaExpr(plot(df))
#' })
#' add_shinypal_plot_step(
#'   ind, plot = p,
#'   fun_workflow = function(ind) accordion_panel_remove_button(ind, "Plot"),
#'   fun_report = function(ind) shiny::plotOutput(paste0("plot_", ind))
#' )
#' }
#' @importFrom shiny renderPrint
#' @importFrom rlang expr inject !! check_required
#' @family workflow steps
#' @export
add_shinypal_plot_step <- function(ind, plot,
                                   fun_workflow, fun_report,
                                   libs = character(0), code_guard = NULL,
                                   output_prefix = "plot_",
                                   select_dataset = TRUE,
                                   column_ids = character(0)) {
  shinypal_env <- check_setup()
  output <- shinypal_env$output
  # validate that the required args were supplied
  check_required(ind)
  check_required(plot)
  check_required(fun_workflow)
  check_required(fun_report)
  # the rendered plot lives in output[[<output_prefix><ind>]]; the report's
  # plotOutput() and the code chain reference that same slot
  output[[paste0(output_prefix, ind)]] <- plot
  track_step_output(ind, paste0(output_prefix, ind))

  # render the step's generated code; run the optional guard first so any
  # step-specific validate() messages show before get_chunk() is reached, and
  # reuse cached formatting so unchanged code isn't re-styled
  output[[paste0("code_", ind)]] <- renderPrint({
    if (!is.null(code_guard)) code_guard()
    print(format_chunk(get_chunk(ind)))
  })
  track_step_output(ind, paste0("code_", ind))

  clip_observe(ind, expr(get_chunk(ind)))

  # register the step; the code chain renders this step's plot output
  add_shinypal_step(
    ind, fun_workflow, fun_report,
    list(inject(quote(output[[paste0(!!output_prefix, !!ind)]]()))),
    libs
  )

  # keep the dataset dropdown and any column selectors up to date
  if (select_dataset) df_select_observe(ind)
  for (id in column_ids) column_select_observe(ind, id)
}

# Start at purple instead of off-white
# https://cran.r-project.org/web/packages/khroma/vignettes/tol.html#rainbow
#' @importFrom khroma color
rainbow_palette <- color("smooth rainbow")(100, range = c(0.25, 1))

#' @title Generate step colors from a step index
#' @description
#'   Maps a step index to a reproducible accent color (with a readable
#'   foreground color) drawn from the khroma "smooth rainbow" palette, so each
#'   workflow step gets a distinct, stable color for its accordion header and
#'   report border.
#' @param ind The index of the step.
#' @returns A list with two elements: `color`, the foreground color
#'   (`"black"` or `"white"`, chosen for contrast against the background), and
#'   `background`, the accent color as a hex string.
#' @examples
#' get_colors(1)
#' get_colors(2)$background
#' @importFrom grDevices col2rgb
#' @family utilities
#' @export
get_colors <- function(ind) {
  # get last two digits of the index
  digits <- ind %% 100
  # skip 22 colors between each sequential step
  bkgd <- rainbow_palette[(digits * 23) %% 100]
  # determine font color based on luminance
  # https://stackoverflow.com/questions/1855884
  luminance <- c(.299, .587, .114) %*% col2rgb(bkgd) / 255
  col <- if (luminance < 0.5) "white" else "black"
  return(list(color = col, background = bkgd))
}
