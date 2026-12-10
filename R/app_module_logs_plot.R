# get_ function are all reactive
logs_plot_server <- function(
  id,
  data
) {
  # actual module server
  moduleServer(id, function(input, output, session) {
    # namespace
    ns <- session$ns

    # reactive values  ====
    zoom_factor <- 2 # zoom in and out factor with each click
    zoom_move <- 0.5 # sideways move interval
    values <- reactiveValues(
      valid_plot = FALSE,
      refresh_data_plot = NULL,
      plot_placeholder = NULL,
      zoom_stack = list(list(zoom = NULL, x_min = NULL, x_max = NULL))
    )

    # DATA ===========

    ## fetch data ====
    observeEvent(input$fetch_data, {
      data$refresh_logs()
      data$get_logs()
      shinyjs::show("traces_box")
      shinyjs::show("groups_box")
      shinyjs::show("options_box")

      # refresh existing plot
      if (values$valid_plot) {
        refresh_plot()
      }
    })

    ## reset cache ====

    observeEvent(input$reset_cache, {
      ml_clear_logs_cache()
      log_success(ns = ns, user_msg = "Cache cleared.")
    })

    ## devices ============

    ## devices of all loaded experiments
    get_log_devices <- reactive({
      req(data$has_exp_loaded())
      logs <- data$get_logs()
      if (is.null(logs)) {
        return(NULL)
      }
      out <- logs |>
        ml_summarize_log_devices() |>
        try_catch_cnds()
      out |> log_cnds(ns = ns)
      return(out$result)
    })

    ## device selection: one popover button per experiment with a checkbox for
    ## each of its devices (+ show/hide all buttons). The selection of each
    ## experiment is kept in `device_selection` (keyed by exp_id), experiments
    ## without a selection (newly selected) count as all devices selected.
    ## Changes only take effect with the next (Re)plot.
    device_selection <- reactiveValues()
    device_input_id <- function(exp_id) paste0("devices_", exp_id)

    # forget the selection of experiments that are no longer loaded so they
    # start with all devices selected again when they are selected again
    observeEvent(
      data$get_current_exp_ids(),
      {
        loaded <- as.character(data$get_current_exp_ids())
        for (key in setdiff(names(device_selection), loaded)) {
          device_selection[[key]] <- NULL
        }
      },
      ignoreNULL = FALSE
    )

    # the selected devices (data frame with exp_id and device columns)
    get_selected_devices <- reactive({
      devices <- get_log_devices()
      if (is.null(devices)) {
        return(tibble(exp_id = integer(), device = character()))
      }
      devices |>
        filter(
          .by = "exp_id",
          .data$device %in%
            (device_selection[[as.character(.data$exp_id[1])]] %||%
              .data$device)
        ) |>
        select("exp_id", "device")
    })

    # experiment button label (shortened experiment name)
    get_exp_button_label <- function(exp_id, name, max_chars = 10L) {
      if (is.na(name) || !nzchar(name)) {
        return(paste0("#", exp_id))
      }
      if (nchar(name) > max_chars) {
        name <- paste0(substr(name, 1L, max_chars - 1L), "…")
      }
      return(name)
    }

    # the device selection buttons ("Devices" for a single experiment, the
    # experiment names when comparing experiments)
    output$device_buttons <- renderUI({
      devices <- get_log_devices()
      if (is.null(devices) || nrow(devices) == 0) {
        return(NULL)
      }
      compare <- data$is_compare_mode()
      exps <- data$get_current_exps() |>
        filter(.data$exp_id %in% devices$exp_id)
      buttons <- lapply(seq_len(nrow(exps)), function(i) {
        exp_id <- exps$exp_id[i]
        name <- exps$name[i]
        input_id <- device_input_id(exp_id)
        exp_devices <- devices |> filter(.data$exp_id == !!exp_id)
        bslib::popover(
          actionButton(
            ns(paste0(input_id, "_trigger")),
            if (compare) get_exp_button_label(exp_id, name) else "Devices",
            icon = icon("caret-down")
          ),
          title = if (is.na(name) || !nzchar(name)) {
            sprintf("Experiment #%s", exp_id)
          } else {
            name
          },
          div(
            style = "min-width: 10rem;",
            div(
              class = "d-flex gap-1 mb-2",
              actionButton(
                ns(paste0(input_id, "_show")),
                "Show",
                class = "btn-sm btn-outline-success flex-fill"
              ),
              actionButton(
                ns(paste0(input_id, "_hide")),
                "Hide",
                class = "btn-sm btn-outline-danger flex-fill"
              )
            ),
            checkboxGroupInput(
              ns(input_id),
              label = NULL,
              choices = stats::setNames(
                exp_devices$device,
                exp_devices$label_device
              ),
              selected = isolate(device_selection[[as.character(exp_id)]]) %||%
                exp_devices$device
            )
          ),
          # default click trigger: stays open (with an X close button) until
          # closed, the trigger is clicked again, or the user clicks elsewhere
          # (see device_popover_close_script())
          options = list(customClass = "ml-device-popover")
        )
      })
      span(class = "ml-device-buttons d-inline-flex flex-wrap gap-2", buttons)
    })

    # observers for the device selection of each experiment (created once per
    # experiment the first time its devices are available)
    device_observers <- character(0)
    observeEvent(get_log_devices(), {
      exp_ids <- as.character(unique(get_log_devices()$exp_id))
      for (new_key in setdiff(exp_ids, device_observers)) {
        local({
          key <- new_key
          input_id <- device_input_id(key)
          get_exp_devices <- function() {
            devices <- isolate(get_log_devices())
            devices$device[as.character(devices$exp_id) == key]
          }
          # checkbox changes (NULL = nothing checked)
          observeEvent(
            input[[input_id]],
            device_selection[[key]] <- input[[input_id]] %||% character(0),
            ignoreNULL = FALSE,
            ignoreInit = TRUE
          )
          # show all
          observeEvent(
            input[[paste0(input_id, "_show")]],
            {
              all_devices <- get_exp_devices()
              updateCheckboxGroupInput(
                session,
                input_id,
                selected = all_devices
              )
              device_selection[[key]] <- all_devices
            },
            ignoreInit = TRUE
          )
          # hide all
          observeEvent(
            input[[paste0(input_id, "_hide")]],
            {
              updateCheckboxGroupInput(
                session,
                input_id,
                selected = character(0)
              )
              device_selection[[key]] <- character(0)
            },
            ignoreInit = TRUE
          )
        })
        device_observers <<- c(device_observers, new_key)
      }
    })

    ## traces ==========

    ## get traces
    get_log_traces_for_table <- reactive({
      req(data$has_exp_loaded())
      validate(need(data$get_logs(), "No logs available."))
      out <- data$get_logs() |>
        ml_summarize_logs() |>
        # combine across experiments
        summarize(
          .by = c("path", "parent", "variable", "var_w_units"),
          n = sum(.data$n)
        ) |>
        arrange(.data$parent, .data$variable) |>
        mutate(records = numbers_to_text(.data$n)) |>
        select(
          "path",
          "category" = "parent",
          "Variable" = "var_w_units",
          "Records" = "records",
          "n"
        ) |>
        try_catch_cnds()
      out |> log_cnds(ns = ns)
      return(out$result)
    })

    ## traces selector table
    log_traces <- module_selector_table_server(
      "log_traces",
      get_data = get_log_traces_for_table,
      id_column = "path",
      # row grouping
      extensions = "RowGroup",
      rowGroup = list(dataSrc = 1),
      # make path & category & n columns invisible, sort records by n
      columnDefs = list(
        list(visible = FALSE, targets = c(0:1, 4)),
        list(orderData = 4, targets = 3)
      ),
      paging = FALSE,
      dom = "ft"
    )

    ## auto-select traces when an experiment is loaded: the first experiment
    ## starts with the OD reading, switching to other experiment(s) keeps the
    ## previously selected traces (those that exist in the new experiment(s),
    ## falling back to the OD reading if none of them do)
    default_trace_paths <- "sensor.reading.OD"
    # identifies the set of loaded experiments
    get_exps_key <- function() {
      paste(sort(data$get_current_exp_ids()), collapse = ",")
    }
    traces_selected_for_exp <- reactiveVal(NULL)
    last_trace_selection <- reactiveVal(NULL)

    # remember the trace selection (only once the selection for the current
    # experiment has been established so that the clean up of selections when
    # switching experiments doesn't overwrite it)
    observeEvent(
      log_traces$get_selected_ids(),
      {
        if (
          identical(
            traces_selected_for_exp(),
            isolate(get_exps_key())
          )
        ) {
          last_trace_selection(log_traces$get_selected_ids())
        }
      },
      ignoreNULL = FALSE
    )

    observeEvent(log_traces$is_table_reloaded(), {
      exps_key <- get_exps_key()
      if (!identical(traces_selected_for_exp(), exps_key)) {
        all_ids <- log_traces$get_all_ids()
        ids <- intersect(last_trace_selection(), all_ids)
        if (is_empty(ids)) {
          ids <- intersect(default_trace_paths, all_ids)
        }
        log_traces$select_rows(ids = ids)
        traces_selected_for_exp(exps_key)
        last_trace_selection(ids)
        # plot right away (unless comparing experiments, then the user first
        # picks all experiments of interest and then plots with (Re)plot)
        if (!data$is_compare_mode()) {
          refresh_plot()
        }
      }
    })

    # PLOT ===========

    ## reset =============

    observe({
      data$has_exp_loaded()
      data$get_current_exp_ids()
      data$get_timezone()
      log_debug(ns = ns, "resetting plot")
      isolate({
        values$valid_plot <- FALSE
        values$zoom_stack <- list(list(zoom = NULL, x_min = NULL, x_max = NULL))
        # comparing experiments: don't plot until the user hits (Re)plot
        refresh_plot(
          placeholder = if (data$is_compare_mode()) {
            "Select all experiments to compare\nthen press (Re)plot"
          }
        )
      })
    })

    ## overlaid experiments only make sense with a duration time axis
    observeEvent(input$exp_layout, {
      if (input$exp_layout == "overlay" && input$time_axis != "duration") {
        updateRadioButtons(session, "time_axis", selected = "duration")
      }
    })

    ## reset zoom stack
    observeEvent(input$time_axis, {
      values$zoom_stack <- list(list(zoom = NULL, x_min = NULL, x_max = NULL))
    })

    ## zoom & download buttons
    # note: the plot UI is re-rendered (with these buttons disabled) whenever a
    # different experiment is loaded so the state is (re)applied both when the
    # plot validity changes AND whenever the plot is rendered (which only
    # happens once the new UI exists) - otherwise switching between two
    # experiments with valid plots leaves the buttons disabled
    update_plot_buttons <- function() {
      valid <- isolate(values$valid_plot)
      for (
        btn in c(
          "zoom_all",
          "zoom_move_left",
          "zoom_move_right",
          "zoom_back",
          "plot_download-download_dialog",
          "data_download-download_dialog"
        )
      ) {
        shinyjs::toggleState(btn, condition = valid)
      }
    }
    observeEvent(values$valid_plot, update_plot_buttons())

    ## refresh ====

    # @param placeholder if provided, shows this message instead of a plot
    refresh_plot <- function(placeholder = NULL) {
      values$plot_placeholder <- placeholder
      if (is.null(values$refresh_data_plot)) {
        values$refresh_data_plot <- 1
      } else {
        values$refresh_data_plot <- values$refresh_data_plot + 1
      }
    }

    observeEvent(input$plot_refresh, refresh_plot())
    observeEvent(input$traces_refresh, refresh_plot())
    observeEvent(input$groups_refresh, refresh_plot())
    observeEvent(input$options_refresh, refresh_plot())

    ## generate ========

    generate_plot <- eventReactive(values$refresh_data_plot, {
      req(data$has_exp_loaded())
      log_debug(ns = ns, "generating plot")
      this_call <- current_call()
      isolate({
        # placeholder?
        if (!is.null(values$plot_placeholder)) {
          values$valid_plot <- FALSE
          return(get_empty_plot_in_app(
            font_size = input$font_size,
            label = values$plot_placeholder
          ))
        }
        logs <- data$get_logs()
        color_aes <- input$color_aes
        devices <- get_selected_devices()
        # empty plot?
        if (
          is.null(logs) ||
            nrow(logs) == 0 ||
            nrow(devices) == 0 ||
            is_empty(log_traces$get_selected_ids())
        ) {
          values$valid_plot <- FALSE
          return(get_empty_plot_in_app(font_size = input$font_size))
        }
        # zoom
        timescale_lim <- NULL
        if (
          !is.null(get_last_zoom()$x_min) && !is.null(get_last_zoom()$x_max)
        ) {
          timescale_lim <- c(get_last_zoom()$x_min, get_last_zoom()$x_max)
          if (input$time_axis == "datetime") {
            timescale_lim <- as.POSIXct(timescale_lim)
          }
        }

        # generate plot
        out <-
          logs |>
          get_logs_plot_in_app(
            devices = devices,
            # experiments side-by-side (unless overlaid in compare mode)
            panel_exps = !(data$is_compare_mode() &&
              identical(input$exp_layout, "overlay")),
            filter_paths = log_traces$get_selected_ids(),
            timescale = input$time_axis,
            timescale_lim = timescale_lim,
            color = if (is.na(color_aes) || color_aes == "NA") {
              NULL
            } else {
              !!sym(color_aes)
            },
            show_points = input$show_points,
            show_error_range = input$show_errors,
            text_size = input$font_size,
            legend_position = input$legend_position
          ) |>
          try_catch_cnds()
        # report errors
        out |> log_cnds(ns = ns)
        values$valid_plot <- !is.null(out$result)
        return(out$result)
      })
    })

    output$data_plot <- renderPlot(
      {
        plot <- generate_plot()
        update_plot_buttons()
        plot
      },
      res = 96
      #height = eventReactive(values$refresh_data_plot, input$plot_height)
    )

    ## zoom ========

    # add to zoom stack
    add_to_zoom_stack <- function(
      zoom,
      x_min,
      x_max,
      update = TRUE,
      only_add_if_new = TRUE
    ) {
      if (missing(zoom)) {
        zoom <- get_last_zoom()$zoom
      }
      if (missing(x_min)) {
        x_min <- get_last_zoom()$x_min
      }
      if (missing(x_max)) {
        x_max <- get_last_zoom()$x_max
      }
      new_zoom <- list(zoom = zoom, x_min = x_min, x_max = x_max)
      if (only_add_if_new && identical(get_last_zoom(), new_zoom)) {
        return(NULL)
      }
      log_debug(
        ns = ns,
        "adding to zoom stack: ",
        zoom,
        " time: ",
        x_min,
        " to ",
        x_max
      )
      values$zoom_stack <- c(values$zoom_stack, list(new_zoom))
      if (update) refresh_plot()
    }

    # load last zoom
    load_last_zoom <- function(update = TRUE) {
      last_element <- length(values$zoom_stack)
      if (last_element > 1) {
        values$zoom_stack[last_element] <- NULL
      }
      if (update) refresh_plot()
    }

    # get current zoom
    get_last_zoom <- function() {
      values$zoom_stack[[length(values$zoom_stack)]]
    }

    # zoom back
    observeEvent(input$zoom_back, load_last_zoom())
    observeEvent(input$data_plot_dblclick, load_last_zoom())
    # zoom whole data set
    observeEvent(input$zoom_all, {
      add_to_zoom_stack(zoom = NULL, x_min = NULL, x_max = NULL)
    })

    # # zoom fit
    # observeEvent(input$zoom_fit, {
    #   add_to_zoom_stack(zoom = NULL)
    # })
    # # zoom in
    # observeEvent(input$zoom_in, {
    #   if (is.null(get_last_zoom()$zoom)) add_to_zoom_stack(zoom = zoom_factor)
    #   else add_to_zoom_stack(zoom = get_last_zoom()$zoom * zoom_factor)
    # })
    # # zoom out
    # observeEvent(input$zoom_out, {
    #   if (is.null(get_last_zoom()$zoom)) add_to_zoom_stack(zoom = 1/zoom_factor)
    #   else add_to_zoom_stack(zoom = get_last_zoom()$zoom/zoom_factor)
    # })

    # time zoom
    observeEvent(input$data_plot_brush, {
      brush <- input$data_plot_brush
      if (!is.null(brush$xmin) && !is.null(brush$xmax)) {
        # convert to seconds
        add_to_zoom_stack(x_min = brush$xmin, x_max = brush$xmax)
      }
    })
    # left right movening
    move_zoom <- function(direction) {
      if (!is.null(get_last_zoom()$x_min) && !is.null(get_last_zoom()$x_max)) {
        add_to_zoom_stack(
          x_min = get_last_zoom()$x_min +
            direction *
              zoom_move *
              (get_last_zoom()$x_max - get_last_zoom()$x_min),
          x_max = get_last_zoom()$x_max +
            direction *
              zoom_move *
              (get_last_zoom()$x_max - get_last_zoom()$x_min)
        )
      }
    }
    observeEvent(input$zoom_move_left, move_zoom(-1))
    observeEvent(input$zoom_move_right, move_zoom(+1))

    # DOWNLOADS ============

    ## download file names: experiment name(s) + current date & time
    get_download_name <- function(ext) {
      isolate({
        get_download_name_in_app(
          exps = data$get_current_exps(),
          timezone = data$get_timezone(),
          ext = ext
        )
      })
    }

    ## plot download ====
    download_handler <- callModule(
      plotDownloadServer,
      "plot_download",
      plot_func = generate_plot,
      filename_func = function() get_download_name(".pdf")
    )

    ## data download ====

    get_logs_for_download <- reactive({
      out <- data$get_logs() |>
        get_logs_for_download_in_app(
          devices = get_selected_devices(),
          filter_paths = log_traces$get_selected_ids()
        ) |>
        try_catch_cnds()
      out |> log_cnds(ns = ns)
      return(out$result)
    })

    data_handler <- callModule(
      dataDownloadServer,
      "data_download",
      data_func = get_logs_for_download,
      filename_func = function() get_download_name(".zip")
    )

    # SUMMARY (not implemented yet) ============
    # switch to bslib package

    # observeEvent(values$valid_plot, {
    #   toggle("summary_box", condition = values$valid_plot)
    #   toggle("data_box", condition = values$valid_plot)
    # })

    # # generate data table & summary =====

    # generate_data_summary <- eventReactive(values$refresh_data_plot, {
    #   logs <- get_plot_data_logs()
    #   if (nrow(logs) > 0) {
    #     logs <- logs |>
    #       ll_summarize_data_logs(
    #         slope_denom_units = "day",
    #         exclude_outliers = !input$show_outliers
    #       )
    #   }
    #   return(logs)
    # })

    # generate_data_table <- eventReactive(values$refresh_data_plot, {
    #   logs <- get_plot_data_logs() |>
    #     select(
    #       datetime,
    #       exp_id,
    #       device_name,
    #       data_key,
    #       data_units,
    #       data_value,
    #       data_sd,
    #       data_n
    #     ) |>
    #     mutate(datetime = format(datetime, "%Y-%m-%d %H:%M:%S"))
    #   return(logs)
    # })

    # # summary table output ====

    # output$summary_table <- renderTable(
    #   {
    #     req(!is.null(input$digits) && is.numeric(input$digits))
    #     summary <- generate_data_summary()
    #     module_message(ns, "debug", "rendering plot data summary table")
    #     if (nrow(summary) > 0) {
    #       summary
    #     } else {
    #       tibble(` ` = "No data.")
    #     }
    #   },
    #   striped = TRUE,
    #   spacing = 'xs',
    #   width = '100%',
    #   align = NULL,
    #   digits = reactive(input$digits)
    # )

    # # data table output =====

    # output$data_table <- DT::renderDataTable({
    #   DT::datatable(
    #     generate_data_table(),
    #     options = list(orderClasses = TRUE, order = list(1, "desc")),
    #     filter = "bottom"
    #   )
    # })

    # return functions =====
    list(
      # current plot options (to restore them when the UI is re-rendered for
      # a different experiment, see logs_plot_ui())
      get_plot_options = function() {
        isolate(list(
          show_errors = input$show_errors,
          show_points = input$show_points,
          time_axis = input$time_axis,
          color_aes = input$color_aes,
          legend_position = input$legend_position,
          font_size = input$font_size,
          exp_layout = input$exp_layout
        ))
      }
    )
  })
}


# @param options list of plot options (as returned by get_plot_options() from
# logs_plot_server()) to start with, defaults are used for any missing ones
# closes open device selection popovers when the user clicks anywhere outside
# of them (the popover content is moved to the body while shown so check the
# bootstrap popover tip, not just the bslib-popover element)
device_popover_close_script <- function() {
  # the X close button: drawn in the popover's text color (the default close
  # button icon is invisible in some themes)
  x_svg <- paste0(
    "url(\"data:image/svg+xml,%3csvg xmlns='http://www.w3.org/2000/svg' ",
    "viewBox='0 0 16 16'%3e%3cpath d='M.293.293a1 1 0 0 1 1.414 0L8 6.586 ",
    "14.293.293a1 1 0 1 1 1.414 1.414L9.414 8l6.293 6.293a1 1 0 0 1-1.414 ",
    "1.414L8 9.414l-6.293 6.293a1 1 0 0 1-1.414-1.414L6.586 8 .293 1.707a1 ",
    "1 0 0 1 0-1.414z'/%3e%3c/svg%3e\")"
  )
  css <- sprintf(
    ".ml-device-popover .btn-close {
      background-image: none !important;
      background-color: var(--bs-popover-body-color, var(--bs-body-color));
      -webkit-mask: %s center / 0.55rem no-repeat;
      mask: %s center / 0.55rem no-repeat;
      filter: none;
      opacity: 0.6;
    }
    .ml-device-popover .btn-close:hover { opacity: 1; }",
    x_svg,
    x_svg
  )
  tagList(tags$style(HTML(css)), tags$script(HTML(
    "
    $(document).on('click', function(e) {
      document.querySelectorAll('.ml-device-buttons bslib-popover')
        .forEach(function(el) {
          if (!el.visible || !el.bsPopover) return;
          var tip = el.bsPopover.tip;
          if (el.triggerElement.contains(e.target) ||
              (tip && tip.contains(e.target))) return;
          el.bsPopover.hide();
        });
    });
    "
  ))) |>
    tags$head() |>
    singleton()
}

# @param compare_output_id the (namespaced) id of the output that is TRUE in
# compare mode, the experiments layout plot option is only shown in this mode
logs_plot_ui <- function(
  id,
  plot_height = 500,
  options = list(),
  compare_output_id = NULL
) {
  ns <- NS(id)

  bslib::layout_sidebar(
    padding = 0,
    device_popover_close_script(),
    # DATA SELECTION =====
    sidebar = bslib::sidebar(
      position = "left",
      width = "400",
      fillable = TRUE,
      bslib::card(
        full_screen = TRUE,
        min_height = 300,
        padding = 0,
        module_selector_table_ui(ns("log_traces"))
      )
    ),
    bslib::layout_sidebar(
      fill = TRUE,
      # PLOT OPTIONS ================
      sidebar = bslib::sidebar(
        position = "right",
        width = "160",
        title = "Plot Options",
        checkboxInput(
          ns("show_errors"),
          "Show errors",
          value = options$show_errors %||% FALSE
        ),
        checkboxInput(
          ns("show_points"),
          "Show points",
          value = options$show_points %||% FALSE
        ),
        #checkboxInput(ns("show_outliers"), "Outliers:", value = TRUE),
        #checkboxInput(ns("overlay_exps"), Overlay Exps:", value = FALSE),
        radioButtons(
          ns("time_axis"),
          "Time axis:",
          choices = c("date & time" = "datetime", "duration" = "duration"),
          selected = options$time_axis %||% "datetime",
          inline = TRUE
        ),
        # experiments layout (only available when comparing experiments)
        if (!is.null(compare_output_id)) {
          conditionalPanel(
            condition = sprintf("output['%s']", compare_output_id),
            selectInput(
              ns("exp_layout"),
              "Experiments:",
              choices = c("side-by-side", "overlay"),
              selected = options$exp_layout %||% "side-by-side"
            )
          )
        },
        selectInput(
          ns("color_aes"),
          "Color:",
          choices = c(
            "None" = NA_character_,
            "Device" = "device",
            "Label" = "label",
            "Label + Device" = "label_device"
          ),
          selected = options$color_aes %||% "label"
        ),
        ## implement linetype and panel (for multi experiment views)
        #   selectInput(
        #     ns("linetype_aes"),
        #     "Linetyep:",
        #     choices = c("None" = NA_character_, "Device" = "device", "Label" = "label"),
        #     selected = NA_character_
        #   ),
        selectInput(
          ns("legend_position"),
          "Legend:",
          choices = c("right", "bottom", "top", "left", "hide"),
          selected = options$legend_position %||% "right"
        ),
        numericInput(
          ns("font_size"),
          "Font Size:",
          value = options$font_size %||% 18,
          min = 6,
          step = 1
        )
      ),

      # PLOT CONTROLS =============
      bslib::card(
        full_screen = TRUE,
        min_height = 300,
        div(
          id = ns("data_plot_actions"),
          # left: data controls + device selection, center: zoom, right: plot
          # and downloads (left and right balance each other to center zoom)
          div(
            class = "d-flex align-items-center gap-2",
            div(
              class = "d-flex flex-wrap align-items-center gap-2",
              style = "flex: 1 1 0;",
              actionButton(
                ns("fetch_data"),
                NULL,
                icon = icon("cloud-download-alt")
              ) |>
                add_tooltip("Fetch the most recent data from the data base."),
              actionButton(
                ns("reset_cache"),
                NULL,
                icon = icon("unlink"),
              ) |>
                add_tooltip(
                  "Reset local cache (only necessary if experiment configuration changed)."
                ),
              uiOutput(ns("device_buttons"), inline = TRUE)
            ),
            div(
              style = "flex: 0 0 auto;",
              actionButton(
                ns("zoom_all"),
                "",
                icon = icon("resize-full", lib = "glyphicon")
              ) |>
                add_tooltip("Show all data") |>
                shinyjs::disabled(),
              actionButton(
                ns("zoom_move_left"),
                "",
                icon = icon("arrow-left")
              ) |>
                add_tooltip("Move back in time") |>
                shinyjs::disabled(),
              actionButton(
                ns("zoom_move_right"),
                "",
                icon = icon("arrow-right")
              ) |>
                add_tooltip("Move forward in time") |>
                shinyjs::disabled(),
              actionButton(
                ns("zoom_back"),
                "",
                icon = icon("rotate-left", verify_fa = FALSE)
              ) |>
                add_tooltip("Revert to previous view") |>
                shinyjs::disabled()
            ),
            div(
              class = "d-flex justify-content-end align-items-center",
              style = "flex: 1 1 0;",
              actionButton(
                ns("plot_refresh"),
                "(Re)plot",
                icon = icon("sync")
              ) |>
                add_tooltip(
                  "Refresh the plot with the selected filters and plot options."
                ),
              spaces(1),
              plotDownloadLink(ns("plot_download"), label = NULL) |>
                shinyjs::disabled(),
              spaces(1),
              dataDownloadLink(ns("data_download"), label = NULL) |>
                shinyjs::disabled()
            )
          )
        ),

        # PLOT ITSELF ===========
        plotOutput(
          ns("data_plot"),
          dblclick = ns("data_plot_dblclick"),
          brush = brushOpts(
            id = ns("data_plot_brush"),
            delayType = "debounce",
            direction = "x",
            resetOnNew = TRUE
          )
        ) |>
          shinycssloaders::withSpinner() |>
          bslib::as_fill_carrier()
      )
    )
  )

  #   # summary box -----
  #   div(
  #     id = ns("summary_box"),
  #     shinydashboard::box(
  #       title = "Summary of Plotted Data",
  #       width = 12,
  #       status = "info",
  #       solidHeader = TRUE,
  #       collapsible = TRUE,
  #       numericInput(
  #         ns("digits"),
  #         label = NULL,
  #         value = 2,
  #         step = 1
  #       ) |>
  #         add_tooltip("Enter number of digits to display."),
  #       tableOutput(ns("summary_table"))
  #     )
  #   ) |>
  #     shinyjs::hidden(),

  #   # data box ----

  #   div(
  #     id = ns("data_box"),
  #     shinydashboard::box(
  #       title = "All Plotted Data",
  #       width = 12,
  #       status = "info",
  #       solidHeader = TRUE,
  #       collapsible = TRUE,
  #       DT::dataTableOutput(ns("data_table"))
  #     )
  #   ) |>
  #     shinyjs::hidden()
  # )
}
