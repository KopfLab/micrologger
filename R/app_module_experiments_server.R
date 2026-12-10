# get_ function are all reactive
experiments_server <- function(
  id,
  data,
  sdds,
  get_timezone
) {
  # actual module server
  moduleServer(id, function(input, output, session) {
    # namespace
    ns <- session$ns

    # reactive values =======
    values <- reactiveValues(
      refresh_experiments = 0,
      new_exp_id = NULL,
      current_exp_id = NULL,
      current_exp = NULL,
      current_exp_devices = NULL,
      current_exp_owner = FALSE
    )

    # experiment selection =============

    ## refresh
    observeEvent(input$refresh_experiments, data$refresh_exps())

    ## hide (collapse the experiments accordion panel)
    observeEvent(input$hide_experiments, {
      bslib::accordion_panel_close(id = "accordion", values = "Experiments")
    })

    ## prep experiments for table
    get_experiments_for_table <- reactive({
      # safety checks
      validate(need(
        data$get_experiments(),
        "There are no experiments yet, please add one."
      ))
      # safely call function
      out <- data$get_experiments() |>
        get_experiments_for_table_in_app(
          timezone = get_timezone(),
          user_id = data$get_user_id()
        ) |>
        try_catch_cnds()
      out |> log_cnds(ns = ns)
      return(out$result)
    })

    ## setup experiments selector table
    experiments <- module_selector_table_server(
      "experiments",
      get_data = get_experiments_for_table,
      id_column = "exp_id",
      # row grouping
      extensions = "RowGroup",
      rowGroup = list(dataSrc = 1),
      # make id & category column invisible
      columnDefs = list(
        list(visible = FALSE, targets = 0:1)
      ),
      selection = "single",
      # view & scrolling
      paging = FALSE,
      dom = "ft"
    )

    # experiment editing =============

    ## add new experiment
    observeEvent(input$add_experiment, {
      new_exp_id <- data$add_exp()
      if (!is.null(new_exp_id)) {
        values$new_exp_id <- new_exp_id
        experiments$deselect_all()
        data$refresh_exps()
      }
    })

    ## reload table --> select new experiment if there is one
    observeEvent(experiments$is_table_reloaded(), {
      req(values$new_exp_id)
      data$load_screen("configuration")
      experiments$select_rows(values$new_exp_id)
      values$new_exp_id <- NULL
    })

    ## compare experiments (multi-selection) toggle
    observeEvent(input$compare_experiments, {
      compare <- !data$is_compare_mode()
      data$set_compare_mode(compare)
      experiments$set_selection_mode(if (compare) "multiple" else "single")
      updateActionButton(
        session,
        "compare_experiments",
        label = if (compare) "Single" else "Compare",
        icon = icon(if (compare) "1" else "layer-group")
      )
      shinyjs::html(
        "experiments_footer",
        if (compare) {
          "Select the experiments you want to compare."
        } else {
          "Select the experiment you want to work with or add a new experiment."
        }
      )
    })

    ## compare mode for client side conditions (e.g. plot options)
    output$compare_mode <- reactive(data$is_compare_mode())
    outputOptions(output, "compare_mode", suspendWhenHidden = FALSE)

    ## change group
    observeEvent(data$get_group(), {
      # unselect experiments
      if (experiments$table_exists()) {
        experiments$deselect_all()
      }
    })

    ## show/load/hide experiment box (controls order of operations with priority)
    observe(
      {
        if (!data$has_exp_loaded()) shinyjs::hide("experiment_box")
      },
      priority = 100
    )
    observe(
      {
        data$load_exp(experiments$get_selected_ids())
        isolate({
          if (data$has_exp_loaded()) {
            # these will only run if the correct screen is selected
            data$get_exp_devices_links()
            data$get_exp_devices_info()
            data$get_logs()
          }
        })
      },
      priority = 50
    )
    observe(
      if (data$has_exp_loaded()) shinyjs::show("experiment_box"),
      priority = -100
    )

    ## generate experiment tabset
    output$experiment_tabset <- renderUI({
      req(data$has_exp_loaded())
      # comparing experiments: only the data tab is available
      only_data <- data$has_multiple_exps_loaded()
      bslib::navset_card_pill(
        id = ns("tabset"),
        selected = if (only_data) {
          "data"
        } else if (data$is_owner_or_admin() && data$is_unnamed()) {
          "configuration"
        } else if (data$is_owner_or_admin()) {
          isolate(data$get_screen())
        } else {
          "data"
        },
        # documentation help link for the current tab (pinned far left, with a
        # spacer on either side of the pills to keep the tabs centered)
        bslib::nav_item(uiOutput(ns("tab_help"))),
        bslib::nav_spacer(),
        bslib::nav_panel(
          value = "data",
          "Data",
          # keep the plot options from the previous experiment
          logs_plot_ui(
            ns("logs_plot"),
            options = logs$get_plot_options(),
            compare_output_id = ns("compare_mode")
          )
        ),
        if (!only_data && data$is_owner_or_admin()) {
          generate_experiment_configuration_ui(
            ns = ns,
            exp = data$get_current_exp()
          )
        },
        if (!only_data && data$is_owner_or_admin()) {
          generate_device_control_ui(ns = ns)
        },
        bslib::nav_spacer()
      ) |>
        div(class = "centered-pills") |>
        bslib::as_fill_carrier()
    })

    ## documentation help link for the currently selected tab
    output$tab_help <- renderUI({
      tab <- input$tabset
      if (is.null(tab)) tab <- "data"
      url <- switch(
        tab,
        "data" = "https://github.com/KopfLab/micrologger/wiki/Data-Visualization",
        "configuration" = "https://github.com/KopfLab/micrologger/wiki/Experiment-Configuration",
        "device_ctrl" = "https://github.com/KopfLab/micrologger/wiki/Device-Control",
        "https://github.com/KopfLab/micrologger/wiki"
      )
      ml_help_link(
        url,
        label = "Help",
        tooltip = "Open the documentation for this tab",
        class = "btn btn-default",
        style = "border: 0;"
      )
    })

    ## update experiment tab
    observeEvent(
      input$tabset,
      {
        data$load_screen(input$tabset)
      },
      priority = 1000
    )

    ## save name
    observeEvent(input$exp_name_save, {
      log_info(ns = ns, user_msg = "Saving experiment name")
      data$save_exp(name = input$exp_name)
    })

    ## save description
    observeEvent(input$exp_desc_save, {
      log_info(ns = ns, user_msg = "Saving experiment description")
      data$save_exp(description = input$exp_desc)
    })

    ## save notes
    observeEvent(input$exp_notes_save, {
      log_info(ns = ns, user_msg = "Saving experiment notes")
      data$save_exp(notes = input$exp_notes)
    })

    ## start recording
    observeEvent(input$start_recording, {
      data$start_exp_recording()
    })

    ## stop recording
    observeEvent(input$stop_recording, {
      data$stop_exp_recording()
    })

    ## archive
    observeEvent(input$archive, {
      data$archive_exp()
    })

    ## delete: require the user to retype the experiment name to confirm
    delete_confirm_text <- reactiveVal(NULL)
    observeEvent(input$delete_experiment, {
      exp <- data$get_current_exp()
      has_name <-
        !is.null(exp) && nrow(exp) > 0 && !is.na(exp$name) && nzchar(exp$name)
      confirm_text <- if (has_name) exp$name else as.character(exp$exp_id)
      exp_display <- if (has_name) {
        sprintf("“%s”", exp$name)
      } else {
        sprintf("experiment #%s", exp$exp_id)
      }
      delete_confirm_text(confirm_text)
      showModal(modalDialog(
        title = "Delete experiment?",
        tags$p(
          "Are you sure you want to delete ",
          tags$strong(exp_display),
          " and all of its data?"
        ),
        tags$p(
          tags$strong(
            style = "color: #ff0000;",
            "This cannot be undone."
          )
        ),
        tags$p(
          "To confirm, type ",
          tags$strong(confirm_text),
          " below and click “Delete experiment”."
        ),
        textInput(
          ns("delete_confirm_name"),
          label = NULL,
          placeholder = "Experiment name"
        ),
        footer = tagList(
          modalButton("Cancel"),
          actionButton(
            ns("confirm_delete_experiment"),
            "Delete experiment",
            icon = icon("trash"),
            class = "btn-danger"
          ) |>
            shinyjs::disabled()
        ),
        easyClose = TRUE
      ))
    })

    ## only enable the confirm button when the typed name matches exactly
    observeEvent(
      input$delete_confirm_name,
      shinyjs::toggleState(
        "confirm_delete_experiment",
        condition = identical(
          trimws(input$delete_confirm_name),
          delete_confirm_text()
        )
      ),
      ignoreNULL = FALSE
    )

    observeEvent(input$confirm_delete_experiment, {
      # safety net in case the disabled state was bypassed
      req(identical(trimws(input$delete_confirm_name), delete_confirm_text()))
      removeModal()
      data$delete_exp()
      # the experiment is gone; clear the selection so the details view hides
      if (experiments$table_exists()) {
        experiments$deselect_all()
      }
    })

    # experiment devices =========

    ## prep experiment devices for table
    get_experiment_devices_for_table <- reactive({
      req(data$has_exp_loaded())
      validate(need(
        data$get_exp_devices_info(),
        "No devices are linked to this experiment yet. Link a device."
      ))
      # safely call function
      out <- data$get_exp_devices_info() |>
        get_experiment_devices_for_table_in_app(
          timezone = get_timezone(),
          user_id = data$get_user_id()
        ) |>
        try_catch_cnds()
      out |> log_cnds(ns = ns)
      return(out$result)
    })

    ## setup experiment devices selector table
    experiment_devices <- module_selector_table_server(
      "experiment_devices",
      get_data = get_experiment_devices_for_table,
      id_column = "core_id",
      # make id column invisible
      columnDefs = list(
        list(visible = FALSE, targets = 0)
      ),
      selection = "single",
      auto_reselect = FALSE,
      paging = FALSE,
      dom = "ft",
      no_data_message = "No devices are linked to this experiment yet. Link a device."
    )

    ## refresh experiment devices
    observeEvent(input$refresh_experiment_devices, {
      data$refresh_exp_devices()
    })

    ## button availability
    observeEvent(
      experiment_devices$get_selected_ids(),
      {
        # load the experiment device
        data$load_exp_device(experiment_devices$get_selected_ids())

        # disable if nothing is loaded
        if (!data$has_exp_loaded()) {
          shinyjs::disable("link_devices")
          shinyjs::disable("unlink_device")
          shinyjs::disable("claim_device")
          shinyjs::disable("release_device")
          shinyjs::disable("upload_data")
          shinyjs::hide("device_label_div")
          return()
        }

        # upload data (any time a device is selected)
        shinyjs::toggleState(
          "upload_data",
          condition = data$has_exp_devices_selected()
        )

        # link device
        shinyjs::toggleState(
          "link_devices",
          condition = !data$is_exp_recording()
        )

        # label input
        exp_device_selected <- !is_empty(experiment_devices$get_selected_ids())
        if (data$has_exp_devices_selected()) {
          updateTextInput(
            inputId = "device_label",
            value = data$get_selected_exp_device()$label
          )
          shinyjs::show("device_label_div")
        } else {
          shinyjs::hide("device_label_div")
        }

        # nothing selected or recording?
        if (!data$has_exp_devices_selected() || data$is_exp_recording()) {
          shinyjs::disable("unlink_device")
          shinyjs::disable("claim_device")
          shinyjs::disable("release_device")
          return()
        }
        shinyjs::enable("unlink_device") # always available whether device is claimed or unclaimed
        control_exp_id <- data$get_selected_exp_device()$control_exp_id
        shinyjs::toggleState("claim_device", condition = is.na(control_exp_id))
        shinyjs::toggleState(
          "release_device",
          condition = !is.na(control_exp_id) &&
            data$get_current_exp()$exp_id == control_exp_id
        )
      },
      ignoreNULL = FALSE
    )

    ## update label
    observeEvent(input$device_label_save, {
      data$save_exp_device_label(input$device_label)
    })

    ## claim device
    observeEvent(input$claim_device, {
      data$claim_device()
    })

    ## free device
    observeEvent(input$release_device, {
      data$release_device()
    })

    ## unlink device
    observeEvent(input$unlink_device, {
      data$unlink_device()
      experiment_devices$deselect_all()
    })

    # upload offline data ===========

    ## the checked upload (records + summary), NULL if nothing valid is selected
    upload <- reactiveVal(NULL)

    ## upload modal
    observeEvent(input$upload_data, {
      upload(NULL)
      device <- data$get_selected_exp_device()
      showModal(modalDialog(
        title = sprintf("Upload data for %s", device$core_name),
        tags$p(
          "Select the data bursts file (.json) downloaded from this device with the SDDS browser.",
          "Only data recorded during this experiment's recording periods is added,",
          "data that is already stored is not added again (uploading the same file twice is safe)."
        ),
        fileInput(
          ns("upload_file"),
          label = NULL,
          accept = c(".json", "application/json"),
          width = "100%"
        ),
        uiOutput(ns("upload_summary")),
        footer = tagList(
          modalButton("Cancel"),
          actionButton(
            ns("confirm_upload"),
            "Upload",
            icon = icon("upload"),
            class = "btn-primary"
          ) |>
            shinyjs::disabled()
        ),
        easyClose = TRUE
      ))
    })

    ## check the selected file (nothing is changed in the database)
    observeEvent(input$upload_file, {
      upload(data$check_device_data_upload(input$upload_file$datapath))
      shinyjs::toggleState(
        "confirm_upload",
        condition = !is.null(upload()) &&
          upload()$summary$new + upload()$summary$existing > 0
      )
    })

    ## what the upload would do
    output$upload_summary <- renderUI({
      req(upload())
      x <- upload()$summary
      tz <- get_timezone()
      tags$div(
        tags$p(
          sprintf(
            "%d records from %s to %s:",
            x$total,
            format(lubridate::with_tz(x$from, tz), "%Y-%m-%d %H:%M"),
            format(lubridate::with_tz(x$to, tz), "%Y-%m-%d %H:%M %Z")
          )
        ),
        tags$ul(
          tags$li(tags$strong(x$new), " new records will be added"),
          if (x$existing > 0) {
            tags$li(
              tags$strong(x$existing),
              " records are already stored and will be added to this experiment"
            )
          },
          if (x$linked > 0) {
            tags$li(tags$strong(x$linked), " records are already in this experiment")
          },
          if (x$outside > 0) {
            tags$li(
              tags$strong(x$outside),
              " records are outside the recording periods and will be skipped"
            )
          }
        ),
        if (x$new + x$existing == 0) tags$p(tags$strong("There is nothing to upload."))
      )
    })

    ## run the upload
    observeEvent(input$confirm_upload, {
      req(upload())
      removeModal()
      data$upload_device_data(upload()$records)
      upload(NULL)
    })

    # unlinked devices ===========

    ## prep unlinked devices for table
    get_unlinked_devices_for_table <- reactive({
      req(data$has_exp_loaded())
      req(data$get_unlinked_devices())
      # safely call function
      out <- data$get_unlinked_devices() |>
        get_unlinked_devices_for_table_in_app(
          timezone = get_timezone(),
          user_id = data$get_user_id(),
          only_available = input$unlinked_only_available
        ) |>
        try_catch_cnds()
      out |> log_cnds(ns = ns)
      return(out$result)
    })

    ## setup unlinked devices selector table
    unlinked_devices <- module_selector_table_server(
      "unlinked_devices",
      get_data = get_unlinked_devices_for_table,
      id_column = "core_id",
      # make id column invisible
      columnDefs = list(
        list(visible = FALSE, targets = 0)
      ),
      auto_reselect = FALSE,
      paging = FALSE,
      dom = "ft",
      no_data_message = "There are no devices that are not already linked to this experiment."
    )

    ## unlinked evices modal
    unlinked_devices_modal <- modalDialog(
      title = h3("Link devices to experiment"),
      bslib::card(
        full_screen = TRUE,
        class = "border-0",
        min_height = 300,
        module_selector_table_ui(ns("unlinked_devices")),
        div(
          class = "d-flex justify-content-center",
          checkboxInput(
            ns("unlinked_only_available"),
            "Show \"not in use\" only",
            value = FALSE
          ) |>
            add_tooltip(
              "Only show devices that are not in use by any experiment."
            )
        )
      ),
      footer = tagList(
        actionButton(
          ns("modal_add_device"),
          "Link devices",
          icon = icon("link"),
          style = "border: 0;"
        ) |>
          add_tooltip(
            "Link the selected device(s) to this experiment and try to put the experiment in control of them."
          ) |>
          shinyjs::disabled(),
        modalButton("Close")
      ),
      easyClose = TRUE,
      size = "l"
    )

    ## trigger modal
    observeEvent(input$link_devices, {
      data$refresh_unlinked_devices()
      showModal(unlinked_devices_modal)
    })

    ## react to unlinked device selection
    selected_unlinked <- reactiveVal(c())
    observeEvent(
      unlinked_devices$get_selected_ids(),
      {
        # update button
        shinyjs::toggleState(
          "modal_add_device",
          condition = !is_empty(unlinked_devices$get_selected_ids())
        )
        updateActionButton(
          inputId = "modal_add_device",
          label = format_inline(
            "Link {length(unlinked_devices$get_selected_ids())} device{?s}"
          )
        )
        # warn about unclaimable devices
        newly_selected <- setdiff(
          unlinked_devices$get_selected_ids(),
          selected_unlinked()
        )
        if (!is_empty(newly_selected)) {
          device <- data$get_unlinked_devices() |>
            filter(core_id == newly_selected)
          if (!is.na(device$control_exp_id)) {
            log_warning(
              ns = ns,
              user_msg = sprintf("Cannot control %s", device$core_name),
              warning = "This device is currently in use by another experiment. You can link it to your experiment but will not be able to control it."
            )
          }
        }
        selected_unlinked(unlinked_devices$get_selected_ids())
      },
      ignoreNULL = FALSE
    )

    ## trigger save
    observeEvent(input$modal_add_device, {
      removeModal()
      data$link_and_claim_devices(unlinked_devices$get_selected_ids())
    })

    # device control is handled by the sdds module: the quick actions are
    # defined in ml_quick_actions() and passed to sddsParticle::sdds_server()
    # in the app server, which wires the buttons and gates them on selection

    # logs ========
    logs <- logs_plot_server("logs_plot", data)

    # return functions ========
    list(
      # select (and load) a newly created experiment once the list is refreshed
      open_new_experiment = function(exp_id) {
        values$new_exp_id <- exp_id
        experiments$deselect_all()
        data$refresh_exps()
      }
    )
  })
}
