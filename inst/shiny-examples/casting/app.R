library(bslib)
library(shiny)
library(openxlsx2)
library(haven)
library(readODS)
library(readr)
library(dplyr)
library(gt)
library(devtools)

# if (!requireNamespace("REDCapCAST")) {
#   install.packages("REDCapCAST")
# }
# library(REDCapCAST)

## Load merged files for shinyapps.io hosting
if (file.exists(here::here("functions.R"))) {
  source(here::here("functions.R"))
}

server <- function(input, output, session) {
  v <- shiny::reactiveValues(
    file = NULL,
    field.labels = NULL,
    file.ext = NULL
  )

  df <- shiny::reactive({
    shiny::req(input$ds)

    out <- read_input(input$ds$datapath, sheet = input$sheet_n)

    out
  })

  shiny::observe({
    # shiny::req(input$ds)
    v$file.ext <- tolower(tools::file_ext(x = input$ds$datapath))
  })

  ds <- shiny::reactive({
    out <- df()
    if (v$file.ext %in% c("xls", "xlsx", "ods", "csv")) {
      browser()
      if (input$row_labels == "yes") {

        labels <- unlist(out[1, ])
        out <- purrr::map2(out[-1, ], labels, \(col, l) {
          # browser()
          attr(x = col, which = "label") <- l
          col
          # ?set_attr(data = col, attr = l, , overwrite = TRUE)
        }) |>
          dplyr::bind_cols()
      }
      out <- header.row(out)
    }

    # Universal approach to preserve column labels for field labels
    v$field.labels <- out |>
      sapply(function(x) {
        get_attr(x, attr = "label")
      }) |>
      unlist()

    out <- out |>
      ## Parses data with readr functions
      parse_data() |>
      as_logical()
      ## Converts logical to factor, preserving attributes with own function
      # dplyr::mutate(dplyr::across(dplyr::where(is.logical), as_factor))

    if (!is.null(input$factor_vars)) {
      out <- out |>
        dplyr::mutate(
          dplyr::across(
            dplyr::all_of(input$factor_vars),
            as_factor
          )
        )
    }

    if (input$factorize == "yes") {
      out <- out |>
        (\(.x) {
          suppressWarnings(
            numchar2fct(.x)
          )
        })()
    }
    out
  })

  dat <- shiny::reactive({
    out <- ds()
    #
    # if (!is.null(input$factor_vars)) {
    #   out <- out |>
    #     dplyr::mutate(
    #       dplyr::across(
    #         dplyr::all_of(input$factor_vars),
    #         as_factor
    #       )
    #     )
    # }
    #
    # if (input$factorize == "yes") {
    #   out <- out |>
    #     (\(.x) {
    #       suppressWarnings(
    #         numchar2fct(.x)
    #       )
    #     })()
    # }
    out
  })

  shiny::eventReactive(input$load_data, {
    v$file <- "loaded"
  })

  # getData <- reactive({
  #   if(is.null(input$ds$datapath)) return(NULL)
  # })
  # output$uploaded <- reactive({
  #   return(!is.null(getData()))
  # })

  dd <- shiny::reactive({
    shiny::req(input$ds)
    shiny::req(input$row_labels)
    # v$file <- "loaded"
    ds2dd_detailed(
      data = dat(),
      add.auto.id = input$add_id == "yes",
      field.label = v$field.labels,convert.logicals = FALSE,
      metadata = c(
        "field_name",
        "form_name",
        "section_header",
        "field_type",
        "field_label",
        "select_choices_or_calculations",
        "field_note",
        "text_validation_type_or_show_slider_number",
        "text_validation_min",
        "text_validation_max",
        "identifier",
        "branching_logic",
        "required_field",
        "custom_alignment",
        "question_number",
        "matrix_group_name",
        "matrix_ranking",
        "field_annotation"
      )
    )
  })

  output$factor_vars <- shiny::renderUI({
    shiny::req(input$ds)
    selectizeInput(
      inputId = "factor_vars",
      selected = colnames(dat())[sapply(dat(), is.factor)],
      label = "Covariables to format as categorical",
      choices = colnames(dat()),
      multiple = TRUE
    )
  })

  ## Specify ID if necessary
  # output$id_var <- shiny::renderUI({
  #   shiny::req(input$ds)
  #   selectizeInput(
  #     inputId = "id_var",
  #     selected = colnames(dat())[1],
  #     label = "ID variable",
  #     choices = colnames(dat())[-match(colnames(dat()),input$factor_vars)],
  #     multiple = FALSE
  #   )
  # })

  output$data.tbl <- gt::render_gt(
    dd() |>
      cast_data_overview()
  )

  output$meta.tbl <- gt::render_gt(
    dd() |>
      cast_meta_overview()
  )

  # Downloadable csv of dataset ----
  output$downloadData <- shiny::downloadHandler(
    filename = "data_ready.csv",
    content = function(file) {
      readr::write_csv(
        x = purrr::pluck(dd(), "data"),
        file = file,
        na = ""
      )
      # write.csv(purrr::pluck(dd(), "data"), file, row.names = FALSE, na = "")
    }
  )

  # Downloadable csv of data dictionary ----
  output$downloadMeta <- shiny::downloadHandler(
    filename = paste0("REDCapCAST_DataDictionary_", Sys.Date(), ".csv"),
    content = function(file) {
      readr::write_csv(
        x = purrr::pluck(dd(), "meta"),
        file = file,
        na = ""
      )
      # write.csv(purrr::pluck(dd(), "meta"), file, row.names = FALSE, na = "")
    }
  )

  # Downloadable .zip of instrument ----
  output$downloadInstrument <- shiny::downloadHandler(
    filename = paste0("REDCapCAST_instrument", Sys.Date(), ".zip"),
    content = function(file) {
      export_redcap_instrument(
        purrr::pluck(dd(), "meta"),
        file = file,
        record.id = ifelse(input$add_id == "none", NA, names(dat())[1])
      )
    }
  )

  output_staging <- shiny::reactiveValues()

  output_staging$meta <- output_staging$data <- NA

  shiny::observeEvent(input$upload.meta, {
    upload_meta()
  })

  shiny::observeEvent(input$upload.data, {
    upload_data()
  })

  upload_meta <- function() {
    shiny::req(input$uri)

    shiny::req(input$api)

    output_staging$meta <- REDCapR::redcap_metadata_write(
      ds = purrr::pluck(dd(), "meta"),
      redcap_uri = input$uri,
      token = input$api
    ) |>
      purrr::pluck("success")
  }

  upload_data <- function() {
    shiny::req(input$uri)

    shiny::req(input$api)

    output_staging$data <- dd() |>
      apply_factor_labels() |>
      REDCapR::redcap_write(
        redcap_uri = input$uri,
        token = input$api
      ) |>
      purrr::pluck("success")
  }

  output$upload.meta.print <- renderText(output_staging$meta)

  output$upload.data.print <- renderText(output_staging$data)

  output$uploaded <- shiny::reactive({
    if (is.null(v$file)) {
      "no"
    } else {
      "yes"
    }
  })

  shiny::outputOptions(output, "uploaded", suspendWhenHidden = FALSE)

  output$data.load <- shiny::renderText(expr = nrow(dat()))

  # session$onSessionEnded(function() {
  #   # cat("Session Ended\n")
  #   unlink("www",recursive = TRUE)
  # })
}


ui <-
  bslib::page(
    theme = bslib::bs_theme(preset = "united"),
    title = "REDCap database creator",
    bslib::page_navbar(
      title = "Easy REDCap database creation",
      sidebar = bslib::sidebar(
        width = 300,
        shiny::h5("Metadata casting"),
        shiny::fileInput(
          inputId = "ds",
          label = "Upload spreadsheet",
          multiple = FALSE,
          accept = c(
            ".csv",
            ".xls",
            ".xlsx",
            ".dta",
            ".rds",
            ".ods"
          )
        ),
        bslib::accordion(
          open = FALSE,
          multiple = FALSE,
          bslib::accordion_panel(
            title = "Settings",
            icon = shiny::icon("wrench"),
            shiny::numericInput(
              inputId = "sheet_n",
              label = "Select sheet to handle (ignored if not a workbook)",
              value = 1,
              min = 1,
              max = 10,
              step = 1
            ),
            shiny::radioButtons(
              inputId = "row_labels",
              label = "Use first row as readable variable name (field label)?",
              selected = "no",
              inline = TRUE,
              choices = list(
                "Yes" = "yes",
                "No" = "no"
              )
            ),
            shiny::radioButtons(
              inputId = "add_id",
              label = "Add ID, or use first column?",
              selected = "no",
              inline = TRUE,
              choices = list(
                "First column" = "no",
                "Add ID" = "yes",
                "No ID" = "none"
              )
            ),
            shiny::radioButtons(
              inputId = "factorize",
              label = "Factorize variables with few levels?",
              selected = "yes",
              inline = TRUE,
              choices = list(
                "Yes" = "yes",
                "No" = "no"
              )
            ),
            shiny::radioButtons(
              inputId = "specify_factors",
              label = "Specify categorical variables?",
              selected = "no",
              inline = TRUE,
              choices = list(
                "Yes" = "yes",
                "No" = "no"
              )
            ),
            shiny::conditionalPanel(
              condition = "input.specify_factors=='yes'",
              shiny::uiOutput("factor_vars")
            )
          ),
          bslib::accordion_panel(
            title = "Download",
            icon = shiny::icon("download"),
            shiny::h4("Download data for manual upload"),
            shiny::helpText("Look further down for direct upload option"),
            # Button
            shiny::downloadButton(
              outputId = "downloadData",
              label = "Download renamed data"
            ),
            shiny::em("and then"),
            # Button
            shiny::downloadButton(
              outputId = "downloadMeta",
              label = "Download data dictionary"
            ),
            shiny::em("or"),
            shiny::downloadButton(
              outputId = "downloadInstrument",
              label = "Download as instrument"
            )
          ),
          bslib::accordion_panel(
            title = "Upload",
            icon = shiny::icon("upload"),
            shiny::h4("2) Data base upload"),
            shiny::helpText(
              "This tool is usable for now. Detailed instructions are coming."
            ),
            shiny::textInput(
              inputId = "uri",
              label = "URI",
              value = "https://redcap.your.institution/api/"
            ),
            shiny::textInput(
              inputId = "api",
              label = "API key",
              value = ""
            ),
            shiny::helpText(
              "An API key is an access key to the REDCap database. Please",
              shiny::a(
                "see here for directions",
                href = "https://www.iths.org/news/redcap-tip/redcap-api-101/"
              ),
              " to obtain an API key for your project."
            ),
            shiny::actionButton(
              inputId = "upload.meta",
              label = "Upload datadictionary",
              icon = shiny::icon("book-bookmark")
            ),
            shiny::helpText(
              "Please note, that before uploading any real data, put your project
         into production mode."
            ),
            shiny::actionButton(
              inputId = "upload.data",
              label = "Upload data",
              icon = shiny::icon("upload")
            )
          )
        ),
        shiny::br(),
        shiny::br(),
        shiny::p(
          "License: ",
          shiny::a(
            "GPL-3+",
            href = "https://agdamsbo.github.io/REDCapCAST/LICENSE.html"
          )
        ),
        shiny::p(
          shiny::a(
            "Package documentation",
            href = "https://agdamsbo.github.io/REDCapCAST"
          )
        )
      ),
      bslib::nav_panel(
        title = "Intro",
        shiny_descr(),
        # shiny::markdown(readLines("www/SHINYCAST.md")),
        shiny::br(),
        shiny::textOutput(outputId = "data.load")
      ),
      # bslib::nav_spacer(),
      bslib::nav_panel(
        title = "Data preview",
        gt::gt_output(outputId = "data.tbl")
        # shiny::htmlOutput(outputId = "data.tbl", container = shiny::span)
      ),
      bslib::nav_panel(
        title = "Dictionary overview",
        gt::gt_output(outputId = "meta.tbl")
        # shiny::htmlOutput(outputId = "meta.tbl", container = shiny::span)
      ),
      bslib::nav_panel(
        title = "Upload",
        shiny::h3("Meta upload overview"),
        shiny::textOutput(outputId = "upload.meta.print"),
        shiny::h3("Data upload overview"),
        shiny::textOutput(outputId = "upload.data.print")
      )
    )
  )


shiny::shinyApp(ui = ui, server = server)
