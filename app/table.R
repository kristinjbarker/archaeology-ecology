attribute_list <- function(row) {
  tags$dl(lapply(names(row), function(n) {
    value <- as.character(row[[n]])
    tagList(tags$dt(n), tags$dd(if (is.na(value) || value == "") "(Blank)" else value))
  }))
}

step_button <- function(value, label) {
  tags$button(type = "button", "data-step" = value, label)
}

table_fields <- function(records) {
  priority <- c("CL", "EL", "MAT", "UTMt", "YEAR", "OB_SR", "POR")
  priority <- c(priority, intersect(c("Census", "Elk", "Elk_line_m", "Elk_signed_m",
                                     "Deer", "Deer_line_m", "Deer_signed_m"), names(records)))
  c(priority, setdiff(names(records), priority))
}

table_ui <- function(records, has_areas = FALSE) {
  div(id = "drawer",
      div(class = "tableTools",
          if (has_areas) selectInput("tableKind", NULL, c("Observations" = "records",
                                                         "Census areas" = "areas"), selectize = FALSE),
          conditionalPanel("input.tableKind !== 'areas'", class = "recordTools",
          selectInput("searchField", NULL, table_fields(records), selectize = FALSE),
          textInput("search", NULL, placeholder = "Search field or label"),
          checkboxInput("onlyFocus", "This coordinate"),
          actionButton("back", "Previous"), textOutput("pageInfo", inline = TRUE),
          actionButton("forward", "Next")),
          if (has_areas) conditionalPanel("input.tableKind === 'areas'",
            span("Filtered census areas. Click a row to select and zoom.")),
          button("closeTable", "\u00d7", title = "Close table")),
      conditionalPanel("input.tableKind !== 'areas'", class = "scrollTable", uiOutput("rows")),
      if (has_areas) conditionalPanel("input.tableKind === 'areas'", class = "scrollTable",
                                     uiOutput("areaRows")))
}

table_server <- function(input, output, session, records, codes, selected, focus, at_focus) {
  page <- reactiveVal(1L)
  sort_by <- reactiveVal(list(name = NULL, desc = FALSE))
  limit <- 25L
  columns <- table_fields(records)
  query <- debounce(reactive(input$search), 220)
  observeEvent(input$sortField, {
    field <- input$sortField
    req(field %in% columns)
    old <- sort_by()
    sort_by(list(name = field, desc = identical(old$name, field) && !old$desc))
  })
  filtered <- reactive({
    rows <- if (isTRUE(input$onlyFocus)) at_focus() else selected()
    field <- input$searchField
    term <- query()
    if (field %in% columns && nzchar(term)) {
      values <- if (field %in% names(codes)) {
        codes[[field]]$labels[codes[[field]]$index[rows]]
      } else records[[field]][rows]
      rows <- rows[grepl(tolower(term), tolower(values), fixed = TRUE)]
    }
    sort <- sort_by()
    if (!is.null(sort$name)) rows <- order_rows(rows, records[[sort$name]], sort$desc)
    rows
  })
  pages <- reactive(max(1L, ceiling(length(filtered()) / limit)))
  observeEvent(filtered(), page(1L), priority = 5)
  observeEvent(input$back, page(max(1L, page() - 1L)))
  observeEvent(input$forward, page(min(pages(), page() + 1L)))
  observeEvent(focus(), {
    if (is.null(focus())) {
      updateCheckboxInput(session, "onlyFocus", value = FALSE)
    } else {
      index <- match(focus(), filtered())
      if (!is.na(index)) page(ceiling(index / limit))
    }
  }, ignoreNULL = FALSE)
  visible <- reactive({
    offset <- (min(page(), pages()) - 1L) * limit
    rows <- filtered()
    rows[offset + seq_len(min(limit, length(rows) - offset))]
  })
  observeEvent(input$rowPick, {
    row <- as.integer(input$rowPick)
    req(row %in% visible())
    focus(row)
    session$sendCustomMessage("zoomTo", list(loc = location[row]))
  })
  output$pageInfo <- renderText({
    paste0(count_text(length(filtered())), " rows \u00b7 ", page(), " / ", pages())
  })
  output$rows <- renderUI({
    ids <- visible()
    if (!length(ids)) {
      return(tags$p(if (isTRUE(input$onlyFocus) && !length(at_focus())) {
        "Click a point or uncheck This coordinate."
      } else "No rows match the current search."))
    }
    sort <- sort_by()
    # Escape source values once, column-wise. Never interpolate a value into JS.
    cells <- lapply(columns, function(n) {
      value <- records[[n]][ids]
      if (is.numeric(value)) value <- sprintf("%.2f", value)
      if (n %in% names(codes)) value <- codes[[n]]$labels[codes[[n]]$index[ids]]
      paste0("<td>", htmltools::htmlEscape(value), "</td>")
    })
    body <- paste0('<tr tabindex="0" data-row="', ids, '" class="',
                   ifelse(ids %in% focus(), "current", ""), '">',
                   do.call(paste0, cells), "</tr>")
    tags$table(
      tags$thead(tags$tr(lapply(columns, function(n) {
        tags$th(tags$button(type = "button", "data-sort" = n,
                           title = if (n %in% names(fields)) fields[[n]] else n,
                           n, if (identical(sort$name, n)) if (sort$desc) " \u2193" else " \u2191"))
      }))), tags$tbody(HTML(paste(body, collapse = ""))))
  })
}
