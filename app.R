################################################################################
# Reservation tool for small guesthouses
# A Shiny app to record room reservations, show them in a calendar and
# create a PDF booking confirmation. All property-specific settings are in
# config.yml.
################################################################################

library(shiny)
library(bslib)
library(toastui)
library(DBI)
library(pool)
library(DT)
library(yaml)

cfg <- yaml::read_yaml("config.yml")

room_names  <- vapply(cfg$rooms, function(r) r$name,  character(1))
room_colors <- setNames(vapply(cfg$rooms, function(r) r$color, character(1)), room_names)

#-------------------------------------------------------------------------------
# Demo mode (DEMO_MODE=true): temporary database with sample reservations
# around today's date, PDF export switched off. Data is lost on restart.
#-------------------------------------------------------------------------------
demo_mode <- tolower(Sys.getenv("DEMO_MODE", "false")) == "true"
if (demo_mode) Sys.setenv(DB_DRIVER = "sqlite", DB_PATH = tempfile(fileext = ".sqlite"))

#-------------------------------------------------------------------------------
# Database: SQLite by default, MariaDB/MySQL if DB_DRIVER=mariadb
#-------------------------------------------------------------------------------
db_driver <- tolower(Sys.getenv("DB_DRIVER", "sqlite"))

if (db_driver == "mariadb") {
  db_pool <- dbPool(
    drv      = RMariaDB::MariaDB(),
    host     = Sys.getenv("DB_HOST", "localhost"),
    port     = as.integer(Sys.getenv("DB_PORT", "3306")),
    dbname   = Sys.getenv("DB_NAME"),
    username = Sys.getenv("DB_USER"),
    password = Sys.getenv("DB_PASS")
  )
  dbExecute(db_pool, "
    CREATE TABLE IF NOT EXISTS reservations (
      id           INT AUTO_INCREMENT PRIMARY KEY,
      calendarId   VARCHAR(50),
      title        VARCHAR(255),
      `start`      DATETIME,
      `end`        DATETIME,
      category     VARCHAR(50),
      bgColor      VARCHAR(20),
      borderColor  VARCHAR(20),
      created_at   TIMESTAMP DEFAULT CURRENT_TIMESTAMP
    ) ENGINE=InnoDB DEFAULT CHARSET=utf8mb4
  ")
} else {
  db_pool <- dbPool(
    drv    = RSQLite::SQLite(),
    dbname = Sys.getenv("DB_PATH", "reservations.sqlite")
  )
  dbExecute(db_pool, "
    CREATE TABLE IF NOT EXISTS reservations (
      id           INTEGER PRIMARY KEY AUTOINCREMENT,
      calendarId   TEXT,
      title        TEXT,
      `start`      TEXT,
      `end`        TEXT,
      category     TEXT,
      bgColor      TEXT,
      borderColor  TEXT,
      created_at   TEXT DEFAULT CURRENT_TIMESTAMP
    )
  ")
}

onStop(function() poolClose(db_pool))

if (demo_mode) {
  set.seed(1)
  guests <- c("Berger", "Novak", "Rossi", "Smith", "Keller", "Weber", "Hofer", "Moreau")
  starts <- Sys.Date() + c(-6, -2, 0, 1, 4, 9, 13, 18)
  for (i in seq_along(guests)) {
    room  <- sample(room_names, 1)
    color <- room_colors[[room]]
    dbExecute(
      db_pool,
      "INSERT INTO reservations
         (calendarId, title, `start`, `end`, category, bgColor, borderColor)
       VALUES (?, ?, ?, ?, ?, ?, ?)",
      params = list(
        "rooms", paste(guests[i], "-", room),
        format(as.POSIXct(starts[i]), "%Y-%m-%d %H:%M:%S"),
        format(as.POSIXct(starts[i] + sample(2:5, 1)), "%Y-%m-%d %H:%M:%S"),
        "allday", color, color
      )
    )
  }
}

#-------------------------------------------------------------------------------
# UI
#-------------------------------------------------------------------------------
ui <- page_navbar(
  title = cfg$property$name,
  id    = "page",
  theme = bs_theme(bootswatch = "flatly"),

  nav_panel(
    title = "New reservation",
    icon  = icon("house"),

    textInput("first_name", "First name"),
    textInput("last_name", "Last name"),
    selectInput("salutation", "Salutation", choices = cfg$salutations),
    selectInput("room", "Room", choices = room_names),
    dateInput("arrival", "Arrival", value = Sys.Date()),
    dateInput("departure", "Departure", value = Sys.Date() + 1),
    numericInput("adults", "Adults", value = 2, min = 1),
    numericInput("children", "Children", value = 0, min = 0),
    numericInput("children_tax", "Children who pay tourist tax", value = 0, min = 0),

    br(),
    actionButton("save", "Save reservation", class = "btn-primary"),
    br(), br(),
    if (demo_mode) {
      tags$p(class = "text-muted small",
             "Online demo: sample data, reset when the app restarts.",
             "The PDF confirmation is switched off here.")
    } else {
      downloadButton("confirmation", "Create booking confirmation (PDF)")
    }
  ),

  nav_panel(
    title = "Calendar",
    icon  = icon("calendar"),
    calendarOutput("calendar")
  ),

  nav_panel(
    title = "Today and tomorrow",
    icon  = icon("list"),
    layout_columns(
      col_widths = c(6, 6),
      uiOutput("card_today"),
      uiOutput("card_tomorrow")
    )
  ),

  nav_panel(
    title = "Manage",
    icon  = icon("edit"),
    DTOutput("reservations_dt"),
    br(),
    actionButton("delete", "Delete selected reservation")
  )
)

#-------------------------------------------------------------------------------
# Server
#-------------------------------------------------------------------------------
server <- function(input, output, session) {

  db_trigger <- reactiveVal(0)

  load_reservations <- reactive({
    db_trigger()
    df <- dbGetQuery(db_pool, "
      SELECT id, calendarId, title, `start`, `end`, category, bgColor, borderColor
      FROM reservations
      ORDER BY `start`
    ")
    df$id <- as.integer(df$id)
    # toastui expects character dates (MariaDB returns POSIXct, SQLite text)
    if (inherits(df$start, "POSIXt")) df$start <- format(df$start, "%Y-%m-%d %H:%M:%S")
    if (inherits(df$end,   "POSIXt")) df$end   <- format(df$end,   "%Y-%m-%d %H:%M:%S")
    df
  })

  # Returns an error message, or NULL if the input is fine
  check_input <- function() {
    if (input$departure <= input$arrival) return("Departure must be after arrival.")
    if (nchar(trimws(input$last_name)) == 0) return("Please enter a last name.")
    NULL
  }

  #---------------------------
  # Save
  #---------------------------
  observeEvent(input$save, {
    msg <- check_input()
    if (!is.null(msg)) {
      showNotification(msg, type = "error")
      return()
    }
    color <- room_colors[[input$room]]
    dbExecute(
      db_pool,
      "INSERT INTO reservations
         (calendarId, title, `start`, `end`, category, bgColor, borderColor)
       VALUES (?, ?, ?, ?, ?, ?, ?)",
      params = list(
        "rooms",
        paste(input$last_name, "-", input$room),
        format(as.POSIXct(input$arrival), "%Y-%m-%d %H:%M:%S"),
        format(as.POSIXct(input$departure), "%Y-%m-%d %H:%M:%S"),
        "allday",
        color,
        color
      )
    )
    db_trigger(db_trigger() + 1)
    showNotification("Reservation saved.", type = "message")
  })

  #---------------------------
  # PDF confirmation (not saved in the database)
  #---------------------------
  output$confirmation <- downloadHandler(
    filename = function() {
      paste0("Booking_", input$last_name, "_", input$arrival, ".pdf")
    },
    content = function(file) {
      msg <- check_input()
      guests <- input$adults + input$children
      price  <- cfg$prices_per_night[[as.character(guests)]]
      if (is.null(msg) && is.null(price)) {
        msg <- paste("No price in config.yml for", guests, "guests.")
      }
      if (!is.null(msg)) {
        showNotification(msg, type = "error")
        stop(msg)
      }

      template <- file.path(tempdir(), "confirmation.Rmd")
      file.copy("confirmation.Rmd", template, overwrite = TRUE)

      rmarkdown::render(
        template,
        output_file = file,
        params = list(
          cfg          = cfg,
          first_name   = input$first_name,
          last_name    = input$last_name,
          salutation   = input$salutation,
          room         = input$room,
          arrival      = input$arrival,
          departure    = input$departure,
          adults       = input$adults,
          children     = input$children,
          children_tax = input$children_tax,
          price        = price
        ),
        envir = new.env(parent = globalenv())
      )
    }
  )

  #---------------------------
  # Calendar
  #---------------------------
  output$calendar <- renderCalendar({
    df <- load_reservations()
    if (nrow(df) == 0) {
      df <- data.frame(
        id = character(), calendarId = character(), title = character(),
        start = character(), end = character(), category = character(),
        bgColor = character(), borderColor = character()
      )
    }
    # toastui uses backgroundColor / color for each event
    df$backgroundColor <- df$bgColor
    df$color <- rep("white", nrow(df))
    cal <- calendar(
      data             = df,
      view             = "month",
      defaultDate      = Sys.Date(),
      navigation       = TRUE,
      useDetailPopup   = TRUE,
      useCreationPopup = FALSE,
      isReadOnly       = TRUE,
      height           = "900px"
    )
    cal_month_options(cal, startDayOfWeek = 1, narrowWeekend = TRUE)
  })

  #---------------------------
  # Table and delete
  #---------------------------
  output$reservations_dt <- renderDT({
    load_reservations()[, c("id", "title", "start", "end")]
  }, selection = "single", rownames = FALSE)

  observeEvent(input$delete, {
    sel <- input$reservations_dt_rows_selected
    if (length(sel) == 0) {
      showNotification("Please select a row first.", type = "warning")
      return()
    }
    id <- load_reservations()$id[sel]
    dbExecute(db_pool, "DELETE FROM reservations WHERE id = ?", params = list(id))
    db_trigger(db_trigger() + 1)
    showNotification("Reservation deleted.", type = "message")
  })

  #---------------------------
  # Today / tomorrow
  #---------------------------
  weekday_names <- c("Monday", "Tuesday", "Wednesday", "Thursday",
                     "Friday", "Saturday", "Sunday")

  reservations_on <- function(day) {
    df <- load_reservations()
    if (nrow(df) == 0) return(df)
    df$arrival   <- as.Date(substr(df$start, 1, 10))
    df$departure <- as.Date(substr(df$end,   1, 10))
    df <- df[df$arrival <= day & df$departure >= day, , drop = FALSE]
    df[order(df$arrival, df$title), , drop = FALSE]
  }

  res_row <- function(df, i) {
    nights <- as.integer(df$departure[i] - df$arrival[i])
    tags$li(
      class = "list-group-item px-0 py-2 d-flex align-items-start",
      tags$span(style = paste0(
        "flex:0 0 auto;display:inline-block;width:8px;height:8px;border-radius:50%;",
        "margin:7px 10px 0 0;background-color:", df$bgColor[i], ";"
      )),
      tags$div(
        tags$div(class = "fw-semibold", df$title[i]),
        tags$div(
          class = "text-muted small",
          paste0(format(df$arrival[i], "%d.%m."), " – ", format(df$departure[i], "%d.%m.%Y"),
                 " · ", nights, if (nights == 1) " night" else " nights")
        )
      )
    )
  }

  res_group <- function(df, label, color) {
    if (nrow(df) == 0) return(NULL)
    tags$div(
      class = "mb-3",
      tags$div(
        class = "d-flex align-items-center mb-1",
        tags$span(class = paste0("badge bg-", color, " me-2"), nrow(df)),
        tags$span(class = "small fw-bold text-muted", label)
      ),
      tags$ul(class = "list-group list-group-flush",
              lapply(seq_len(nrow(df)), function(i) res_row(df, i)))
    )
  }

  day_card <- function(day, label) {
    df     <- reservations_on(day)
    arr    <- df[df$arrival == day, , drop = FALSE]
    dep    <- df[df$departure == day & df$arrival != day, , drop = FALSE]
    staying <- df[df$arrival < day & df$departure > day, , drop = FALSE]
    card(
      card_header(
        tags$div(
          class = "d-flex justify-content-between align-items-center",
          tags$span(tags$strong(label),
                    tags$span(class = "text-muted ms-2", paste0(
                      weekday_names[as.integer(format(day, "%u"))], ", ", format(day, "%d.%m.%Y")))),
          tags$span(class = "badge bg-primary rounded-pill", paste(nrow(df), "booked"))
        )
      ),
      card_body(
        if (nrow(df) == 0) {
          tags$p(class = "text-muted mb-0", "No reservations.")
        } else {
          tagList(
            res_group(arr,     "Arrivals",   "success"),
            res_group(dep,     "Departures", "warning"),
            res_group(staying, "Staying",    "secondary")
          )
        }
      )
    )
  }

  output$card_today    <- renderUI(day_card(Sys.Date(),     "Today"))
  output$card_tomorrow <- renderUI(day_card(Sys.Date() + 1, "Tomorrow"))
}

shinyApp(ui = ui, server = server)
