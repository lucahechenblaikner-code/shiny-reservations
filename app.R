################################################################################
# Reservation tool for small guesthouses
# A Shiny app to record room reservations, show them in a calendar, print a
# monthly overview and create a PDF booking confirmation. Property-specific
# settings are in config.yml; prices and tourist tax are kept in the database
# and can be changed in the app.
################################################################################

library(shiny)
library(bslib)
library(toastui)
library(DBI)
library(pool)
library(DT)
library(grid)
library(yaml)

cfg <- yaml::read_yaml("config.yml")

room_names  <- vapply(cfg$rooms, function(r) r$name,  character(1))
room_colors <- setNames(vapply(cfg$rooms, function(r) r$color, character(1)), room_names)
color_for   <- function(room) if (room %in% room_names) room_colors[[room]] else "#95a5a6"

#-------------------------------------------------------------------------------
# Demo mode (DEMO_MODE=true): temporary database with sample reservations
# around today's date, PDF confirmation switched off. Data is lost on restart.
#-------------------------------------------------------------------------------
demo_mode <- tolower(Sys.getenv("DEMO_MODE", "false")) == "true"
if (demo_mode) Sys.setenv(DB_DRIVER = "sqlite", DB_PATH = tempfile(fileext = ".sqlite"))

#-------------------------------------------------------------------------------
# Database: SQLite by default, MariaDB/MySQL if DB_DRIVER=mariadb
#-------------------------------------------------------------------------------
db_driver <- tolower(Sys.getenv("DB_DRIVER", "sqlite"))
is_maria  <- db_driver == "mariadb"

if (is_maria) {
  db_pool <- dbPool(
    drv      = RMariaDB::MariaDB(),
    host     = Sys.getenv("DB_HOST", "localhost"),
    port     = as.integer(Sys.getenv("DB_PORT", "3306")),
    dbname   = Sys.getenv("DB_NAME"),
    username = Sys.getenv("DB_USER"),
    password = Sys.getenv("DB_PASS")
  )
} else {
  db_pool <- dbPool(
    drv    = RSQLite::SQLite(),
    dbname = Sys.getenv("DB_PATH", "reservations.sqlite")
  )
}
onStop(function() poolClose(db_pool))

# The few places where the two SQL dialects differ
id_column  <- if (is_maria) "id INT AUTO_INCREMENT PRIMARY KEY" else "id INTEGER PRIMARY KEY AUTOINCREMENT"
table_opts <- if (is_maria) "ENGINE=InnoDB DEFAULT CHARSET=utf8mb4" else ""

# `start` and `end` are reserved words -> backticks
dbExecute(db_pool, paste0("
  CREATE TABLE IF NOT EXISTS reservations (
    ", id_column, ",
    calendarId   VARCHAR(50),
    title        VARCHAR(255),
    `start`      DATETIME,
    `end`        DATETIME,
    category     VARCHAR(50),
    bgColor      VARCHAR(20),
    borderColor  VARCHAR(20),
    created_at   TIMESTAMP DEFAULT CURRENT_TIMESTAMP
  ) ", table_opts))

# Price per night by number of guests (adults + children)
dbExecute(db_pool, paste0("
  CREATE TABLE IF NOT EXISTS prices (
    guests           INT PRIMARY KEY,
    price_per_night  DECIMAL(8,2) NOT NULL
  ) ", table_opts))

# Other values, e.g. the tourist tax
dbExecute(db_pool, paste0("
  CREATE TABLE IF NOT EXISTS settings (
    name   VARCHAR(50) PRIMARY KEY,
    value  DECIMAL(8,2) NOT NULL
  ) ", table_opts))

# Starting values from config.yml, only on the very first start
if (as.numeric(dbGetQuery(db_pool, "SELECT COUNT(*) AS n FROM prices")$n) == 0) {
  for (n in names(cfg$start_prices_per_night)) {
    dbExecute(db_pool, "INSERT INTO prices (guests, price_per_night) VALUES (?, ?)",
              params = list(as.integer(n), as.numeric(cfg$start_prices_per_night[[n]])))
  }
}
if (nrow(dbGetQuery(db_pool, "SELECT value FROM settings WHERE name = 'tourist_tax'")) == 0) {
  dbExecute(db_pool, "INSERT INTO settings (name, value) VALUES ('tourist_tax', ?)",
            params = list(as.numeric(cfg$start_tourist_tax)))
}

as_db_time <- function(d) format(as.POSIXct(d), "%Y-%m-%d %H:%M:%S")

if (demo_mode) {
  set.seed(1)
  guests <- c("Berger", "Novak", "Rossi", "Smith", "Keller", "Weber", "Hofer",
              "Moreau", "Lang", "Bauer")
  starts <- Sys.Date() + c(-6, -2, 0, 1, 4, 9, 13, 18, 2, 7)
  for (i in seq_along(guests)) {
    room <- sample(room_names, 1)
    dbExecute(
      db_pool,
      "INSERT INTO reservations
         (calendarId, title, `start`, `end`, category, bgColor, borderColor)
       VALUES (?, ?, ?, ?, ?, ?, ?)",
      params = list("rooms", paste(guests[i], "-", room),
                    as_db_time(starts[i]), as_db_time(starts[i] + sample(2:5, 1)),
                    "allday", color_for(room), color_for(room))
    )
  }
}

#-------------------------------------------------------------------------------
# Prices: read on every calculation, so changes apply immediately
#-------------------------------------------------------------------------------
load_prices <- function() {
  p <- dbGetQuery(db_pool, "SELECT guests, price_per_night FROM prices ORDER BY guests")
  k <- dbGetQuery(db_pool, "SELECT value FROM settings WHERE name = 'tourist_tax'")
  list(
    per_night   = setNames(as.numeric(p$price_per_night), as.integer(p$guests)),
    tourist_tax = if (nrow(k) > 0) as.numeric(k$value[1]) else NA_real_
  )
}

money <- function(x) {
  paste(formatC(x, format = "f", digits = 2, big.mark = ",", decimal.mark = "."), cfg$currency)
}

calc_price <- function(arrival, departure, adults, children, children_tax) {
  p      <- load_prices()
  nights <- as.integer(departure - arrival)
  guests <- adults + children
  per_n  <- p$per_night[as.character(guests)]

  error <- if (anyNA(c(adults, children, children_tax))) {
    "Please fill in all guest numbers."
  } else if (length(nights) == 0 || is.na(nights) || nights < 1) {
    "Departure must be at least one day after arrival."
  } else if (is.na(per_n)) {
    paste0("There is no price for ", guests, if (guests == 1) " guest" else " guests",
           " (see the Prices tab).")
  } else if (is.na(p$tourist_tax)) {
    "No tourist tax set (see the Prices tab)."
  } else if (children_tax > children) {
    "More children paying tourist tax than children in the booking."
  } else NULL

  if (!is.null(error)) return(list(ok = FALSE, error = error))

  stay <- unname(per_n) * nights
  tax  <- p$tourist_tax * (adults + children_tax) * nights
  list(ok = TRUE, nights = nights, guests = guests, stay = stay, tax = tax, total = stay + tax)
}

#-------------------------------------------------------------------------------
# Printable monthly overview (PDF), base R only: no LaTeX needed
#-------------------------------------------------------------------------------
month_label <- function(d) paste(month.name[as.integer(format(d, "%m"))], format(d, "%Y"))

# Two months back to twelve months ahead, value = first day of the month
month_choices <- function() {
  first <- as.Date(format(Sys.Date(), "%Y-%m-01"))
  from  <- seq(first, by = "-2 months", length.out = 2)[2]
  m     <- seq(from, by = "month", length.out = 15)
  setNames(as.character(m), month_label(m))
}

# Shorten text until it fits the width (in inches)
fit_text <- function(txt, width, gp) {
  width_of <- function(t) convertWidth(grobWidth(textGrob(t, gp = gp)), "inches", valueOnly = TRUE)
  if (width_of(txt) <= width) return(txt)
  while (nchar(txt) > 1 && width_of(paste0(txt, ".")) > width) {
    txt <- substr(txt, 1, nchar(txt) - 1)
  }
  paste0(trimws(txt), ".")
}

draw_month <- function(df, month, file) {
  first <- as.Date(format(month, "%Y-%m-01"))
  last  <- seq(first, by = "month", length.out = 2)[2] - 1

  # Grid starts on the Monday on or before the first of the month
  start <- first - (as.integer(format(first, "%u")) - 1)
  weeks <- ceiling(as.integer(last - start + 1) / 7)
  days  <- start + 0:(weeks * 7 - 1)

  if (nrow(df) > 0) {
    df$arrival   <- as.Date(substr(df$start, 1, 10))
    df$departure <- as.Date(substr(df$end,   1, 10))
    df <- df[order(df$arrival, df$title), , drop = FALSE]
  }

  pdf(file, width = 11.69, height = 8.27)   # A4 landscape
  on.exit(dev.off())
  grid.newpage()

  pushViewport(viewport(
    width  = unit(1, "npc") - unit(0.6, "inches"),
    height = unit(1, "npc") - unit(0.5, "inches"),
    layout = grid.layout(3, 1, heights = unit(c(0.6, 1, 0.45), c("inches", "null", "inches")))
  ))

  # Title
  pushViewport(viewport(layout.pos.row = 1))
  grid.text(paste("Occupancy", month_label(first)), x = 0, y = 0.55, just = "left",
            gp = gpar(fontsize = 22, fontface = "bold", fontfamily = "serif", col = "#2f5d50"))
  grid.text(paste(cfg$property$name, "· printed", format(Sys.Date(), "%d.%m.%Y")),
            x = 1, y = 0.55, just = "right", gp = gpar(fontsize = 9, col = "#7a7468"))
  popViewport()

  # Grid
  pushViewport(viewport(
    layout.pos.row = 2,
    layout = grid.layout(weeks + 1, 7,
                         heights = unit(c(0.3, rep(1, weeks)), c("inches", rep("null", weeks))))
  ))

  day_names <- c("Monday", "Tuesday", "Wednesday", "Thursday", "Friday", "Saturday", "Sunday")
  for (d in 1:7) {
    pushViewport(viewport(layout.pos.row = 1, layout.pos.col = d))
    grid.rect(gp = gpar(fill = "#2f5d50", col = "white"))
    grid.text(day_names[d], gp = gpar(fontsize = 10, fontface = "bold", col = "white"))
    popViewport()
  }

  gp_entry <- gpar(fontsize = 7.5)
  line_pt  <- 11

  for (w in 1:weeks) {
    for (d in 1:7) {
      day      <- days[(w - 1) * 7 + d]
      in_month <- day >= first & day <= last

      pushViewport(viewport(layout.pos.row = w + 1, layout.pos.col = d))
      fill <- if (!in_month) "#ece6d8" else if (d >= 6) "#f7f3ea" else "white"
      grid.rect(gp = gpar(fill = fill, col = "#d6ccb6"))
      grid.text(as.integer(format(day, "%d")),
                x = unit(4, "points"), y = unit(1, "npc") - unit(3, "points"),
                just = c("left", "top"),
                gp = gpar(fontsize = 10, fontface = "bold",
                          col = if (in_month) "#2f5d50" else "#c4b9a2"))

      if (in_month && nrow(df) > 0) {
        here <- df[df$arrival <= day & df$departure >= day, , drop = FALSE]

        height_pt <- convertHeight(unit(1, "npc"), "points", valueOnly = TRUE)
        width     <- convertWidth(unit(1, "npc"), "inches", valueOnly = TRUE) - 0.1
        room_for  <- max(0, floor((height_pt - 17) / line_pt))
        show      <- if (nrow(here) > room_for) max(room_for - 1, 0) else nrow(here)

        for (i in seq_len(show)) {
          name    <- sub(" - .*$", "", here$title[i])
          col     <- here$bgColor[i]
          leaving <- day == here$departure[i] && day != here$arrival[i]

          txt <- if (day == here$arrival[i]) {
            paste("In:", here$title[i])
          } else if (leaving) {
            paste("Out:", name)
          } else {
            here$title[i]
          }
          txt <- fit_text(txt, width, gp_entry)
          y   <- unit(1, "npc") - unit(16 + (i - 1) * line_pt, "points")

          # Departure day only outlined: the room becomes free that day
          grid.rect(x = unit(2, "points"), y = y,
                    width = unit(1, "npc") - unit(4, "points"),
                    height = unit(line_pt - 1.5, "points"), just = c("left", "top"),
                    gp = gpar(fill = if (leaving) "white" else col, col = col, lwd = 0.8))
          grid.text(txt, x = unit(4, "points"), y = y - unit((line_pt - 1.5) / 2, "points"),
                    just = "left",
                    gp = gpar(fontsize = 7.5, col = if (leaving) col else "white"))
        }

        if (show < nrow(here)) {
          grid.text(paste("+", nrow(here) - show, "more"), x = unit(4, "points"),
                    y = unit(1, "npc") - unit(16 + show * line_pt + 4, "points"),
                    just = "left",
                    gp = gpar(fontsize = 7.5, fontface = "italic", col = "#555555"))
        }
      }
      popViewport()
    }
  }
  popViewport()

  # Legend
  pushViewport(viewport(layout.pos.row = 3))
  in_month_df <- if (nrow(df) > 0) df[df$arrival <= last & df$departure >= first, , drop = FALSE] else df

  if (nrow(in_month_df) == 0) {
    grid.text("No reservations this month.", x = 0, just = "left",
              gp = gpar(fontsize = 10, col = "#555555"))
  } else {
    rooms <- sub("^.* - ", "", in_month_df$title)
    leg   <- unique(data.frame(room = rooms, col = in_month_df$bgColor))
    leg   <- leg[order(leg$room), , drop = FALSE]
    x <- 0
    gp_leg <- gpar(fontsize = 9)
    for (i in seq_len(nrow(leg))) {
      grid.rect(x = unit(x, "inches"), y = 0.5, width = unit(0.14, "inches"),
                height = unit(0.14, "inches"), just = "left",
                gp = gpar(fill = leg$col[i], col = NA))
      grid.text(leg$room[i], x = unit(x + 0.2, "inches"), y = 0.5, just = "left", gp = gp_leg)
      x <- x + 0.45 + convertWidth(grobWidth(textGrob(leg$room[i], gp = gp_leg)),
                                   "inches", valueOnly = TRUE)
    }
    grid.text("In = arrival · Out = departure (room becomes free)", x = 1, y = 0.5,
              just = "right", gp = gpar(fontsize = 9, col = "#555555"))
  }
  popViewport(2)
}

#-------------------------------------------------------------------------------
# Design
#-------------------------------------------------------------------------------
app_theme <- bs_theme(
  version   = 5,
  bg        = "#f7f3ea",
  fg        = "#2b2a26",
  primary   = "#2f5d50",
  secondary = "#8a7f6a",
  success   = "#4f7d5c",
  info      = "#4a6f7d",
  warning   = "#b9832f",
  danger    = "#9b3b2f",
  # local = FALSE: the browser loads the font; without internet it uses a fallback
  base_font    = font_google("Source Sans 3", local = FALSE),
  heading_font = font_google("Lora", local = FALSE),
  "font-size-base" = "1.05rem",
  "border-radius"  = "0.6rem",
  "card-bg"        = "#fffdf8",
  "input-bg"       = "#ffffff"
) |>
  bs_add_rules("
    .navbar { background-color: $primary !important; box-shadow: 0 2px 8px rgba(0,0,0,.15); }
    .navbar .navbar-brand { color: #fff !important; font-family: $headings-font-family; font-weight: 600; }
    .navbar .nav-link { color: rgba(255,255,255,.8) !important; }
    .navbar .nav-link:hover, .navbar .nav-link.active { color: #fff !important; }
    .navbar .nav-link.active { box-shadow: inset 0 -3px 0 #e2c98f; }
    .navbar-toggler { border-color: rgba(255,255,255,.4); }
    .navbar-toggler-icon { filter: invert(1); }

    .content { max-width: 1150px; margin: 0 auto; padding: 1.25rem .75rem 2rem; }
    .content-wide { max-width: 1400px; }
    .page-title { color: $primary; font-weight: 600; margin-bottom: 1rem; }

    .card { border: 1px solid #e6dfcf; box-shadow: 0 1px 4px rgba(60,50,30,.06); overflow: visible; }
    .card-body { overflow: visible; }
    .bslib-card .card-header, .card .card-header {
       background: transparent; border-bottom: 1px solid #eee6d6;
       font-family: $headings-font-family; font-weight: 600; color: $primary;
       font-size: 1.2rem; padding: .75rem 1rem; }
    .form-control, .selectize-input, .selectize-dropdown { font-size: 1.05rem !important; }
    .card-header .fa, .card-header svg { margin-right: .4rem; opacity: .8; }
    .control-label, .form-label { font-weight: 600; color: #4a463e; }
    .btn { font-weight: 600; }

    .price-line    { color: #7a7468; }
    .price-total   { font-family: $headings-font-family; font-size: 2.2rem; font-weight: 700;
                     color: $primary; line-height: 1.2; }
    .price-details { color: #7a7468; font-size: .95rem; }

    .cal-bar { display: flex; gap: .6rem; align-items: center; flex-wrap: wrap; }
    .cal-bar .form-group { margin-bottom: 0; }
    .cal-hint { color: #7a7468; font-size: .95rem; margin-bottom: .5rem; }
    .toastui-calendar-weekday-event { cursor: pointer; }

    .manage-bar { display: flex; gap: .6rem; align-items: center; flex-wrap: wrap;
                  justify-content: space-between; margin-bottom: .75rem; }
    .manage-bar .form-group { margin-bottom: 0; }
    .demo-note { background: #fff6e0; border: 1px solid #ecd9a8; border-radius: .6rem;
                 padding: .6rem .9rem; color: #6b5a2e; font-size: .95rem; margin-bottom: 1rem; }
  ")

# title is stored as "Name - Room" -> split it again
name_from_title <- function(title) sub(" - [^-]*$", "", title)
room_from_title <- function(title) sub("^.* - ", "", title)

date_in <- function(id, label, value) {
  dateInput(id, label, value = value, width = "100%", format = "dd.mm.yyyy", weekstart = 1)
}

#-------------------------------------------------------------------------------
# UI
#-------------------------------------------------------------------------------
ui <- page_navbar(
  title        = tags$span(icon("house"), " ", cfg$property$name),
  id           = "page",
  theme        = app_theme,
  fillable     = FALSE,
  window_title = paste("Reservations ·", cfg$property$name),

  nav_panel(
    title = "New reservation",
    icon  = icon("pen-to-square"),
    tags$div(
      class = "content",
      tags$h2(class = "page-title", "New reservation"),
      if (demo_mode) tags$div(class = "demo-note", icon("circle-info"),
        " Online demo with sample data. Changes are reset when the app restarts;",
        " the PDF confirmation is switched off here."),

      layout_columns(
        col_widths = c(5, 7),
        card(
          card_header(icon("user"), "Guest"),
          selectInput("salutation", "Salutation (for the letter)", choices = cfg$salutations, width = "100%"),
          textInput("first_name", "First name", width = "100%"),
          textInput("last_name", "Last name", width = "100%")
        ),
        card(
          card_header(icon("bed"), "Stay"),
          selectInput("room", "Room", choices = room_names, width = "100%"),
          layout_columns(
            col_widths = c(6, 6),
            date_in("arrival", "Arrival", Sys.Date()),
            date_in("departure", "Departure", Sys.Date() + 1)
          ),
          layout_columns(
            col_widths = c(4, 4, 4),
            numericInput("adults", "Adults", value = 2, min = 1, max = 8, width = "100%"),
            numericInput("children", "Children", value = 0, min = 0, max = 8, width = "100%"),
            numericInput("children_tax", "of which pay tourist tax", value = 0, min = 0, max = 8, width = "100%")
          )
        )
      ),

      card(
        card_header(icon("receipt"), "Price"),
        layout_columns(
          col_widths = c(7, 5),
          uiOutput("price_box"),
          tags$div(
            class = "d-grid gap-2",
            actionButton("save", "1. Save reservation", icon = icon("floppy-disk"),
                         class = "btn-primary btn-lg"),
            uiOutput("confirmation_button")
          )
        )
      )
    )
  ),

  nav_panel(
    title = "Calendar",
    icon  = icon("calendar-days"),
    tags$div(
      class = "content content-wide",
      tags$h2(class = "page-title", "Calendar"),
      card(
        card_header(
          class = "d-flex justify-content-between align-items-center flex-wrap gap-2",
          tags$span(icon("calendar-days"), "Occupancy"),
          tags$div(
            class = "cal-bar",
            selectInput("print_month", NULL, choices = NULL, width = "200px"),
            downloadButton("month_pdf", "Print as PDF", class = "btn-outline-primary", icon = icon("print"))
          )
        ),
        tags$div(class = "cal-hint", icon("hand-pointer"),
                 " Click a reservation to change or delete it."),
        calendarOutput("calendar", height = "1000px")
      )
    )
  ),

  nav_panel(
    title = "Today & tomorrow",
    icon  = icon("list-check"),
    tags$div(
      class = "content",
      tags$h2(class = "page-title", "Today & tomorrow"),
      layout_columns(col_widths = c(6, 6), uiOutput("card_today"), uiOutput("card_tomorrow"))
    )
  ),

  nav_panel(
    title = "Manage",
    icon  = icon("folder-open"),
    tags$div(
      class = "content",
      tags$h2(class = "page-title", "Manage reservations"),
      # fill = FALSE: the card grows with the table instead of scrolling inside it
      card(
        fill = FALSE,
        card_header(icon("table-list"), "All reservations"),
        card_body(
          fillable = FALSE,
          tags$div(
            class = "manage-bar",
            checkboxInput("show_past", "Also show past reservations", value = FALSE, width = "auto"),
            tags$div(
              class = "d-flex gap-2 flex-wrap",
              actionButton("edit_button", "Change selected", icon = icon("pen"), class = "btn-primary"),
              actionButton("delete_button", "Delete selected", icon = icon("trash-can"),
                           class = "btn-outline-danger")
            )
          ),
          DTOutput("reservations_dt")
        )
      )
    )
  ),

  nav_panel(
    title = "Prices",
    icon  = icon("tags"),
    tags$div(
      class = "content",
      tags$h2(class = "page-title", "Prices"),
      uiOutput("price_form"),
      actionButton("prices_save", "Save prices", icon = icon("floppy-disk"), class = "btn-primary btn-lg")
    )
  )
)

#-------------------------------------------------------------------------------
# Server
#-------------------------------------------------------------------------------
server <- function(input, output, session) {

  db_trigger     <- reactiveVal(0)
  prices_trigger <- reactiveVal(0)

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

  with_dates <- function(df) {
    df$arrival   <- as.Date(substr(df$start, 1, 10))
    df$departure <- as.Date(substr(df$end,   1, 10))
    df
  }

  #---------------------------
  # Save
  #---------------------------
  observeEvent(input$save, {
    if (input$departure <= input$arrival) {
      showNotification("Departure must be after arrival.", type = "error")
      return()
    }
    if (nchar(trimws(input$last_name)) == 0) {
      showNotification("Please enter a last name.", type = "warning")
      return()
    }
    dbExecute(
      db_pool,
      "INSERT INTO reservations
         (calendarId, title, `start`, `end`, category, bgColor, borderColor)
       VALUES (?, ?, ?, ?, ?, ?, ?)",
      params = list("rooms", paste(trimws(input$last_name), "-", input$room),
                    as_db_time(input$arrival), as_db_time(input$departure),
                    "allday", color_for(input$room), color_for(input$room))
    )
    db_trigger(db_trigger() + 1)
    showNotification("Reservation saved.", type = "message")
  })

  #---------------------------
  # Live price
  #---------------------------
  price <- reactive({
    prices_trigger()
    calc_price(input$arrival, input$departure, input$adults, input$children, input$children_tax)
  })

  output$price_box <- renderUI({
    p <- price()
    if (!p$ok) {
      return(tags$div(class = "alert alert-warning mb-0", icon("triangle-exclamation"), " ", p$error))
    }
    tags$div(
      tags$div(class = "price-line", paste0(
        p$nights, if (p$nights == 1) " night" else " nights", " · ",
        p$guests, if (p$guests == 1) " guest" else " guests")),
      tags$div(class = "price-total", money(p$total)),
      tags$div(class = "price-details",
               paste0("Accommodation ", money(p$stay), "  ·  Tourist tax ", money(p$tax)))
    )
  })

  # Only offer the PDF when a price can be calculated
  output$confirmation_button <- renderUI({
    if (demo_mode || !price()$ok) return(NULL)
    downloadButton("confirmation", "2. Confirmation as PDF", icon = icon("file-pdf"),
                   class = "btn-outline-primary btn-lg w-100")
  })

  #---------------------------
  # PDF confirmation (output only, nothing is saved)
  #---------------------------
  output$confirmation <- downloadHandler(
    filename = function() paste0("Booking_", input$last_name, "_", input$arrival, ".pdf"),
    content = function(file) {
      p <- price()
      req(p$ok, !demo_mode)
      template <- file.path(tempdir(), "confirmation.Rmd")
      file.copy("confirmation.Rmd", template, overwrite = TRUE)
      rmarkdown::render(
        template,
        output_file = file,
        params = list(
          cfg = cfg, first_name = input$first_name, last_name = input$last_name,
          salutation = input$salutation, room = input$room,
          arrival = input$arrival, departure = input$departure,
          adults = input$adults, children = input$children,
          stay = p$stay, tax = p$tax
        ),
        envir = new.env(parent = globalenv())
      )
    }
  )

  #---------------------------
  # Calendar
  #---------------------------
  output$calendar <- renderCalendar({
    # Only draw once the tab is visible; in a hidden tab the sizes come out wrong
    req(input$page == "Calendar")
    df <- load_reservations()
    if (nrow(df) == 0) {
      df <- data.frame(id = character(), calendarId = character(), title = character(),
                       start = character(), end = character(), category = character(),
                       bgColor = character(), borderColor = character())
    }
    # Newer toastui versions use backgroundColor; give both
    df$backgroundColor <- df$bgColor
    df$color           <- rep("white", nrow(df))
    df$isAllday        <- rep(TRUE, nrow(df))

    # After a change the calendar is redrawn: stay in the month being viewed
    shown <- isolate(input$calendar_dates$current)
    start <- if (is.null(shown)) Sys.Date() else as.Date(substr(shown, 1, 10))

    cal <- calendar(
      data = df, view = "month", defaultDate = start, navigation = TRUE,
      navOpts = navigation_options(fmt_date = "DD.MM.YYYY", sep_date = " – "),
      useDetailPopup = FALSE,   # a click opens the edit dialog instead
      useCreationPopup = FALSE, isReadOnly = TRUE, height = "1000px"
    )
    cal_month_options(cal, startDayOfWeek = 1, narrowWeekend = FALSE)
  })

  # Month choices are filled here so "current month" stays right on a long-running server
  updateSelectInput(session, "print_month", choices = month_choices(),
                    selected = format(Sys.Date(), "%Y-%m-01"))

  output$month_pdf <- downloadHandler(
    filename = function() paste0("Occupancy_", substr(input$print_month, 1, 7), ".pdf"),
    content = function(file) {
      req(input$print_month)
      draw_month(load_reservations(), as.Date(input$print_month), file)
    }
  )

  #---------------------------
  # Table (by default only current and upcoming reservations)
  #---------------------------
  manage_df <- reactive({
    df <- with_dates(load_reservations())
    if (!isTRUE(input$show_past)) df <- df[df$departure >= Sys.Date(), , drop = FALSE]
    df
  })

  output$reservations_dt <- renderDT({
    df <- manage_df()
    # Row order stays as in df, so the selected row matches the right id
    shown <- data.frame(
      Name      = name_from_title(df$title),
      Room      = room_from_title(df$title),
      Arrival   = df$arrival,
      Departure = df$departure,
      Nights    = as.integer(df$departure - df$arrival)
    )
    datatable(shown, selection = "single", rownames = FALSE, fillContainer = FALSE,
              options = list(pageLength = 25)) |>
      formatDate(c("Arrival", "Departure"), method = "toLocaleDateString",
                 params = list("en-GB", list(weekday = "short", day = "2-digit",
                                             month = "2-digit", year = "numeric")))
  })

  reservation_by_id <- function(id) {
    df <- load_reservations()
    df <- df[df$id == id, , drop = FALSE]
    if (nrow(df) == 0) return(NULL)
    with_dates(df)
  }

  selected_id <- function() {
    sel <- input$reservations_dt_rows_selected
    df  <- manage_df()
    if (length(sel) == 0 || sel > nrow(df)) {
      showNotification("Please click a row first.", type = "warning")
      return(NULL)
    }
    df$id[sel]
  }

  #---------------------------
  # Delete (with confirmation), from "Manage" or from the edit dialog
  #---------------------------
  delete_id <- reactiveVal(NULL)

  show_delete_dialog <- function(id) {
    r <- reservation_by_id(id)
    if (is.null(r)) return()
    delete_id(id)
    showModal(modalDialog(
      title = "Really delete this reservation?",
      tags$p(tags$strong(r$title)),
      tags$p(paste(format(r$arrival, "%d.%m.%Y"), "to", format(r$departure, "%d.%m.%Y"))),
      tags$p(class = "text-muted", "This cannot be undone."),
      footer = tagList(modalButton("Cancel"),
                       actionButton("delete_confirm", "Yes, delete", class = "btn-danger"))
    ))
  }

  observeEvent(input$delete_button, {
    id <- selected_id()
    if (!is.null(id)) show_delete_dialog(id)
  })

  observeEvent(input$delete_confirm, {
    req(delete_id())
    dbExecute(db_pool, "DELETE FROM reservations WHERE id = ?", params = list(delete_id()))
    delete_id(NULL)
    removeModal()
    db_trigger(db_trigger() + 1)
    showNotification("Reservation deleted.", type = "message")
  })

  #---------------------------
  # Edit: same dialog from "Manage" and from the calendar
  #---------------------------
  edit_id <- reactiveVal(NULL)

  show_edit_dialog <- function(id) {
    r <- reservation_by_id(id)
    if (is.null(r)) {
      showNotification("This reservation no longer exists.", type = "warning")
      return()
    }
    edit_id(id)
    room_now <- room_from_title(r$title)
    showModal(modalDialog(
      title = tagList(icon("pen"), " Change reservation"),
      easyClose = TRUE,
      textInput("edit_name", "Last name", value = name_from_title(r$title), width = "100%"),
      selectInput("edit_room", "Room", choices = unique(c(room_names, room_now)),
                  selected = room_now, width = "100%"),
      layout_columns(
        col_widths = c(6, 6),
        date_in("edit_arrival", "Arrival", r$arrival),
        date_in("edit_departure", "Departure", r$departure)
      ),
      footer = tags$div(
        class = "d-flex justify-content-between w-100",
        actionButton("edit_delete", "Delete", icon = icon("trash-can"), class = "btn-outline-danger"),
        tags$div(class = "d-flex gap-2", modalButton("Cancel"),
                 actionButton("edit_save", "Save changes", icon = icon("floppy-disk"),
                              class = "btn-primary"))
      )
    ))
  }

  observeEvent(input$edit_button, {
    id <- selected_id()
    if (!is.null(id)) show_edit_dialog(id)
  })

  # Click on an entry in the calendar (toastui reports it as input$<id>_click)
  observeEvent(input$calendar_click, {
    show_edit_dialog(as.integer(input$calendar_click$id))
  })

  observeEvent(input$edit_delete, {
    req(edit_id())
    show_delete_dialog(edit_id())   # replaces the edit dialog with the confirmation
  })

  observeEvent(input$edit_save, {
    req(edit_id())
    if (nchar(trimws(input$edit_name)) == 0) {
      showNotification("Please enter a last name.", type = "warning")
      return()
    }
    if (input$edit_departure <= input$edit_arrival) {
      showNotification("Departure must be after arrival.", type = "error")
      return()
    }
    col <- color_for(input$edit_room)
    dbExecute(
      db_pool,
      "UPDATE reservations
          SET title = ?, `start` = ?, `end` = ?, bgColor = ?, borderColor = ?
        WHERE id = ?",
      params = list(paste(trimws(input$edit_name), "-", input$edit_room),
                    as_db_time(input$edit_arrival), as_db_time(input$edit_departure),
                    col, col, edit_id())
    )
    edit_id(NULL)
    removeModal()
    db_trigger(db_trigger() + 1)
    showNotification("Reservation changed.", type = "message")
  })

  #---------------------------
  # Today / tomorrow
  #---------------------------
  weekday_names <- c("Monday", "Tuesday", "Wednesday", "Thursday", "Friday", "Saturday", "Sunday")

  reservations_on <- function(day) {
    df <- load_reservations()
    if (nrow(df) == 0) return(with_dates(df))
    df <- with_dates(df)
    df <- df[df$arrival <= day & df$departure >= day, , drop = FALSE]
    df[order(df$arrival, df$title), , drop = FALSE]
  }

  res_row <- function(df, i) {
    nights <- as.integer(df$departure[i] - df$arrival[i])
    tags$li(
      class = "list-group-item px-0 py-2 d-flex align-items-start",
      tags$span(style = paste0(
        "flex:0 0 auto;display:inline-block;width:8px;height:8px;border-radius:50%;",
        "margin:7px 10px 0 0;background-color:", df$bgColor[i], ";")),
      tags$div(
        tags$div(class = "fw-semibold", df$title[i]),
        tags$div(class = "text-muted small", paste0(
          format(df$arrival[i], "%d.%m."), " – ", format(df$departure[i], "%d.%m.%Y"),
          " · ", nights, if (nights == 1) " night" else " nights"))
      )
    )
  }

  res_group <- function(df, label, color) {
    if (nrow(df) == 0) return(NULL)
    tags$div(
      class = "mb-3",
      tags$div(class = "d-flex align-items-center mb-1",
               tags$span(class = paste0("badge bg-", color, " me-2"), nrow(df)),
               tags$span(class = "text-uppercase small fw-bold text-muted", label)),
      tags$ul(class = "list-group list-group-flush",
              lapply(seq_len(nrow(df)), function(i) res_row(df, i)))
    )
  }

  day_card <- function(day, label) {
    df      <- reservations_on(day)
    arr     <- df[df$arrival == day, , drop = FALSE]
    dep     <- df[df$departure == day & df$arrival != day, , drop = FALSE]
    staying <- df[df$arrival < day & df$departure > day, , drop = FALSE]
    card(
      card_header(tags$div(
        class = "d-flex justify-content-between align-items-center",
        tags$span(tags$strong(label), tags$span(class = "text-muted ms-2", paste0(
          weekday_names[as.integer(format(day, "%u"))], ", ", format(day, "%d.%m.%Y")))),
        tags$span(class = "badge bg-primary rounded-pill", paste(nrow(df), "booked"))
      )),
      card_body(
        if (nrow(df) == 0) {
          tags$p(class = "text-muted mb-0", "No reservations.")
        } else {
          tagList(res_group(arr, "Arrivals", "success"),
                  res_group(dep, "Departures", "warning"),
                  res_group(staying, "Staying", "secondary"))
        }
      )
    )
  }

  output$card_today    <- renderUI(day_card(Sys.Date(),     "Today"))
  output$card_tomorrow <- renderUI(day_card(Sys.Date() + 1, "Tomorrow"))

  #---------------------------
  # Prices tab
  #---------------------------
  price_guests <- 1:8
  guests_label <- function(n) if (n == 1) "1 guest" else paste(n, "guests")

  output$price_form <- renderUI({
    prices_trigger()
    p <- load_prices()
    fields <- lapply(price_guests, function(n) {
      numericInput(paste0("price_", n), guests_label(n),
                   value = unname(p$per_night[as.character(n)]), min = 0, step = 5, width = "100%")
    })
    tagList(
      card(
        card_header(icon("bed"), "Price per night"),
        tags$p(class = "text-muted",
               "By number of guests (adults + children). ",
               "Leave a field empty if there is no price for that number of guests."),
        do.call(layout_columns, c(list(col_widths = c(3, 3, 3, 3)), fields))
      ),
      card(
        card_header(icon("receipt"), "Tourist tax"),
        numericInput("tourist_tax", paste0("Tourist tax per person and night (", cfg$currency, ")"),
                     value = p$tourist_tax, min = 0, step = 0.1, width = "300px")
      )
    )
  })

  pending_prices <- reactiveVal(NULL)

  # Step 1: check the input and show the changes for confirmation
  observeEvent(input$prices_save, {
    req(!is.null(input$tourist_tax))   # form not loaded yet
    old <- load_prices()
    new <- vapply(price_guests, function(n) {
      v <- input[[paste0("price_", n)]]
      if (is.null(v) || is.na(v)) NA_real_ else as.numeric(v)
    }, numeric(1))
    names(new) <- price_guests
    tax_new <- input$tourist_tax

    if (any(new < 0, na.rm = TRUE)) {
      showNotification("Prices cannot be negative.", type = "error"); return()
    }
    if (all(is.na(new))) {
      showNotification("Enter at least one price.", type = "error"); return()
    }
    if (is.null(tax_new) || is.na(tax_new) || tax_new < 0) {
      showNotification("Please enter a valid tourist tax (0 or more).", type = "error"); return()
    }

    amount  <- function(x) if (is.na(x)) "no price" else money(x)
    differs <- function(a, b) !identical(is.na(a), is.na(b)) || (!is.na(a) && abs(a - b) > 0.004)
    lines   <- list()
    big     <- FALSE

    for (n in price_guests) {
      a <- unname(old$per_night[as.character(n)])
      b <- unname(new[as.character(n)])
      if (differs(a, b)) {
        lines[[length(lines) + 1]] <- tags$li(tags$strong(paste0(guests_label(n), ":")), " ",
                                              amount(a), " → ", amount(b))
        if (!is.na(a) && !is.na(b) && a > 0 && abs(b - a) / a > 0.3) big <- TRUE
      }
    }
    if (differs(old$tourist_tax, tax_new)) {
      lines[[length(lines) + 1]] <- tags$li(tags$strong("Tourist tax:"), " ",
                                            amount(old$tourist_tax), " → ", amount(tax_new))
    }
    if (length(lines) == 0) {
      showNotification("Nothing was changed.", type = "message"); return()
    }

    pending_prices(list(prices = new, tax = tax_new))
    showModal(modalDialog(
      title = "Change prices?",
      tags$ul(lines),
      if (big) tags$div(class = "alert alert-warning", icon("triangle-exclamation"),
                        " At least one price changes by more than 30 %. Please check for typos."),
      tags$p(class = "text-muted mb-0",
             "Applies immediately to new price calculations and confirmations. ",
             "Saved reservations are not changed."),
      footer = tagList(modalButton("Cancel"),
                       actionButton("prices_confirm", "Yes, save", class = "btn-primary"))
    ))
  })

  # Step 2: save in one transaction (all or nothing)
  observeEvent(input$prices_confirm, {
    a <- pending_prices()
    req(a)
    con <- poolCheckout(db_pool)
    on.exit(poolReturn(con))
    dbWithTransaction(con, {
      dbExecute(con, "DELETE FROM prices")
      for (n in names(a$prices)) {
        if (!is.na(a$prices[[n]])) {
          dbExecute(con, "INSERT INTO prices (guests, price_per_night) VALUES (?, ?)",
                    params = list(as.integer(n), a$prices[[n]]))
        }
      }
      dbExecute(con, "DELETE FROM settings WHERE name = 'tourist_tax'")
      dbExecute(con, "INSERT INTO settings (name, value) VALUES ('tourist_tax', ?)",
                params = list(a$tax))
    })
    pending_prices(NULL)
    removeModal()
    prices_trigger(prices_trigger() + 1)
    showNotification("Prices saved.", type = "message")
  })
}

shinyApp(ui = ui, server = server)
