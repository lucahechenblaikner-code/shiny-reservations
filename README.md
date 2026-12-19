# Reservation tool for small guesthouses

A small Shiny app (R) to keep track of room reservations. I originally wrote it
for my own use; this is a cleaned-up version that others can adapt.

It can:

- save reservations (guest name, room, arrival and departure)
- show them in a monthly calendar, coloured by room type
- list today's and tomorrow's arrivals, departures and guests staying
- delete reservations from a table
- create a PDF booking confirmation with price and tourist tax

It is a simple tool, not a full booking system: there is no login, no online
booking for guests and no check for double bookings.

## Setup

1. Install R and these packages:

   ```r
   install.packages(c("shiny", "bslib", "toastui", "DT", "DBI", "pool",
                      "RSQLite", "yaml", "rmarkdown"))
   ```

   For the PDF confirmation you also need a LaTeX installation with XeLaTeX,
   for example via `tinytex::install_tinytex()`, and pandoc (comes with RStudio).

2. Edit `config.yml`: name and contact details of your property, room types,
   prices per night, tourist tax and the text of the confirmation.

3. Start the app:

   ```r
   shiny::runApp()
   ```

## Database

By default the reservations are stored in a local SQLite file,
`reservations.sqlite`. The path can be changed with the environment variable
`DB_PATH`.

To use MariaDB/MySQL instead, install `RMariaDB` and set:

```
DB_DRIVER=mariadb
DB_HOST=...
DB_PORT=3306
DB_NAME=...
DB_USER=...
DB_PASS=...
```

The table is created on the first start.

## Prices

The price per night depends on the total number of guests and is set under
`prices_per_night` in `config.yml`. If there is no price for a given number of
guests, the app shows an error instead of creating the confirmation.

## Demo mode

With the environment variable `DEMO_MODE=true` the app uses a temporary
database filled with sample reservations around today's date, and the PDF
confirmation is switched off. Everything entered is lost when the app restarts.
