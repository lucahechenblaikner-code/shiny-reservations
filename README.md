# Reservation tool for small guesthouses

A small Shiny app (R) to keep track of room reservations. I originally wrote it
for my own use; this is a cleaned-up version that others can adapt.

It can:

- save reservations (guest name, room, arrival and departure) and show the
  price, including tourist tax, while you type
- show them in a monthly calendar, coloured by room type; a click on a
  reservation opens it for changing or deleting
- print a monthly overview as PDF (A4 landscape)
- list today's and tomorrow's arrivals, departures and guests staying
- change or delete reservations from a table
- change prices and tourist tax in the app (with a summary of the changes
  before they are saved)
- create a PDF booking confirmation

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
   starting prices, tourist tax and the text of the confirmation.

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

The tables are created on the first start.

## Prices

The price per night depends on the total number of guests (adults + children).
On the first start the prices and the tourist tax are taken from
`config.yml`; after that they are stored in the database and changed in the
"Prices" tab. If there is no price for a given number of guests, the app says
so and does not offer the confirmation.

## Docker

```
docker build -t reservations .
docker run -p 3838:3838 reservations
```

The app is then at http://localhost:3838/app/. With SQLite the data is inside
the container, so mount a volume or use MariaDB (`-e DB_DRIVER=mariadb ...`)
if it should survive a rebuild.

## Demo mode

With the environment variable `DEMO_MODE=true` the app uses a temporary
database filled with sample reservations around today's date, and the PDF
confirmation is switched off (the monthly overview still works). Everything entered is lost when the app restarts.
