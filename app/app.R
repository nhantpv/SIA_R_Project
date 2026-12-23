# Heatwaves and public transport in Ile-de-France: dashboard for IDFM managers
# Reads only the small tables in app/data, made by R/08_app_data.R
library(shiny); library(bslib); library(data.table); library(plotly); library(leaflet)

# ---- 1. data and settings ------------------------------------------------------------------
read_table <- function(f) fread(file.path("data", f), encoding = "UTF-8")
daily <- read_table("daily.csv"); days <- read_table("days.csv"); effects <- read_table("effects.csv")
stations <- read_table("stations.csv"); hot_days <- read_table("hot_days.csv")
prediction <- read_table("prediction.csv"); without_closed <- read_table("without_closed.csv")
 scenario <- read_table("scenario.csv"); normal_level <- read_table("normal_level.csv"); confirm <- read_table("confirm.csv")

# one color per type of day, the same in every chart (checked for color-blind readers)
col_day <- c("Below 30 °C" = "#b5b5b5", "Hot, no red alert" = "#c98500", "Red alert" = "#b3261e")
symbol_day <- c("Hot, no red alert" = "circle", "Red alert" = "diamond")
day_type <- function(phase) fcase(phase == "red", "Red alert", phase %in% c("hot", "very hot"), "Hot, no red alert", default = "Below 30 °C")
daily[, type := day_type(phase)]; hot_days[, type := day_type(phase)]

names_group <- c("All riders" = "All riders", "Metro" = "Metro", "RER (RATP)" = "RER A and B, RATP part", "SNCF" = "SNCF: RER and suburban trains",
                 "Navigo" = "Navigo pass", "Imagine R" = "Imagine R (students)", "Amethyste" = "Améthyste (older or disabled)",
                 "Solidarite" = "Solidarity fares (low income)", "Short tickets" = "Short tickets")
choices_group <- setNames(names(names_group), names_group)
# free map of the French mapping agency, no key needed
ign_map <- paste0("https://data.geopf.fr/wmts?SERVICE=WMTS&REQUEST=GetTile&VERSION=1.0.0&LAYER=GEOGRAPHICALGRIDSYSTEMS.PLANIGNV2",
                  "&STYLE=normal&FORMAT=image/png&TILEMATRIXSET=PM&TILEMATRIX={z}&TILEROW={y}&TILECOL={x}")
ink <- "#191919"; ink2 <- "#666666"; grid <- "#e7e7e7"

# ---- 2. small helpers ----------------------------------------------------------------------
signed <- function(x, d = 1) sub("-", "−", sprintf(paste0("%+.", d, "f%%"), x), fixed = TRUE)
millions <- function(x) sprintf("%.1f million", x / 1e6)
axis <- function(title = "", ...) list(title = list(text = title, font = list(size = 12, color = ink2)), gridcolor = grid, zerolinecolor = "#c2c2c2", tickfont = list(color = ink2), ...)
clean <- function(p, ...) p |> config(displayModeBar = FALSE) |>
  layout(font = list(family = "system-ui, -apple-system, Segoe UI, sans-serif", size = 13, color = ink), hoverlabel = list(bgcolor = "white", font = list(color = ink)),
         legend = list(orientation = "h", x = 0, y = 1.02, yanchor = "bottom"), ...)
# the question a tab answers, and its answer in one or two sentences
headline <- function(question, answer) div(class = "mb-3", h2(question, class = "h3 fw-semibold mb-1"), p(answer, class = "fs-5 mb-0", style = "max-width: 70ch"))
tile <- function(label, value, note) card(card_body(class = "py-3", div(label, class = "text-secondary"), div(value, class = "fs-1 fw-semibold lh-1"), div(note, class = "text-secondary small")))
year_input <- function(id) selectInput(id, "Year", c("2026", "2025"), width = "140px")

# expected change in riders for a forecast temperature, with or without a red alert
expected <- function(temp, alert) scenario[, .(group, error, change = 100 * ((1 + slope / 100)^(temp - 30) * (if (alert) 1 + red / 100 else 1) - 1))]


# ---- 3. what the user sees -----------------------------------------------------------------
ui <- page_navbar(
  title = "Heat and ridership, Île-de-France", fillable = FALSE, navbar_options = navbar_options(bg = "#ffffff"),
  header = tags$style(".leaflet-container { background: white; } .leaflet-tile-pane { filter: grayscale(1) opacity(0.3); } table { font-variant-numeric: tabular-nums; } .bslib-navs-card-title { flex-wrap: wrap; }"),
  theme = bs_theme(version = 5, primary = "#1b64be", base_font = font_collection("system-ui", "-apple-system", "Segoe UI", "sans-serif")),

  nav_panel("What happened",
    headline("Do riders leave public transport when it is hot?", "Not on ordinary hot days. They do when the heat alert turns red."),
    div(class = "d-flex flex-wrap gap-3", year_input("year1"), selectInput("group1", "Riders", choices_group, width = "300px")),
    uiOutput("tiles"),
    navset_card_underline(title = "Riders and temperature, working days",
      nav_panel("Chart", plotlyOutput("timeline", height = "520px")),
      nav_panel("Table", tableOutput("timeline_table"))),
    p(class = "text-secondary small", "Change is measured against the median cool day (below 28 °C) of the same weekday and year. Weekends, public holidays, bridge days and strike days are left out.")),

  nav_panel("Who and where",
    headline("Who stops travelling, and where?", "SNCF lines lose more riders than the metro. Older riders already travel less before the red alert, in both years."),
    year_input("year2"),
    navset_card_underline(title = "Change in riders by network and ticket",
      nav_panel("Chart", plotlyOutput("who", height = "470px")),
      nav_panel("Table", tableOutput("who_table"))),
    navset_card_underline(title = "Change in riders by station, red-alert days",
      nav_panel("Map", leafletOutput("map", height = "560px")),
      nav_panel("Stations that lose the most riders", tableOutput("station_table"))),
    p(class = "text-secondary small", "Bars show 95% confidence intervals. Student riders also fall because the school year ends in June. Stations with fewer than 500 riders a day are left out, and so are stations closed for works. In 2025, metro line 3 was closed between Opéra and Gallieni from 28 June, red-alert day included.")),


  nav_panel("Alert or heat?",
    headline("Is it the heat, or the alert?", "Temperature alone explains little. Above 37 °C, riders fell much more on red-alert days than on days without a red alert."),
    navset_card_underline(title = "Hot working days of 2019, 2022, 2025 and 2026, all riders",
      nav_panel("Chart", plotlyOutput("scatter", height = "480px")),
      nav_panel("Table", tableOutput("scatter_table"))),
    uiOutput("pair"),
    p(class = "text-secondary small", "Each point is one day, against weekday and trend fitted on cool days. Lines show the simple model used in the next tab. The red alert came with train cancellations, school closures and calls to work from home, so this shows a link, not a cause.")),

  nav_panel("Next heatwave",
    headline("What should IDFM expect, and prepare?", "Choose tomorrow’s forecast to see the expected riders and what to do."),
    layout_sidebar(
      sidebar = sidebar(open = list(desktop = "open", mobile = "always-above"), width = 270,
        sliderInput("temp", "Highest temperature in Paris (°C)", 30, 43, 38, step = 0.5, ticks = FALSE),
        radioButtons("alert", "Heat alert", c("No red alert" = "no", "Red alert" = "yes"), selected = "yes"),
        selectInput("weekday", "Day", setNames(2:6, c("Monday", "Tuesday", "Wednesday", "Thursday", "Friday")), selected = 4)),
      uiOutput("forecast"),
      navset_card_underline(title = "Expected change by network and ticket",
        nav_panel("Chart", plotlyOutput("forecast_chart", height = "300px")),
        nav_panel("Table", tableOutput("forecast_table"))),
      uiOutput("actions"))),

  nav_panel("Method",
    headline("How do we know?", "The hypotheses were written and locked before opening the data that tests them."),
    card(card_header("Hypotheses and results"), tableOutput("verdicts")),
    layout_columns(col_widths = breakpoints(sm = 12, lg = c(6, 6)),
      card(card_header("How the numbers are made"), tags$ul(
        tags$li("Hot day: 30 °C or more at Paris-Montsouris. Cool day: below 28 °C."),
        tags$li("Normal level: median cool day, same weekday, same year, same network or ticket."),
        tags$li("Model: log(riders) by weekday and type of day, with and without a time trend. The largest of three standard errors is kept."),
        tags$li("A hypothesis counts as supported only if both versions of the model agree."),
        tags$li(sprintf("Prediction check: each heatwave is hidden in turn. The version fixed in advance, without trend, gives %.1f points of error with the alert and %.1f with temperature alone.",
          prediction[model == "temperature + red alert", mae_locked], prediction[model == "temperature", mae_locked])),
        tags$li("2026 suggested the hypotheses, 2025 tested them. July 2019 and July 2022 tested the alert against the heat."))),
      card(card_header("Limits"), tags$ul(
        tags$li("Only seven red-alert working days: one in 2019, one in 2025, five in 2026."),
        tags$li("The alert, train cancellations, school closures and calls to work from home came together. We cannot separate them."),
        tags$li("Metro line 3 was partly closed for works on the red-alert day of 2025. Without closed stations the 2025 drop is a little smaller and every conclusion stays the same."),
        tags$li("July 2019 and July 2022 are school holidays, with 8 and 7 cool days to compare with."),
        tags$li("Riders are ticket validations at rail stations. Buses and most trams are not included, and paper tickets are missing in 2019.")))),
    card(card_header("Sources"), p(class = "mb-0", "Validations and stations: ", a("Île-de-France Mobilités open data", href = "https://data.iledefrance-mobilites.fr"),
      ". Temperature: ", a("Météo-France", href = "https://meteo.data.gouv.fr"), ", station Paris-Montsouris. Alert, strike and school dates: press, Santé publique France and the school calendar.")))
)


# ---- 4. what is computed when the user clicks ---------------------------------------------
server <- function(input, output) {

  # tab 1: what happened
  output$tiles <- renderUI({
    x <- effects[year == input$year1 & series == input$group1 & trend == FALSE]
    ci <- function(k) x[effect == k, sprintf("95%% interval: %s to %s", signed(lo), signed(hi))]
    red <- daily[year == input$year1 & group == input$group1 & type == "Red alert"]
    layout_columns(fill = FALSE,
      tile("Hot days without red alert", signed(x[effect == "hot, no red alert", pct]), ci("hot, no red alert")),
      tile("Red-alert days", signed(x[effect == "red alert", pct]),
        paste0(ci("red alert"), ". Without closed stations: ", without_closed[year == input$year1 & series == input$group1 & trend == FALSE & effect == "red alert", signed(pct)])),
      tile("Riders missing per red-alert day", format(round(red[, mean(base - n)], -3), big.mark = ","), sprintf("%s still travel. Working days under red alert: %d", millions(red[, mean(n)]), nrow(red))))
  })
  output$timeline <- renderPlotly({
    d <- daily[year == input$year1 & group == input$group1]; t <- days[year == input$year1][order(date)]
    top <- plot_ly()
    for (k in names(col_day)) { z <- d[type == k]
      top <- add_bars(top, x = z$date, y = z$change, name = k, width = 0.7 * 86400000, marker = list(color = col_day[[k]]),
        text = sprintf("%s<br>%s riders, %s<br>%.1f °C", format(z$date, "%A %d %B"), format(z$n, big.mark = ","), signed(z$change), z$tmax), textposition = "none", hoverinfo = "text") }
    bottom <- plot_ly() |>
      add_lines(x = range(t$date), y = c(30, 30), line = list(color = ink2, width = 1.5, dash = "6px,4px"), showlegend = FALSE, hoverinfo = "skip") |>
      add_lines(x = t$date, y = t$tmax, line = list(color = ink2, width = 2), showlegend = FALSE,
      text = sprintf("%s<br>%.1f °C%s", format(t$date, "%A %d %B"), t$tmax, fifelse(t$event == "" | is.na(t$event), "", paste0("<br>", t$event))), hoverinfo = "text")
    subplot(layout(top, yaxis = axis("Change in riders, %")), layout(bottom, yaxis = axis("Highest temperature, °C")), nrows = 2, shareX = TRUE, titleY = TRUE, heights = c(0.6, 0.4), margin = 0.05) |>
      clean(xaxis = axis("", tickformat = "%d %b"), margin = list(t = 40),
        annotations = list(list(text = "Hot day: 30 °C", xref = "paper", x = 0, yref = "y2", y = 30, yanchor = "bottom", xanchor = "left", showarrow = FALSE, font = list(size = 12, color = ink2))))
  })
  output$timeline_table <- renderTable(daily[year == input$year1 & group == input$group1][order(date),
    .(Day = format(date, "%a %d %b"), `Highest temperature, °C` = sprintf("%.1f", tmax), Type = type, Riders = format(n, big.mark = ","), Change = signed(change))], align = "lrlrr")

  # tab 2: who and where
  who <- reactive({
    x <- effects[year == input$year2 & series %in% names(names_group) & trend == FALSE & effect %in% c("hot, no red alert", "red alert")]
    x[, `:=`(type = fifelse(effect == "red alert", "Red alert", "Hot, no red alert"), label = names_group[series], y = length(names_group) - match(series, names(names_group)) + 1)]
  })
  output$who <- renderPlotly({
    x <- who(); p <- plot_ly()
    for (k in names(symbol_day)) { z <- x[type == k]; shift <- if (k == "Red alert") -0.14 else 0.14
      p <- add_markers(p, x = z$pct, y = z$y + shift, name = k, marker = list(color = col_day[[k]], symbol = symbol_day[[k]], size = 11),
        error_x = list(type = "data", symmetric = FALSE, array = z$hi - z$pct, arrayminus = z$pct - z$lo, color = col_day[[k]], thickness = 2, width = 0),
        text = sprintf("%s<br>%s: %s<br>95%% interval %s to %s", z$label, k, signed(z$pct), signed(z$lo), signed(z$hi)), hoverinfo = "text") }
    clean(p, xaxis = axis("Change in riders, %"), yaxis = axis("", tickvals = rev(seq_along(names_group)), ticktext = unname(names_group), showgrid = FALSE, zeroline = FALSE), margin = list(l = 10, t = 40))
  })
  output$who_table <- renderTable(who()[order(-y, type), .(Riders = label, Day = type, Change = signed(pct), `95% interval` = paste(signed(lo), "to", signed(hi)))], align = "llrr")


  output$map <- renderLeaflet({
    s <- stations[year == input$year2][order(-daily)]
    pal <- colorBin(c("#0e3d7e", "#1757ac", "#257de0", "#6aabf1", "#b6d5f8", "#8a8a8a"), s$red, bins = c(-100, -30, -20, -15, -10, 0, 200))
    leaflet(s, options = leafletOptions(scrollWheelZoom = FALSE, minZoom = 8)) |> addTiles(ign_map, attribution = "Map: IGN, Géoplateforme") |> setView(2.35, 48.86, 11) |>
      addCircleMarkers(~lon, ~lat, radius = ~pmax(4, sqrt(daily) / 18), color = "white", weight = 1, fillColor = ~pal(red), fillOpacity = 0.9,
        label = ~sprintf("%s: %s", name, signed(red)),
        popup = ~sprintf("<b>%s</b><br>%s<br>%s riders on a cool day<br>Red-alert days: %s<br>Hot days without red alert: %s", name, lines, format(daily, big.mark = ",", trim = TRUE), signed(red), signed(hot))) |>
      addLegend("bottomright", title = "Change in riders", opacity = 0.9, colors = c("#0e3d7e", "#1757ac", "#257de0", "#6aabf1", "#b6d5f8", "#8a8a8a"),
        labels = c("more than 30% fewer", "20 to 30% fewer", "15 to 20% fewer", "10 to 15% fewer", "0 to 10% fewer", "more riders"))
  })
  output$station_table <- renderTable({
    s <- stations[year == input$year2][, lost := -daily * red / 100][order(-lost)][1:15]
    s[, .(Station = name, Lines = lines, `Riders on a cool day` = format(daily, big.mark = ","), Change = signed(red), `Riders missing per day` = format(round(lost, -2), big.mark = ","))]
  }, align = "llrrr")

  # tab 3: alert or heat
  all_hot <- hot_days[group == "All riders"][order(date)]
  output$scatter <- renderPlotly({
    sc <- scenario[group == "All riders"]; t <- seq(30, 43, 0.5); line <- 100 * ((1 + sc$slope / 100)^(t - 30) - 1); p <- plot_ly()
    p <- add_lines(p, x = t, y = line, line = list(color = col_day[["Hot, no red alert"]], width = 2), showlegend = FALSE, hoverinfo = "skip")
    r <- t >= 37; p <- add_lines(p, x = t[r], y = 100 * ((1 + line[r] / 100) * (1 + sc$red / 100) - 1), line = list(color = col_day[["Red alert"]], width = 2), showlegend = FALSE, hoverinfo = "skip")
    for (k in names(symbol_day)) { z <- all_hot[type == k]
      p <- add_markers(p, x = z$tmax, y = z$change, name = k, marker = list(color = col_day[[k]], symbol = symbol_day[[k]], size = 13, line = list(color = "white", width = 2)),
        text = sprintf("%s<br>%.1f °C, %s", format(z$date, "%d %B %Y"), z$tmax, signed(z$change)), hoverinfo = "text") }
    two <- all_hot[date %in% as.IDate(c("2022-07-19", "2025-07-02", "2026-06-24"))]
    two[, note := paste0(sub("^0", "", format(date, "%d %B %Y")), fifelse(date == as.IDate("2025-07-02"), ", the day the red alert ended", ""))]
    clean(p, xaxis = axis("Highest temperature in Paris, °C", zeroline = FALSE), yaxis = axis("Change in riders, %"), margin = list(t = 40),
      annotations = lapply(seq_len(nrow(two)), function(i) list(x = two$tmax[i], y = two$change[i], text = two$note[i], xanchor = "left", ax = 28, ay = if (two$type[i] == "Red alert") 24 else -24, arrowcolor = ink2, font = list(size = 12, color = ink2))))
  })
  output$scatter_table <- renderTable(all_hot[, .(Date = format(date, "%d %b %Y"), `Highest temperature, °C` = sprintf("%.1f", tmax), Day = type, Change = signed(change))], align = "lrlr")
  output$pair <- renderUI({
    v <- function(d) all_hot[date == as.IDate(d), signed(change)]
    m <- function(k) sprintf("%.1f points", prediction[model == k, mae])
    layout_columns(fill = FALSE,
      tile("19 July 2022: 40.5 °C, orange alert", v("2022-07-19"), "During the school holidays"),
      tile("24 June 2026: 40.6 °C, red alert", v("2026-06-24"), "During the school term"),
      tile("Average error on a heatwave the model has not seen", m("temperature + red alert"), sprintf("With temperature alone: %s. With no model: %s.", m("temperature"), m("no effect"))))
  })


  # tab 4: next heatwave
  forecast <- reactive({
    x <- merge(expected(input$temp, input$alert == "yes"), normal_level[wd == as.integer(input$weekday)], by = "group")
    x[, `:=`(riders = base * (1 + change / 100), label = names_group[group])][order(match(group, names(names_group)))]
  })
  output$forecast <- renderUI({
    a <- forecast()[group == "All riders"]
    outside <- if (input$alert == "yes" && input$temp < 37) "No red-alert day below 37 °C in our data: this is an extrapolation." else
      if (input$alert == "no" && input$temp > 40.5) "No day above 40.5 °C without a red alert in our data: this is an extrapolation."
    tagList(layout_columns(fill = FALSE,
      tile("Expected change, all riders", signed(a$change, 0), sprintf("Usual error of the model: %.1f points either way", a$error)),
      tile("Riders expected", millions(a$riders), sprintf("Instead of %s on a normal day in May or June 2026", millions(a$base)))),
      if (!is.null(outside)) div(class = "alert alert-warning py-2", role = "status", outside))
  })
  output$forecast_chart <- renderPlotly({
    x <- forecast(); k <- if (input$alert == "yes") "Red alert" else "Hot, no red alert"; y <- rev(seq_len(nrow(x)))
    plot_ly() |> add_bars(x = x$change, y = y, orientation = "h", width = 0.5, marker = list(color = col_day[[k]]), showlegend = FALSE,
      text = sprintf("%s<br>%s, usual error %.1f points<br>%s riders", x$label, signed(x$change), x$error, format(round(x$riders, -3), big.mark = ",", trim = TRUE)), textposition = "none", hoverinfo = "text") |>
      clean(xaxis = axis("Expected change in riders, %", range = c(-35, 2)), yaxis = axis("", tickvals = y, ticktext = x$label, showgrid = FALSE, zeroline = FALSE), margin = list(l = 10, t = 10),
        annotations = lapply(seq_along(y), function(i) list(x = x$change[i], y = y[i], text = signed(x$change[i], 0), xanchor = "right", xshift = -6, showarrow = FALSE)))
  })
  output$forecast_table <- renderTable(forecast()[, .(Riders = label, `Expected change` = signed(change), `Usual error, points` = sprintf("%.1f", error), `Riders expected` = format(round(riders, -3), big.mark = ","))], align = "lrrr")

  # what to do: each suggestion comes with the result behind it
  output$actions <- renderUI({
    e <- function(s, k) effects[series == s & effect == k & trend == FALSE][order(year), paste(signed(pct, 0), "in", year, collapse = " and ")]
    red_day <- daily[year == 2026 & group == "All riders" & type == "Red alert", millions(mean(n))]
    items <- if (input$alert == "yes") list(
      c("Keep metro capacity. Most riders still travel.", sprintf("%s riders a day travelled during the red alert of June 2026. Metro riders: %s.", red_day, e("Metro", "red alert"))),
      c("Announce the SNCF timetable the day before, and protect the busiest trains.", sprintf("SNCF lines lose more: %s. We do not know yet if cancelled trains are the reason.", e("SNCF", "red alert"))),
      c("Put water, seats and staff where older riders still travel.", sprintf("Améthyste riders: %s. Older people are also more at risk in the heat.", e("Amethyste", "red alert"))),
      c("Do not expect the anti-pollution pass to fill the trains.", "No clear rise in short tickets on red-alert days, in 2025 or in 2026."),
      c("Plan for a slow return.", "On 2 July 2025, the day the alert ended, riders were still 10% below normal.")) else list(
      c("Keep the normal timetable.", sprintf("No clear drop on hot days without red alert: %s.", e("All riders", "hot, no red alert"))),
      c("Look after older riders first.", sprintf("Améthyste riders already fall before any red alert: %s.", e("Amethyste", "hot, no red alert"))),
      if (input$temp >= 37) c("Get the red-alert plan ready.", "In 2025 and 2026, every working day above 37 °C was under red alert."))
    card(card_header("What to prepare"), tags$ol(class = "mb-0", lapply(Filter(Negate(is.null), items), function(i) tags$li(class = "mb-2", strong(i[1]), br(), span(class = "text-secondary", i[2])))),
      card_footer(class = "small text-secondary", "Suggestions for discussion. They follow the patterns in the data, not a proof of cause."))
  })

  # tab 5: method
  output$verdicts <- renderTable(data.table(
    Hypothesis = c("The red alert matters beyond temperature", "SNCF loses more riders than the metro when the alert turns red", "Older riders react before the red alert",
                   "The anti-pollution pass brings extra riders", "People who can work from home stay home", "Stations on cooled metro lines lose fewer riders"),
    Result = c("Supported", "Confirmed in 2025", "Confirmed in 2025", "No evidence", "Not tested yet", "Not tested yet"),
    `Tested on` = c("July 2019 and July 2022", "May to July 2025", "May to July 2025", "1 July 2025", "", "")))

  # tables sit in tabs that start empty: compute them anyway
  for (k in c("timeline_table", "who_table", "station_table", "scatter_table", "forecast_table")) outputOptions(output, k, suspendWhenHidden = FALSE)
}

shinyApp(ui, server)
