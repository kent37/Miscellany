# Massachusetts weekly heating oil prices (EIA) vs. my purchases.
# Price data: MA_heating_oil_prices.csv, saved from
# https://www.eia.gov/dnav/pet/hist_xls/W_EPD2F_PRS_SMA_DPGw.xls
# EIA surveys only Oct–Mar, so there are no prices for Apr–Sep.

library(tidyverse)

start <- as.Date("2022-08-01")

eia <- read_csv(here::here("oil/MA_heating_oil_prices.csv"), show_col_types = FALSE) |>
  filter(date >= start) |>
  mutate(season = if_else(month(date) >= 7, year(date), year(date) - 1))

mine <- read_csv(here::here("oil/Oil_purchases.csv"), skip = 1, show_col_types = FALSE) |>
  mutate(date = as.Date(parse_date_time(date, "mdy"))) |>
  filter(date >= start)

latest <- slice_max(eia, date)

# Price labels for purchases and the latest EIA price. The unlabeled EIA
# points are included so ggrepel keeps labels off the line as well.
price_labels <- bind_rows(
  mine |> transmute(date, price = unit_price, label = scales::dollar(unit_price, 0.01)),
  latest |> transmute(date, price, label = scales::dollar(price, 0.01)),
  eia |> filter(date != latest$date) |> transmute(date, price, label = "")
)

x_breaks <- seq(floor_date(start, "year") + months(6),
                ceiling_date(max(mine$date, latest$date), "halfyear"),
                by = "6 months")

p <- ggplot() +
  geom_line(data = eia, aes(date, price, group = season,
                            colour = "Mass. weekly avg (EIA)"),
            linewidth = 0.9) +
  geom_point(data = latest, aes(date, price), colour = "#2a78d6", size = 2.5,
             show.legend = FALSE) +
  geom_point(data = mine, aes(date, unit_price, colour = "Your purchases"),
             size = 3) +
  ggrepel::geom_text_repel(data = price_labels, aes(date, price, label = label),
                           size = 3, colour = "grey20", seed = 1,
                           box.padding = 0.4, point.padding = 0.2, min.segment.length = 0,
                           segment.colour = "grey60", max.overlaps = Inf) +
  scale_colour_manual(
    values = c("Mass. weekly avg (EIA)" = "#2a78d6", "Your purchases" = "#eb6834"),
    guide = guide_legend(override.aes = list(linetype = c("solid", "blank"),
                                             shape = c(NA, 16)))
  ) +
  scale_y_continuous(labels = scales::dollar, limits = c(3, 6.8)) +
  scale_x_date(breaks = x_breaks, date_labels = "%b\n%Y",
               expand = expansion(mult = c(0.02, 0.06))) +
  labs(title = glue::glue("Heating oil prices, {year(start)}–{year(latest$date)}: ",
                          "Massachusetts average vs. your purchases"),
       subtitle = glue::glue("Residential No. 2 heating oil, $/gal. EIA data through {format(latest$date, '%b')} {day(latest$date)}, {year(latest$date)}\n",
                             "Note: No EIA survey Apr–Sep"),
       caption = "Source: U.S. EIA weekly heating oil & propane survey (Massachusetts)",
       x = NULL, y = NULL, colour = NULL) +
  theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
        plot.title.position = "plot",
        legend.position = "top", legend.justification = "left",
        legend.location = "plot",
        plot.background = element_rect(fill = "white", colour = NA))

ggsave(here::here("oil/oil_prices_2026.png"), p, width = 9, height = 5.5, dpi = 150)
