library(tidyverse)
library(readxl)
sp <- commandArgs(trailingOnly = TRUE)[1]

eia <- read_excel(file.path(sp, "ma_oil.xls"), sheet = 2, skip = 3,
                  col_names = c("date", "price")) |>
  mutate(date = as.Date(date)) |>
  filter(date >= as.Date("2025-07-01")) |>
  mutate(season = if_else(month(date) >= 7, year(date), year(date) - 1))

mine <- read_csv("Oil_purchases.csv", skip = 1, show_col_types = FALSE) |>
  mutate(date = as.Date(parse_date_time(date, "mdy"))) |>
  filter(date >= as.Date("2025-07-01"))

p <- ggplot() +
  annotate("rect", xmin = as.Date("2026-04-01"), xmax = as.Date("2026-10-01"),
           ymin = -Inf, ymax = Inf, fill = "grey93") +
  annotate("text", x = as.Date("2026-07-01"), y = 3.5,
           label = "No EIA survey\nApr–Sep", colour = "grey40", size = 3.3) +
  geom_line(data = eia, aes(date, price, group = season),
            colour = "#2a78d6", linewidth = 0.9) +
  geom_point(data = mine, aes(date, unit_price),
             colour = "#eb6834", size = 3) +
  geom_text(data = mine, aes(date, unit_price, label = scales::dollar(unit_price, 0.01)),
            vjust = 2, size = 3, colour = "grey20") +
  annotate("text", x = as.Date("2026-03-12"), y = 6.0,
           label = "Mass. weekly avg (EIA)", colour = "grey20", size = 3.3, hjust = 1) +
  annotate("text", x = as.Date("2025-11-20"), y = 3.1,
           label = "Your purchases", colour = "grey20", size = 3.3, hjust = 0) +
  scale_y_continuous(labels = scales::dollar, limits = c(3, 6.8)) +
  scale_x_date(date_breaks = "2 months", date_labels = "%b\n%Y") +
  labs(title = "Heating oil prices, 2025–26: Massachusetts average vs. your purchases",
       subtitle = "Residential No. 2 heating oil, $/gal",
       caption = "Source: U.S. EIA weekly heating oil & propane survey (Massachusetts)",
       x = NULL, y = NULL) +
  theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
        plot.title.position = "plot",
        plot.background = element_rect(fill = "white", colour = NA))

ggsave(file.path(sp, "oil_prices_2026.png"), p, width = 9, height = 5.5, dpi = 150)
