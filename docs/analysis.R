library(ggplot2)

gas <- read.csv("natural_gas_eia_monthly.csv")
gas$date <- as.Date(gas$date)
gas <- gas[order(gas$date), ]
stopifnot(
  identical(gas$date, seq(min(gas$date), max(gas$date), by = "month")),
  all(complete.cases(gas[c("henry_hub_price_usd_mmbtu", "working_storage_mmcf",
                           "total_consumption_mmcf")])),
  all(gas$henry_hub_price_usd_mmbtu > 0)
)

gas$price <- gas$henry_hub_price_usd_mmbtu
gas$storage <- gas$working_storage_mmcf / 1000
month_starts <- seq(min(gas$date), by = "month", length.out = nrow(gas) + 1)
gas$demand <- gas$total_consumption_mmcf / as.numeric(diff(month_starts)) / 1000
gas$month <- as.integer(format(gas$date, "%m"))
gas$calendar_month <- factor(gas$month, levels = 1:12, labels = month.abb)
gas$season <- factor(gas$season, levels = c("Winter", "Spring", "Summer", "Fall"))
gas$price_change <- c(NA, 100 * diff(gas$price) / head(gas$price, -1))
gas$storage_change <- c(NA, diff(gas$storage))
stopifnot(
  max(abs(gas$price_change_pct - gas$price_change), na.rm = TRUE) < 0.000051,
  max(abs(gas$storage_change_mmcf - 1000 * gas$storage_change), na.rm = TRUE) < 1e-6,
  max(abs(gas$consumption_daily_avg_mmcf - 1000 * gas$demand)) < 0.0051
)

monthly <- aggregate(cbind(demand, storage) ~ month, gas, mean)
changes <- gas[complete.cases(gas[c("price_change", "storage_change")]), ]
changes$direction <- ifelse(changes$storage_change < 0, "Storage fell", "Storage rose")
withdrawals <- subset(changes, storage_change < 0)
increases <- subset(changes, storage_change > 0)

models <- list(
  "Calendar month" = lm(price ~ calendar_month, gas),
  "Calendar month + consumption" = lm(price ~ calendar_month + demand, gas),
  "Calendar month + storage" = lm(price ~ calendar_month + storage, gas),
  "Calendar month + storage + consumption" = lm(price ~ calendar_month + storage + demand, gas)
)
r_squared <- vapply(models, function(model) summary(model)$r.squared, numeric(1))
gas$fitted_price <- fitted(models[[4]])
gas$price_gap <- residuals(models[[4]])
gas2022 <- subset(gas, format(date, "%Y") == "2022")
peak <- gas[which.max(gas$price), ]
jan26 <- subset(gas, date == as.Date("2026-01-01"))
feb26 <- subset(gas, date == as.Date("2026-02-01"))
r_storage <- cor(gas$storage, gas$price)
r_change <- cor(changes$storage_change, changes$price_change)

ink <- "#132b39"
teal <- "#126a68"
blue <- "#2b5f83"
rust <- "#9c432c"
grid <- "#dce7e9"
month_axis <- scale_x_continuous(breaks = 1:12, labels = month.abb)
chart_theme <- theme_minimal(base_size = 14) + theme(
  text = element_text(colour = ink),
  axis.text = element_text(colour = ink),
  axis.title = element_text(colour = ink),
  panel.grid.minor = element_blank(),
  panel.grid.major = element_line(colour = grid, linewidth = 0.4),
  panel.grid.major.x = element_blank(),
  plot.background = element_rect(fill = "white", colour = NA),
  plot.margin = margin(10, 16, 8, 8),
  legend.position = "bottom"
)
theme_set(chart_theme)

price_label <- function(x) sprintf("$%.2f", x)
comma_label <- function(x) format(x, big.mark = ",", trim = TRUE, scientific = FALSE)
percent <- function(x) sprintf("%.1f%%", 100 * x)
