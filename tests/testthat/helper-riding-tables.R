# Synthetic rides and plan bands (invented), shaped like the pipeline's tables.
fake_riding_tables <- function() {
  dates <- as.Date("2030-01-05") + seq(0, 500, by = 7)
  rides <- tibble::tibble(
    activity_id = as.character(seq_along(dates)), date = dates,
    year = as.integer(format(dates, "%Y")), month = as.integer(format(dates, "%m")),
    weekday = as.integer(format(dates, "%u")), name = paste("Ride", seq_along(dates)),
    sport_type = "Ride", km = 40 + (seq_along(dates) %% 5) * 10, moving_h = 2,
    elev_m = 300 + (seq_along(dates) %% 4) * 100, avg_kmh = 25
  )
  bands <- tibble::tibble(activity_id = rides$activity_id, date = rides$date,
                          hr_era = ifelse(seq_along(dates) <= 30, "wrist", "chest_strap"),
                          z2_s = 3600, sweet_spot_s = 900, above_cap_s = 120, hr_s = 7200)
  # Long rides on the strap, shaped like long_ride_efficiency()'s (invented)
  long <- tibble::tibble(activity_id = paste0("L", 1:16), date = as.Date("2030-03-01") + c(0:7 * 14, 365 + 0:7 * 14),
                         km = rep(c(55, 65, 80, 100), 4), m_per_km = rep(c(2, 4, 6, 3), 4), elev_m = rep(c(55, 65, 80, 100), 4) * rep(c(2, 4, 6, 3), 4),
                         avg_hr = 135, avg_kmh = rep(c(26, 27), each = 8), hr_era = "chest_strap") %>%
    dplyr::mutate(year = as.integer(format(date, "%Y")), kmh_at_ref = avg_kmh, ref_hr = 135)
  long_terms <- tibble::tibble(term = c("(Intercept)", "avg_hr", "m_per_km", "log(km)", "season2031"),
                               estimate = c(5, 0.15, -0.25, 1, 0.8), ci_low = c(-5, 0.1, -0.4, -1, -0.3),
                               ci_high = c(15, 0.2, -0.1, 3, 1.9))
  list(rides = rides, bands = bands, targets = tibble::tibble(year = 2031L, target_km = 3000),
       long = long, long_terms = long_terms)
}
