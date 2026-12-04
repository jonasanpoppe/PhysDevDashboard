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
  # Their decoupling, shaped like build_decoupling()'s (invented); one ride on another bike
  dec <- long %>%
    dplyr::transmute(activity_id, date, year, km, bike_id = "roadie", used = TRUE, reason = NA_character_,
                     decoupling_still = rep(c(-15, 12, -4, 20), 4), decoupling = rep(c(3, 6, 2, 8), 4),
                     flat_kmh_at_ref = rep(c(28.5, 29.5), each = 8), flat_blocks = 20L,
                     temp_c = rep(c(5, 12, 18, 25), 4), temp_rise_c = rep(c(-0.5, 0.5, 1, 2), 4),
                     headwind10_rise_ms = rep(c(-3, 2, -1, 3), 4), wind10_ms = 3,
                     rain_mm = rep(c(0, 0, 0, 2), 4), wet = rep(c(FALSE, FALSE, FALSE, TRUE), 4),
                     ref_hr = 135, wind_fraction = 0.3)
  dec$used[16] <- FALSE; dec$reason[16] <- "another bike (decoupling.bike_ids)"; dec$bike_id[16] <- "crosser"
  dec_fractions <- tidyr::crossing(activity_id = dec$activity_id[dec$used], fraction = seq(0, 0.6, by = 0.1)) %>%
    dplyr::left_join(dec %>% dplyr::select(activity_id, decoupling_still, decoupling), by = "activity_id") %>%
    dplyr::mutate(decoupling = decoupling_still + (decoupling - decoupling_still) * fraction / 0.3) %>%
    dplyr::select(activity_id, fraction, decoupling)
  dec_seasons <- tibble::tibble(year = c(2030L, 2031L), n = c(8L, 7L), decoupling = c(4.5, 5),
                                decoupling_low = c(2, 3), decoupling_high = c(7, 8), n_flat = c(8L, 7L),
                                flat_kmh = c(28.5, 29.5), flat_low = c(28, 29), flat_high = c(29, 30))
  dec_checks <- tibble::tibble(term = c("temp_c", "temp_rise_c", "wet"),
                               label = c("% per °C of the ride's temperature", "% per °C of warming, 2nd half minus 1st", "% on wet roads"),
                               estimate = c(0.2, 0.5, 3), ci_low = c(-0.1, -1, -2), ci_high = c(0.5, 2, 8),
                               p = c(0.2, 0.5, 0.3), n = 15L)
  list(rides = rides, bands = bands, targets = tibble::tibble(year = 2031L, target_km = 3000),
       long = long, long_terms = long_terms, dec = dec, dec_fractions = dec_fractions,
       dec_seasons = dec_seasons, dec_checks = dec_checks)
}
