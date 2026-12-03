# Every page (its module id) and the navbar tab that holds it; a tab with
# more than one page shows them as pills (app/app.R). Quest links (link:
# {tab} in config/oath.yml) name a page; oath_follow() opens its tab and pill.
# Its own file so the tests can read it.
app_pages <- list(oath = "oath", reliquary = "oath", roadmap = "oath", scenarios = "oath",
                  weight = "body", strength = "body", vitals = "body",
                  engine = "engine", analytics = "analytics", checks = "analytics",
                  comparability = "analytics", ratios = "analytics", backtest = "analytics")

# The sources each page's figures read (freshness_labels, R/freshness.R):
# the page's stamp says how current they are and warns when one is stale.
# Home lists every source in its Sources strip instead; the Reliquary, the
# Roadmap, Comparability and the Track record judge no recent data.
page_sources <- list(scenarios = c("macrofactor", "lifting", "strava"),
                     weight = "macrofactor", strength = "lifting", vitals = "garmin",
                     engine = "strava",
                     analytics = c("macrofactor", "lifting", "garmin", "strava"),
                     checks = c("macrofactor", "garmin"), ratios = "lifting")
