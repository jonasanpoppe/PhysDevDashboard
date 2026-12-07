# The web manifest (app/www/manifest.json) and its home-screen icons
# (app/www/icon-*.png): with them a phone's browser offers "Install app",
# and the app opens full screen with its own icon and name. Run after a
# change to the oath look's colours:
#   Rscript tools/make_app_manifest.R
#
# Colours from the one palette (R/theme_physdev.R), written into the files
# here so no second copy of them is kept by hand.
#
# The icon: a level up, three chevrons rising, the top one solid and the
# lower ones fading, parchment on the navbar's purple. Full bleed, the
# chevrons inside the middle 60%: Android crops an icon to its own shape
# (circle, squircle) and keeps only the middle 80% for sure ("maskable").

source("R/theme_physdev.R")
p <- physdev_palettes$oath

sizes <- c(192, 512)
for (size in sizes) {
  out <- file.path("app", "www", sprintf("icon-%d.png", size))
  grDevices::png(out, width = size, height = size, type = "cairo", bg = p$purple)
  grid::grid.newpage()
  # Three chevrons, tips 0.14 apart, the stack centred (0.26 to 0.74), its
  # corners well inside the crop; the top one the strongest. lwd is in
  # points: 0.075 of the icon's width
  for (i in 0:2) {
    y <- 0.74 - i * 0.14
    grid::grid.lines(x = c(0.28, 0.5, 0.72), y = c(y - 0.2, y, y - 0.2),
                     gp = grid::gpar(col = grDevices::adjustcolor(p$bg, alpha.f = c(1, 0.6, 0.3)[i + 1]),
                                     lwd = size * 0.075 * 72 / 96, lineend = "round", linejoin = "round"))
  }
  grDevices::dev.off()
  message("wrote ", out)
}

# Relative paths: they resolve against the manifest's own address, so the
# app works at any path tailscale serve gives it
manifest <- list(
  name = "PhysDevDashboard",
  short_name = "PhysDev",
  start_url = "./",
  scope = "./",
  display = "standalone",
  background_color = p$bg,
  theme_color = p$purple,
  icons = lapply(sizes, \(s) list(src = sprintf("icon-%d.png", s), sizes = sprintf("%dx%d", s, s),
                                  type = "image/png", purpose = "any maskable"))
)
jsonlite::write_json(manifest, file.path("app", "www", "manifest.json"), auto_unbox = TRUE, pretty = TRUE)
message("wrote app/www/manifest.json")
