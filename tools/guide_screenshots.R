# Capture the screenshots for the app guide (vignettes/articles/app-guide.Rmd).
#
# Usage, from the shiny-sapfluxr folder:
#   Rscript tools/guide_screenshots.R [port]
#
# Starts a private copy of the app from this source folder on `port` (default
# 3901), drives it through the example analysis in a headless Chromium browser
# (chromote; set CHROMOTE_CHROME if Chrome is not found, e.g. to Edge's
# msedge.exe), and writes PNGs to vignettes/articles/guide/. Only the
# synthetic example data shipped with sapfluxr is used. Rerun after changing
# the interface, then rebuild the guide with tools/build_guide.R.

`%||%` <- function(a, b) if (is.null(a)) b else a
args <- commandArgs(trailingOnly = TRUE)
port <- if (length(args)) as.integer(args[1]) else 3901L
out_dir <- file.path("vignettes", "articles", "guide")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

app <- callr::r_bg(cleanup_tree = TRUE, func = function(port, path) {
  pkgload::load_all(path, quiet = TRUE)
  shiny::runApp(run_app(), port = port, launch.browser = FALSE)
}, args = list(port = port, path = normalizePath(".")), supervise = TRUE)
url <- sprintf("http://127.0.0.1:%d", port)
for (i in 1:120) {
  up <- tryCatch({ readLines(url, n = 1, warn = FALSE); TRUE }, error = function(e) FALSE)
  if (up) break
  if (!app$is_alive()) stop("The app stopped:\n", app$read_all_error())
  Sys.sleep(1)
}
if (!up) stop("The app did not start on port ", port)

# A headless browser with remote debugging. chromote's own launcher loses
# track of Edge (its launcher process exits), so start it here and connect.
browser_path <- Sys.getenv("CHROMOTE_CHROME")
if (!nzchar(browser_path)) browser_path <- chromote::find_chrome() %||% ""
edge <- "C:/Program Files (x86)/Microsoft/Edge/Application/msedge.exe"
if (!nzchar(browser_path) && file.exists(edge)) browser_path <- edge
if (!nzchar(browser_path)) stop("No Chromium browser found: set CHROMOTE_CHROME.")
debug_port <- port + 1000L
profile <- tempfile("guide_browser_")
browser <- processx::process$new(browser_path, cleanup_tree = TRUE, args = c(
  # InPrivate with sync and extensions off: Edge otherwise signs a new profile
  # into the Windows account and syncs that account's extensions into it.
  "--headless=new", "--inprivate", "--disable-sync", "--disable-extensions",
  "--disable-gpu", "--hide-scrollbars", "--no-first-run", "--no-default-browser-check",
  paste0("--remote-debugging-port=", debug_port), paste0("--user-data-dir=", profile),
  "about:blank"))
for (i in 1:30) {
  ok <- tryCatch({ readLines(sprintf("http://127.0.0.1:%d/json/version", debug_port),
                             warn = FALSE); TRUE }, error = function(e) FALSE)
  if (ok) break
  Sys.sleep(1)
}
if (!ok) stop("The browser did not start.")
pages <- jsonlite::fromJSON(sprintf("http://127.0.0.1:%d/json", debug_port))
if (any(grepl("sync|signin|login", pages$url, ignore.case = TRUE))) {
  browser$kill_tree()
  stop("The browser opened a sign-in or sync page; stopping.")
}
cm <- chromote::Chromote$new(browser = chromote::ChromeRemote$new(host = "127.0.0.1",
                                                                   port = debug_port))
b <- cm$new_session(width = 1440, height = 1100)

js <- function(code) {
  r <- b$Runtime$evaluate(code, awaitPromise = TRUE, returnByValue = TRUE, timeout_ = 30)
  if (!is.null(r$exceptionDetails)) {
    stop("Script error: ", r$exceptionDetails$exception$description %||% r$exceptionDetails$text)
  }
  r$result$value
}
# Wait until Shiny has nothing pending, then a moment more for plots to draw.
settle <- function(extra = 1.5, timeout = 90) {
  Sys.sleep(0.5)
  t0 <- Sys.time()
  repeat {
    busy <- js("document.documentElement.classList.contains('shiny-busy') ||
                [...document.querySelectorAll('.recalculating')].some(function(e){return e.offsetParent !== null;})")
    if (!isTRUE(busy)) break
    if (difftime(Sys.time(), t0, units = "secs") > timeout) {
      warning("Still busy after ", timeout, " s")
      break
    }
    Sys.sleep(0.5)
  }
  Sys.sleep(extra)
}
click <- function(id) {
  ok <- js(sprintf("(function(){var e=document.getElementById('%s'); if(!e) return false; e.click(); return true;})()", id))
  if (!isTRUE(ok)) stop("No element #", id)
  settle()
}
set_radio <- function(id, value) {
  ok <- js(sprintf("(function(){var e=document.querySelector('#%s input[value=\"%s\"]'); if(!e) return false; e.click(); return true;})()", id, value))
  if (!isTRUE(ok)) stop("No radio ", id, "=", value)
  settle()
}
set_select <- function(id, value) {
  ok <- js(sprintf("(function(){var e=document.getElementById('%s'); if(!e) return false;
    if (e.selectize) { e.selectize.setValue(%s); } else { $(e).val(%s).trigger('change'); } return true;})()",
    id, jsonlite::toJSON(value), jsonlite::toJSON(value)))
  if (!isTRUE(ok)) stop("No select #", id)
  settle()
}
set_check <- function(id, value) {
  js(sprintf("(function(){var e=document.getElementById('%s'); if(e && e.checked !== %s) e.click();})()",
             id, tolower(as.character(value))))
  settle()
}
go <- function(tab) {
  ok <- js(sprintf("(function(){var a=document.querySelector('.sidebar a[data-value=\"%s\"]'); if(!a) return false; a.click(); return true;})()", tab))
  if (!isTRUE(ok)) stop("No tab ", tab)
  settle(2)
  js("window.scrollTo(0, 0)")
  message("page ", tab)
}
# Screenshots. window(): the whole browser window. box(): one box on the
# current page, found by its title. Images are PNG at the window's scale.
# Pop-up notifications come and go with timing, so keep them out of the images.
hide_notifications <- function() {
  js("document.querySelectorAll('.shiny-notification').forEach(function(e){e.remove()}); null")
}
window_shot <- function(name) {
  hide_notifications()
  f <- file.path(out_dir, paste0(name, ".png"))
  img <- b$Page$captureScreenshot(format = "png")$data
  writeBin(jsonlite::base64_dec(img), f)
  message("wrote ", f)
}
# Crop the page to the elements marked data-guide-shot (their union, plus a
# margin), in page coordinates, so scrolling does not matter.
clip_shot <- function(f, margin = 6) {
  r <- js("(function(){var es=[...document.querySelectorAll('[data-guide-shot]')]; if(!es.length) return null;
    var x0=1e9,y0=1e9,x1=-1e9,y1=-1e9; es.forEach(function(e){var b=e.getBoundingClientRect();
    x0=Math.min(x0,b.left+window.scrollX); y0=Math.min(y0,b.top+window.scrollY);
    x1=Math.max(x1,b.right+window.scrollX); y1=Math.max(y1,b.bottom+window.scrollY);});
    return [x0,y0,x1,y1];})()")
  if (is.null(r)) return(FALSE)
  r <- unlist(r)
  clip <- list(x = max(0, r[1] - margin), y = max(0, r[2] - margin),
               width = r[3] - r[1] + 2 * margin, height = r[4] - r[2] + 2 * margin, scale = 1)
  img <- b$Page$captureScreenshot(format = "png", clip = clip, captureBeyondViewport = TRUE)$data
  writeBin(jsonlite::base64_dec(img), f)
  TRUE
}
mark_box <- function(title, n = 1) {
  js(sprintf("(function(){document.querySelectorAll('[data-guide-shot]').forEach(function(e){e.removeAttribute('data-guide-shot')});
    var bs=[...document.querySelectorAll('.tab-pane.active .box')].filter(function(x){var t=x.querySelector('.box-title'); return t && t.textContent.trim().indexOf(%s) === 0;});
    if(bs.length < %d) return false; bs[%d].setAttribute('data-guide-shot','1'); return true;})()",
    jsonlite::toJSON(title, auto_unbox = TRUE), n, n - 1))
}
box_shot <- function(name, title, n = 1, with_tooltip = FALSE) {
  f <- file.path(out_dir, paste0(name, ".png"))
  if (!isTRUE(mark_box(title, n))) {
    warning("No box '", title, "' on this page")
    return(invisible())
  }
  hide_notifications()
  if (with_tooltip) js("document.querySelectorAll('.tooltip').forEach(function(e){e.setAttribute('data-guide-shot','1')}); null")
  clip_shot(f)
  message("wrote ", f)
}
# Show one setting's help tooltip (the question-mark icon by its label).
show_help <- function(id) {
  js(sprintf("(function(){var h=$('#%s').closest('.form-group, .shiny-input-container').find('.setting-help').first(); h.tooltip('show'); return h.length;})()", id))
  Sys.sleep(0.8)
}
# Remove the tooltip at once: hiding fades it out, and a screenshot taken
# straight after catches it half-faded.
hide_help <- function() {
  js("$('.setting-help').tooltip('hide'); document.querySelectorAll('.tooltip').forEach(function(e){e.remove()}); null")
}

# Close the browser and the app however the walkthrough ends.
cleanup <- function() {
  try(cm$Browser$close(), silent = TRUE)
  try(browser$kill_tree(), silent = TRUE)
  try(app$kill_tree(), silent = TRUE)
  unlink(profile, recursive = TRUE)
}

tryCatch({
  loaded <- b$Page$loadEventFired(wait_ = FALSE)
  b$Page$navigate(url, wait_ = FALSE)
  invisible(b$wait_for(loaded))
  message("app loaded")
  settle(3)

  # Demo mode shows the example-data buttons.
  set_check("demo_mode", TRUE)

  # Data input --------------------------------------------------------------
  go("site")
  click("site-load_example")
  settle(3)
  box_shot("site", "Tree")
  go("heat_pulse")
  click("heat_pulse-load_example")
  settle(3)
  window_shot("heat-pulse")
  go("weather")
  click("weather-load_example")
  settle(3)

  # Settings ----------------------------------------------------------------
  go("probe")
  set_radio("probe-source", "preset")
  set_select("probe-preset", "symmetrical")
  settle(3)
  window_shot("probe")
  go("wood")
  set_radio("wood-source", "tree")
  settle(3)
  window_shot("wood")

  # Processing --------------------------------------------------------------
  go("velocity")
  box_shot("velocity-settings", "Settings")
  show_help("velocity-hrm_averaging")
  box_shot("velocity-help", "Settings", with_tooltip = TRUE)
  hide_help()
  click("velocity-run")
  settle(5)
  box_shot("velocity-plot", "Velocity")
  box_shot("velocity-pulse", "Pulse trace")

  go("quality")
  click("quality-run_flags")
  settle(3)
  click("quality-run_fill")
  settle(3)
  window_shot("quality")

  go("zero_flow")
  click("zero_flow-find")
  settle(5)
  window_shot("zero-flow")
  click("zero_flow-use")
  settle(3)

  go("spacing")
  click("spacing-run")
  settle(3)
  window_shot("spacing")

  go("wound")
  click("wound-run")
  settle(3)
  window_shot("wound")
  # Add the corrections plot to the script, for the export page's Plots list.
  click("wound-recreate_corr")
  settle(2)

  go("calibration")
  click("calibration-run")
  settle(5)
  window_shot("calibration")

  go("sdma")
  click("sdma-run")
  settle(3)
  window_shot("sdma")

  go("water_use")
  click("water_use-run_density")
  # Integrate also totals the flow for each hour and day.
  click("water_use-run_integrate")
  settle(3)
  show_help("water_use-method")
  box_shot("water-use-settings", "2. Whole-tree flow", with_tooltip = TRUE)
  hide_help()
  window_shot("water-use")
  click("water_use-recreate_plot")
  settle(2)

  # Results -----------------------------------------------------------------
  go("explore")
  settle(3)
  window_shot("explore")
  go("export")
  settle(3)
  window_shot("export")
  box_shot("export-plots", "Reproducible script")
}, finally = cleanup())
