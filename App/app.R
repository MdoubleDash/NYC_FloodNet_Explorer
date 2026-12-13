# Data loading and the tabs are in R/, which shiny sources on its own.

theme <- bs_theme(version = 5, primary = oi[["blue"]], secondary = oi[["gray"]], "body-color" = "#1A1A1A", "font-weight-base" = 450,
                  base_font = font_collection("Inter", "system-ui", "-apple-system", "Segoe UI", "Roboto", "Helvetica Neue", "Arial", "sans-serif"))

# Inter is served from www/fonts, so it works offline and in shinylive
font_css <- "@font-face { font-family: Inter; font-style: normal; font-weight: 100 900; font-display: swap; src: url('fonts/InterVariable.woff2') format('woff2'); }"

# Loading screen, hidden once the Overview timeline draws (30 s fallback)
loader <- tagList(
  tags$style(HTML("
    #app-loader { position: fixed; inset: 0; z-index: 3000; display: flex; flex-direction: column; align-items: center; justify-content: center; gap: 0.9rem;
                  background: #16324F; color: #FFFFFF; font-family: Inter, system-ui, -apple-system, 'Segoe UI', Roboto, Arial, sans-serif; transition: opacity 0.35s; }
    #app-loader.done { opacity: 0; pointer-events: none; } #app-loader h1 { font-size: 2rem; font-weight: 700; margin: 0; } #app-loader p { margin: 0; }
    #app-loader .sub { color: #C9DCEB; font-size: 1rem; } #app-loader .msg { color: #FFFFFF; font-size: 0.95rem; min-height: 1.4em; }
    #app-loader .spin { width: 44px; height: 44px; border: 4px solid rgba(255, 255, 255, 0.2); border-top-color: #56B4E9; border-radius: 50%; animation: app-spin 0.9s linear infinite; }
    @keyframes app-spin { to { transform: rotate(360deg); } }")),
  div(id = "app-loader", role = "status", `aria-live` = "polite",
      h1("NYC FloodNet"), p(class = "sub", "Street flooding in New York City, told with sensor data"), div(class = "spin"), p(class = "msg", id = "app-loader-msg", "Loading the page...")),
  tags$script(HTML("
    (function() {
      var done = false, seen = {};
      var say = function(x) { var s = document.getElementById('app-loader-msg'); if (s && !done) s.textContent = x; };
      var hide = function() { if (done) return; done = true; var o = document.getElementById('app-loader'); if (o) { o.classList.add('done'); setTimeout(function() { o.remove(); }, 400); } };
      document.addEventListener('DOMContentLoaded', function() { say('Page loaded. Connecting to R...'); });
      $(document).on('shiny:connected', function() { say('Connected. Building the overview...'); });
      $(document).on('shiny:value', function(e) {
        if (!seen[e.name]) { seen[e.name] = true; say('Drawing charts (' + Object.keys(seen).length + ' ready)...'); }
        if (e.name !== 'ov_timeline') return;
        var n = 0; (function wait() { if (document.querySelector('#ov_timeline .main-svg') || ++n > 50) hide(); else setTimeout(wait, 100); })();
      });
      setTimeout(hide, 30000);
    })();"))
)

ui <- page_navbar(
  id = "nav", title = "NYC FloodNet", theme = theme, fillable = c("overview", "hotspots"), navbar_options = navbar_options(bg = "#16324F", theme = "dark", collapsible = TRUE),
  header = tagList(plotly_build(plot_ly(type = "scatter", mode = "markers"))$dependencies, loader,  # load plotly JS up front, or shinylive can draw before it exists
    tags$head(tags$meta(name = "color-scheme", content = "light only"), tags$link(rel = "icon", href = "data:,"),
    tags$link(rel = "preload", href = "fonts/InterVariable.woff2", as = "font", type = "font/woff2", crossorigin = NA), tags$style(HTML(font_css)), tags$script(HTML("
    Shiny.addCustomMessageHandler('hour-line', function(m) {
      m.ids.forEach(function(id) { var gd = document.getElementById(id); if (gd && gd._fullLayout && window.Plotly) Plotly.relayout(gd, {shapes: m.shapes}); });
    });")), tags$style(HTML("
    .lead-text { max-width: 1100px; margin: 0.5rem 0 1rem; } .lead-text p { font-size: 1.05rem; }
    .ov-top { margin-bottom: 0; } .ov-top .lead-text { margin: 0; } .ov-top .lead-text h3 { font-size: 1.4rem; margin-bottom: 0.4rem; } .ov-top .lead-text p { font-size: 0.95rem; margin-bottom: 0.4rem; }
    .ov-kpis { gap: 0.6rem !important; } .ov-kpis .bslib-value-box { margin: 0; min-height: 0; } .ov-kpis .value-box-area { padding: 0.5rem 0.8rem !important; } .ov-kpis .value-box-title { font-size: 0.9rem; margin: 0; } .ov-kpis .bslib-value-box .value-box-value { font-size: 1.35rem; } .ov-kpis .bslib-value-box p { font-size: 0.85rem; }
    .ov-card { min-height: 230px; } .ov-card .card-header { padding: 0.4rem 0.8rem; font-size: 0.92rem; } .ov-card .card-footer { padding: 0.25rem 0.8rem; } .ov-bottom { min-height: 260px; }
    #ov_timeline, #ov_map, #ov_season { min-height: 160px; }
    .ov-kpis .bslib-value-box, .ov-kpis .card-body { padding: 0 !important; height: auto !important; } .ov-kpis .value-box-grid { min-height: 0 !important; } .ov-kpis .bslib-value-box p { margin: 0; line-height: 1.2; } .ov-kpis .value-box-value { margin: 0.1rem 0 !important; line-height: 1.2; }
    .ov-card .card-body { overflow: hidden; padding: 0.3rem 0.5rem; } .ov-card { flex: 1 1 0; } .ov-timeline { flex: 1.15 1 0; } .ov-bottom { flex: 1 1 0; }
    .about-text { max-width: 950px; } .card-header { font-weight: 600; }
    .text-muted { color: #4A5866 !important; } p.small { font-size: 0.9rem; }
    table, .value-box-value, .hs-top-value, .hs-top-rank { font-variant-numeric: tabular-nums; } .bslib-value-box .value-box-value { font-weight: 700; }
    .leaflet-container, .leaflet-container .info, .leaflet-tooltip { font-family: Inter, system-ui, -apple-system, 'Segoe UI', Roboto, Arial, sans-serif; font-size: 13px; }
    .bslib-value-box .value-box-value { font-size: 1.6rem; white-space: nowrap; } .bslib-value-box p { margin-bottom: 0; font-size: 0.85rem; }
    .hs-wrap { min-height: 0; gap: 0.6rem; } .hs-wrap .dataTables_filter { margin-bottom: 0.4rem; } .hs-dt { position: relative; min-height: 0; }
    .hs-top { flex: 0 0 auto; margin: 0; cursor: pointer; overflow: hidden; background: #F4F8FC; border-color: #C9DCEB; transition: background 0.15s, box-shadow 0.15s; }
    .hs-top:hover, .hs-top:focus-visible { background: #E8F1F9; box-shadow: 0 2px 10px rgba(22, 50, 79, 0.15); outline: none; }
    .hs-top-inner { display: flex; align-items: center; gap: 1.2rem; padding: 0.55rem 1rem; border-left: 6px solid transparent; }
    .hs-top-rank { font-size: 1.7rem; font-weight: 700; color: #16324F; line-height: 1; }
    .hs-top-main { flex: 1 1 auto; min-width: 0; } .hs-top-kicker, .hs-top-ctx, .hs-top-label { font-size: 0.85rem; color: #4A5866; } .hs-top-kicker { font-weight: 600; }
    .hs-top-kicker::first-letter { text-transform: uppercase; } .hs-top-site { font-size: 1.2rem; font-weight: 600; line-height: 1.3; white-space: nowrap; overflow: hidden; text-overflow: ellipsis; }
    .hs-top-site .badge { font-size: 0.7rem; vertical-align: middle; } .hs-top-metric { text-align: right; white-space: nowrap; } .hs-top-value { font-size: 1.7rem; font-weight: 700; line-height: 1.1; color: #0072B2; }
    .hs-top-btn { white-space: nowrap; pointer-events: none; }
    .hs-hint { position: absolute; top: 0.4rem; left: 0; z-index: 2; font-size: 0.88rem; font-weight: 600; color: #0072B2; pointer-events: none; }
    #hs_table tbody tr { cursor: pointer; }
    .st-nav .nav-link { text-align: left; display: flex; justify-content: space-between; align-items: center; gap: 0.5rem; padding: 0.45rem 0.75rem; }
    .st-nav .nav-link:not(.active) { color: #16324F; } .st-nav .nav-link:not(.active):hover { background: #E8F1F9; }
    .st-n { font-size: 0.75rem; min-width: 1.6rem; text-align: center; border-radius: 1rem; background: rgba(0, 0, 0, 0.08); padding: 0 0.4rem; } .st-nav .active .st-n { background: rgba(255, 255, 255, 0.25); }
    .st-stage { max-width: 1250px; margin: 0 auto; } .st-head { display: flex; justify-content: space-between; align-items: center; gap: 1rem; margin-bottom: 0.6rem; } .st-title { margin: 0; font-size: 1.3rem; }
    .st-ctrl { display: flex; align-items: center; gap: 0.75rem; white-space: nowrap; } .st-count { min-width: 3.5rem; text-align: center; font-weight: 600; font-variant-numeric: tabular-nums; }
    .st-fig { margin: 0; text-align: center; } .st-fig img { display: block; margin: 0 auto; width: auto; height: auto; max-width: 100%; max-height: calc(100vh - 230px); border: 1px solid #ddd; background: #fff; }
    .st-cap { max-width: 900px; margin: 0.6rem auto 0; font-size: 0.95rem; }
  ")))),
  overview_ui(),
  hotspots_ui(),
  profile_ui(),
  storms_ui(),
  drivers_ui(),
  clusters_ui(),
  floodmaps_ui(),
  nav_menu("More", value = "more", stories_ui(), about_ui())
)

server <- function(input, output, session) {
  goto_site <- function(id) {
    id <- as.integer(id)
    if (length(id) != 1 || is.na(id) || !id %in% sites$site_id) return()
    updateSelectizeInput(session, "site", selected = id)
    nav_select("nav", "profile")
  }
  overview_server(input, output, session, goto_site)
  hotspots_server(input, output, session, goto_site)
  profile_server(input, output, session)
  storms_server(input, output, session)
  drivers_server(input, output, session, goto_site)
  clusters_server(input, output, session, goto_site)
  floodmaps_server(input, output, session, goto_site)
}

shinyApp(ui, server)
