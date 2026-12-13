stories_ui <- function() {
  groups <- split(stories, stories$story)
  deck <- unname(lapply(groups, \(g) list(title = g$story_title[1],
    figs = lapply(order(g$order), \(k) list(file = g$file[k], alt = g$alt[k], w = g$width_px[k], h = g$height_px[k])))))
  nav_panel(
    "Other data stories & visualization examples", value = "stories",
    layout_sidebar(
      fillable = FALSE,
      sidebar = sidebar(
        width = 270, title = "Data stories",
        tags$nav(class = "nav nav-pills flex-column st-nav", `aria-label` = "Data stories",
                 lapply(seq_along(deck), \(i) tags$button(type = "button", class = "nav-link", `data-story` = i - 1,
                                                          span(deck[[i]]$title), span(class = "st-n", length(deck[[i]]$figs))))),
        p(class = "small text-muted mt-2", "Figures from the earlier DATA608 data stories. Use Previous and Next or the left and right arrow keys; the last figure leads into the next story.")
      ),
      div(class = "st-stage",
          div(class = "st-head",
              h4(class = "st-title", id = "st-title"),
              div(class = "st-ctrl",
                  tags$button(type = "button", class = "btn btn-outline-primary btn-sm", id = "st-prev", icon("arrow-left"), " Previous"),
                  span(class = "st-count", id = "st-count", `aria-live` = "polite"),
                  tags$button(type = "button", class = "btn btn-primary btn-sm", id = "st-next", "Next ", icon("arrow-right")))),
          tags$figure(class = "st-fig", tags$img(id = "st-img", alt = ""), tags$figcaption(class = "st-cap text-muted", id = "st-cap")))
    ),
    tags$script(type = "application/json", id = "st-data", HTML(jsonlite::toJSON(deck, auto_unbox = TRUE))),
    tags$script(HTML("
    (function() {
      var D = JSON.parse(document.getElementById('st-data').textContent), s = -1, f = 0;
      var el = function(id) { return document.getElementById(id); };
      var nxt = function(s, f) { return f + 1 < D[s].figs.length ? [s, f + 1] : [(s + 1) % D.length, 0]; };
      var prv = function(s, f) { if (f > 0) return [s, f - 1]; var p = (s - 1 + D.length) % D.length; return [p, D[p].figs.length - 1]; };
      function show(ns, nf) {
        s = ns; f = nf;
        var st = D[s], g = st.figs[f], img = el('st-img');
        img.removeAttribute('src'); img.width = g.w; img.height = g.h; img.alt = g.alt; img.src = g.file;
        el('st-cap').textContent = g.alt; el('st-title').textContent = st.title; el('st-count').textContent = (f + 1) + ' / ' + st.figs.length;
        document.querySelectorAll('.st-nav .nav-link').forEach(function(b, i) { b.classList.toggle('active', i === s); b.setAttribute('aria-current', i === s ? 'true' : 'false'); });
        var n = nxt(s, f); new Image().src = D[n[0]].figs[n[1]].file;
      }
      var go = function(p) { show(p[0], p[1]); };
      el('st-next').addEventListener('click', function() { go(nxt(s, f)); });
      el('st-prev').addEventListener('click', function() { go(prv(s, f)); });
      document.querySelectorAll('.st-nav .nav-link').forEach(function(b) { b.addEventListener('click', function() { show(+b.dataset.story, 0); }); });
      $(document).on('shown.bs.tab', 'a[data-value=\"stories\"]', function() { if (s < 0) show(0, 0); });
      document.addEventListener('keydown', function(e) {
        if ((e.key !== 'ArrowLeft' && e.key !== 'ArrowRight') || e.altKey || e.ctrlKey || e.metaKey || s < 0) return;
        if (!el('st-img').offsetParent || (e.target.closest && e.target.closest('input, textarea, select, [contenteditable]'))) return;
        e.preventDefault(); go(e.key === 'ArrowRight' ? nxt(s, f) : prv(s, f));
      });
    })();"))
  )
}
