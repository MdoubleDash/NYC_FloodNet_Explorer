here::i_am("EDA/12_export_shinylive.R")

out <- here::here("shinylive_site")

head_html <- r"---(
<style>
  #fl-loader { position: fixed; inset: 0; z-index: 2147483000; display: flex; flex-direction: column; align-items: center; justify-content: center; gap: 0.9rem;
               background: #16324F; color: #FFFFFF; font-family: system-ui, -apple-system, 'Segoe UI', Roboto, Arial, sans-serif; transition: opacity 0.35s; }
  #fl-loader.done { opacity: 0; pointer-events: none; } #fl-loader h1 { font-size: 2rem; font-weight: 700; margin: 0; } #fl-loader p { margin: 0; }
  #fl-loader .sub { color: #C9DCEB; font-size: 1rem; } #fl-loader .msg { color: #FFFFFF; font-size: 0.95rem; min-height: 1.4em; } #fl-loader .note { color: #8FA9C2; font-size: 0.8rem; }
  #fl-loader .spin { width: 44px; height: 44px; border: 4px solid rgba(255, 255, 255, 0.2); border-top-color: #56B4E9; border-radius: 50%; animation: fl-spin 0.9s linear infinite; }
  @keyframes fl-spin { to { transform: rotate(360deg); } }
</style>
<script>
(function () {
  var done = false, stage = '', pending = 'Loading the page...';
  var say = function (x) {
    x = String(x).replace(/\u2026/g, '...').trim();
    if (!x || done) return;
    var s = document.getElementById('fl-msg'); if (s) s.textContent = x; else pending = x;
  };
  var hide = function () {
    if (done) return; done = true; clearInterval(poll);
    var o = document.getElementById('fl-loader'); if (o) { o.classList.add('done'); setTimeout(function () { o.remove(); }, 400); }
  };
  ['error', 'warn'].forEach(function (k) {
    var orig = console[k];
    console[k] = function () {
      try { var m = Array.prototype.map.call(arguments, String).join(' ').match(/\[progress\]\s*([^\n]+)/); if (m) say(m[1]); } catch (e) {}
      return orig.apply(console, arguments);
    };
  });
  var watch = function () {
    var st = document.querySelector('.loading-stage');
    if (st && st.textContent !== stage) { stage = st.textContent; say(stage); }
    if (document.querySelector('.loading-wrapper-error, .error-log')) hide();
  };
  var nav = false;
  var poll = setInterval(function () {
    var f = document.querySelector('iframe'), d = null;
    try { d = f && f.contentDocument; } catch (e) {}
    if (!d) return;
    if (d.querySelector('#ov_timeline .main-svg')) hide();
    else if (!nav && d.querySelector('.navbar')) { nav = true; say('Drawing the overview...'); }
  }, 150);
  document.addEventListener('DOMContentLoaded', function () {
    say(pending);
    new MutationObserver(watch).observe(document.body, { childList: true, subtree: true, characterData: true });
  });
  setTimeout(hide, 180000);
})();
</script>
)---"

body_html <- r"---(
<div id="fl-loader" role="status" aria-live="polite">
  <h1>NYC FloodNet</h1>
  <p class="sub">Street flooding in New York City, told with sensor data</p>
  <div class="spin"></div>
  <p class="msg" id="fl-msg">Loading the page...</p>
  <p class="note">R runs in your browser: the first visit downloads it, later visits are faster.</p>
</div>
)---"

unlink(out, recursive = TRUE)
shinylive::export(here::here("App"), out, quiet = TRUE,
                  template_params = list(title = "NYC FloodNet", include_in_head = head_html, include_before_body = body_html))
# the folder becomes the gh-pages branch
invisible(file.copy(here::here("README.md"), out))
invisible(file.create(file.path(out, ".nojekyll")))
files <- list.files(out, recursive = TRUE, full.names = TRUE)
cat("Exported to", out, ":", length(files), "files,", round(sum(file.size(files)) / 1e6, 1), "MB; app.json",
    round(file.size(file.path(out, "app.json")) / 1e6, 2), "MB\n")
