// Fills the placeholders of the "Server (SSH)" snippet in the browser only.
// The two fields have no id, so Shiny does not bind them and their values never
// reach the app's server. Only characters valid in "user@host" and in Ollama
// model names are accepted, so a value cannot add shell syntax to the code.
(function () {
  var OK = /^[A-Za-z0-9][A-Za-z0-9@._:\/-]*$/;  // no leading "-": not an ssh option
  var FIELDS = [["omf-ssh-host", "user@server"], ["omf-ssh-current", "CURRENT_MODEL"]];

  function apply() {
    var code = document.querySelector('#snippet-code code[data-ssh="1"]');
    if (!code) return;
    if (code.dataset.raw === undefined) code.dataset.raw = code.textContent;
    var text = code.dataset.raw;
    FIELDS.forEach(function (f) {
      var el = document.querySelector("input." + f[0]);
      if (!el) return;
      var v = el.value.trim();
      var bad = v !== "" && !OK.test(v);
      el.classList.toggle("is-invalid", bad);
      if (v !== "" && !bad) text = text.split(f[1]).join(v);
    });
    code.textContent = text;
  }

  document.addEventListener("input", function (e) {
    if (e.target.matches && (e.target.matches("input.omf-ssh-host") || e.target.matches("input.omf-ssh-current"))) apply();
  });
  // The snippet is re-rendered when the model or language changes.
  $(document).on("shiny:value", function (e) {
    if (e.name === "snippet") setTimeout(apply, 0);
  });
})();
