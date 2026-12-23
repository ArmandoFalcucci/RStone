// The comment box at the bottom of the Feedback page (giscus.app).
// Comments are kept in the repository's Discussions, in the category below.
//
// To switch it on:
//   1. in the repository's settings on GitHub, under Features, tick Discussions
//   2. install the giscus app for the repository: https://github.com/apps/giscus
//   3. on https://giscus.app, enter the repository and choose the category
//      General; the script it shows contains data-repo-id and data-category-id
//   4. copy those two values between the quotes here
//
// While either is empty, the page has no comment box.
var REPO_ID     = "";
var CATEGORY_ID = "";

(function () {
  var box = document.getElementById("rs-comments");
  if (!box || !REPO_ID || !CATEGORY_ID) return;

  function theme() { return document.body.classList.contains("quarto-dark") ? "dark" : "light"; }

  var h = document.createElement("h2");
  h.textContent = "Comments";
  var p = document.createElement("p");
  p.textContent = "For anything short. You sign in with GitHub to write.";
  box.appendChild(h);
  box.appendChild(p);

  var s = document.createElement("script");
  s.src = "https://giscus.app/client.js";
  s.async = true;
  s.crossOrigin = "anonymous";
  var options = {
    "data-repo": "ArmandoFalcucci/RStone",
    "data-repo-id": REPO_ID,
    "data-category": "General",
    "data-category-id": CATEGORY_ID,
    "data-mapping": "specific",
    "data-term": "Comments from the Feedback page",
    "data-strict": "0",
    "data-reactions-enabled": "1",
    "data-emit-metadata": "0",
    "data-input-position": "top",
    "data-theme": theme(),
    "data-lang": "en",
    "data-loading": "lazy"
  };
  Object.keys(options).forEach(function (k) { s.setAttribute(k, options[k]); });
  box.appendChild(s);

  // Follow the page's light and dark theme.
  new MutationObserver(function () {
    var f = document.querySelector("iframe.giscus-frame");
    if (f) f.contentWindow.postMessage({ giscus: { setConfig: { theme: theme() } } }, "https://giscus.app");
  }).observe(document.body, { attributes: true, attributeFilter: ["class"] });
})();
