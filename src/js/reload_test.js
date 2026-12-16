// The zoom kept when a watched page is written again: PAGE1 zoomed by the wheel, then PAGE2 opened at the URL it left,
// as the browser's reload does. Both are html pages of foresight with one plot. Used by scripts/check_watch_mesh.sh;
// the stubs are those of viewer_dom_test.js.
//
// Usage: node src/js/reload_test.js PAGE1 PAGE2     (npm ci --prefix src/js first)
"use strict";

var fs = require("fs");
var path = require("path");
var parseHTML = require("linkedom").parseHTML;
var viewer = fs.readFileSync(path.join(__dirname, "viewer.js"), "utf8");

function load(file, hash) {
  var page = fs.readFileSync(file, "utf8").replace(/<script>[\s\S]*<\/script>/, "");
  var dom = parseHTML(page), proto = Object.getPrototypeOf(dom.document.querySelector("svg"));
  var location = {hash: hash, replace: function (u) { this.hash = u; }, reload: function () {}};
  var history = {replaceState: function (s, t, u) { location.hash = u; }};
  proto.getBBox = function () { return {x: 0, y: 0, width: 10, height: 10}; };
  proto.createSVGPoint = function () {
    return {x: 0, y: 0, matrixTransform: function () { return {x: this.x, y: this.y}; }};
  };
  proto.getScreenCTM = function () { return {inverse: function () { return null; }}; };
  new Function("document", "window", "location", "history", "setTimeout", viewer)(
    dom.document, dom.window, location, history, function () {});
  return {window: dom.window, document: dom.document, location: location};
}
function box(p) {
  return p.document.querySelector(".fs-axes .fs-plot").getAttribute("viewBox").split(" ").map(Number);
}

var first = load(process.argv[2], ""), home = box(first), zoomed, again;
var area = first.document.querySelector(".fs-axes").getAttribute("data-area").split(" ").map(Number);
var evt = new first.window.Event("wheel", {bubbles: true, cancelable: true});
Object.assign(evt, {deltaY: -1, button: 0, ctrlKey: false, shiftKey: false, metaKey: false, altKey: false,
  clientX: area[0] + 0.3 * (area[1] - area[0]), clientY: area[2] + 0.6 * (area[3] - area[2])});
first.document.querySelector("svg").dispatchEvent(evt);
zoomed = box(first);
again = box(load(process.argv[3], first.location.hash));
var ok = zoomed[2] < home[2] && zoomed.every(function (v, k) { return Math.abs(v - again[k]) < 1e-9; });
console.log((ok ? "ok   " : "FAIL ") + "the zoom of the first page is kept by the second: " + zoomed.join(" ") +
  " -> " + again.join(" "));
process.exit(ok ? 0 : 1);
