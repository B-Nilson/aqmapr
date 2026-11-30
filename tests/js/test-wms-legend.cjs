const assert = require("node:assert/strict");
const fs = require("node:fs");
const vm = require("node:vm");
const path = require("node:path");
const test = require("node:test");
const context = vm.createContext({});
vm.runInContext(fs.readFileSync(path.join(__dirname, "../../inst/js/toggle_legend.js"), "utf8"), context);

function fixture(active = false) {
    let group = {}, visible = active, listener;
    const requests = [], events = {}, attrs = {};
    const img = {
        dataset: { legendSrc: "legend.png" },
        addEventListener: (name, fn) => { events[name] = fn; },
        hasAttribute: name => Object.hasOwn(attrs, name),
        removeAttribute: name => { delete attrs[name]; },
        set src(value) { attrs.src = value; requests.push(value); }
    };
    const legend = { id: "shared", style: {}, querySelectorAll: () => [img] };
    const map = {
        getContainer: () => ({ querySelectorAll: () => [legend] }),
        layerManager: { getLayerGroup: () => group },
        hasLayer: g => g === group && visible,
        on: (_, fn) => { listener = fn; }
    };
    return { map, legend, requests, events,
        toggle(on) { visible = on; listener({ layer: group }); },
        replace() { const old = group; group = {}; listener({ layer: old }); }
    };
}
test("disabled legends never request images; successful toggles reuse them", () => {
    const f = fixture();
    context.bindWmsLegend(f.map, "shared", "shared");
    assert.equal(f.legend.style.display, "none");
    assert.equal(f.requests.length, 0);
    f.toggle(true);
    f.events.load();
    f.toggle(false);
    f.toggle(true);
    assert.equal(f.requests.length, 1);
});
test("failed legend retries only on reactivation", () => {
    const f = fixture(true);
    context.bindWmsLegend(f.map, "shared", "shared");
    f.events.error();
    f.toggle(true);
    assert.equal(f.requests.length, 1);
    f.toggle(false);
    f.toggle(true);
    assert.equal(f.requests.length, 2);
});
test("maps with shared IDs remain independent; group replacement is tracked", () => {
    const a = fixture(), b = fixture();
    context.bindWmsLegend(a.map, "shared", "shared");
    context.bindWmsLegend(b.map, "shared", "shared");
    a.toggle(true);
    assert.equal(b.requests.length, 0);
    a.replace();
    a.toggle(false);
    assert.equal(a.legend.style.display, "none");
    a.toggle(true);
    assert.equal(a.requests.length, 1);
});
