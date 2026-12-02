// Bind a single legend to its owning widget and current layer group.
function bindWmsLegend(map, groupName, id) {
    const container = map.getContainer();
    let previousVisible = false;
    let previousGroup = null;
    function sync() {
        const group = map.layerManager.getLayerGroup(groupName, false);
        const visible = !!group && map.hasLayer(group);
        const legend = Array.from(container.querySelectorAll("[id]"))
            .find(el => el.id === id);
        if (legend) {
            legend.style.display = visible ? "block" : "none";
            if (visible) {
                legend.querySelectorAll("img[data-legend-src]").forEach(img => {
                    if (!img.dataset.legendBound) {
                        img.dataset.legendBound = "true";
                        img.addEventListener("error", () => {
                            img.dataset.legendFailed = "true";
                        });
                        img.addEventListener("load", () => {
                            delete img.dataset.legendFailed;
                        });
                    }
                    const retry = !previousVisible && img.dataset.legendFailed === "true";
                    if (retry) {
                        delete img.dataset.legendFailed;
                        img.removeAttribute("src");
                    }
                    if (!img.hasAttribute("src")) img.src = img.dataset.legendSrc;
                });
            }
        }
        previousVisible = visible;
        previousGroup = group;
    }
    sync();
    map.on("layeradd layerremove", e => {
        const current = map.layerManager.getLayerGroup(groupName, false);
        if (e.layer === current || e.layer === previousGroup) sync();
    });
}
