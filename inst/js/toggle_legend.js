
function toggleLegend(groupName, show) {
    let id = groupName.replaceAll(' ', '_').replaceAll('.', '_').replaceAll(',', '_').replaceAll("'", '_');
    let legend = document.getElementById(id);
    if (!legend) return;
    if (show) {
        legend.querySelectorAll('img[data-legend-src]').forEach(img => {
            if (!img.hasAttribute('src')) img.src = img.dataset.legendSrc;
        });
    }
    legend.style.display = show ? 'block' : 'none';
}
