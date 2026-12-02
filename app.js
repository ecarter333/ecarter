// 1. Initialize the map centered on Portland, OR
const map = L.map("map").setView([45.515, -122.654], 12);
// Muted historical-style basemap (CartoDB Positron)
L.tileLayer("https://{s}.basemaps.cartocdn.com/light_all/{z}/{x}/{y}{r}.png", {
attribution: '&copy; OpenStreetMap contributors &copy; CARTO',
subdomains: "abcd",
maxZoom: 19
}).addTo(map);
let geojsonLayer;
let selectedLayer = null;
let currentMetric = "homeownership_rate";
// 2. Color scale helper (YlGnBu palette)
function getColor(val) {
if (val === null || val === undefined || isNaN(val)) return "#dcdcdc"; // No 1920 data
return val > 75 ? "#084081" :
val > 60 ? "#0868ac" :
val > 45 ? "#2b8cbe" :
val > 30 ? "#4eb3d3" :
val > 15 ? "#7bccc4" :
"#ccebc5";
}
// Style each neighborhood polygon
function styleFeature(feature) {
const val = feature.properties[currentMetric];
return {
fillColor: getColor(val),
weight: 1,
opacity: 1,
color: "#444",
fillOpacity: 0.72
};
}
// 3. Render horizontal percentage bars in the sidebar

function renderBar(label, pct) {
if (pct === null || pct === undefined) return "";
const safePct = Math.min(100, Math.max(0, Number(pct).toFixed(1)));
return `
<div class="bar-row">
<div class="bar-label">
<span>${label}</span>
<strong>${safePct}%</strong>
</div>
<div class="bar-track">
<div class="bar-fill" style="width: ${safePct}%;"></div>
</div>
</div>
`;
}
// 4. Populate the left sidebar when a neighborhood is clicked
function updateSidebar(props) {
const panel = document.getElementById("info-panel");
const name = props.neighborhood || props.MAPLABEL || "Unknown Neighborhood";
// Handle areas outside 1920 Portland city limits / parks
if (!props.total_households) {
panel.innerHTML = `
<div class="nbhd-title">${name}</div>
<p class="placeholder-text">
No 1920 census enumeration data available for this boundary (unincorporated in 1920 or non-residential
</p>
`;
return;
}
const ownership = Number(props.homeownership_rate).toFixed(2);
const renterRate = (100 - Number(props.homeownership_rate)).toFixed(2);
// Match these keys to the exact column names exported in your R GeoJSON
panel.innerHTML = `
<div class="nbhd-title">${name} <span style="font-weight:400; font-size:1rem; color:#666;">(1920)</span></
<div class="stat-grid">
<div class="stat-card">
<div class="label">Homeownership</div>
<div class="value">${ownership}%</div>
</div>
<div class="stat-card">
<div class="label">Renter Rate</div>
<div class="value">${renterRate}%</div>
</div>
<div class="stat-card">
<div class="label">Households</div>
<div class="value">${Number(props.total_households).toLocaleString()}</div>
</div>
<div class="stat-card">
<div class="label">Population</div>
<div class="value">${props.total_pop ? Number(props.total_pop).toLocaleString() : "—"}</div>
</div>
</div>
<div class="section-heading">Racial Composition</div>
${renderBar("White", props.pct_white)}
${renderBar("Black", props.pct_black)}
${renderBar("Asian / Pacific Islander", props.pct_asian)}
${renderBar("Other / Indigenous", props.pct_other)}
<div class="section-heading">Leading Ancestries / Birthplaces</div>
<p style="font-size: 0.9rem; line-height: 1.5; color: #333;">
${props.top_ancestry || "Add your top_ancestry column from R here"}
</p>
<div class="section-heading">Common Occupations</div>
<p style="font-size: 0.9rem; line-height: 1.5; color: #333;">
${props.top_occupation || "Add your top_occupation column from R here"}
</p>
`;

}
// 5. Attach hover & click interactivity to every polygon
function onEachFeature(feature, layer) {
const name = feature.properties.neighborhood || feature.properties.MAPLABEL || "";
layer.bindTooltip(name, { sticky: true });
layer.on({
mouseover: (e) => {
const target = e.target;
if (target !== selectedLayer) {
target.setStyle({ weight: 2.5, color: "#000", fillOpacity: 0.85 });
}
},
mouseout: (e) => {
if (e.target !== selectedLayer) {
geojsonLayer.resetStyle(e.target);
}
},
click: (e) => {
// Reset previously clicked neighborhood border
if (selectedLayer) {
geojsonLayer.resetStyle(selectedLayer);
}
selectedLayer = e.target;
selectedLayer.setStyle({ weight: 3, color: "#d9534f", fillOpacity: 0.85 });
selectedLayer.bringToFront();
updateSidebar(feature.properties);
}
});
}
// 6. Load your R-exported GeoJSON file
fetch("portland_1920.geojson")
.then((res) => res.json())
.then((data) => {
geojsonLayer = L.geoJSON(data, {
style: styleFeature,
onEachFeature: onEachFeature
}).addTo(map);
})
.catch((err) => {
console.error("Error loading GeoJSON:", err);
document.getElementById("info-panel").innerHTML =
`<p style="color:#b91c1c;">Could not load <code>portland_1920.geojson</code>. Make sure you are viewing
});
// 7. Handle metric dropdown changes
document.getElementById("metric-select").addEventListener("change", (e) => {
currentMetric = e.target.value;
if (geojsonLayer) {
geojsonLayer.setStyle(styleFeature);
}
});
// 8. Add Map Legend
const legend = L.control({ position: "bottomright" });
legend.onAdd = function () {
const div = L.DomUtil.create("div", "legend");
const grades = [0, 15, 30, 45, 60, 75];
div.innerHTML = "<strong>Percentage (%)</strong><br>";
for (let i = 0; i < grades.length; i++) {
div.innerHTML +=
`<i style="background:${getColor(grades[i] + 1)}"></i> ` +
grades[i] + (grades[i + 1] ? "&ndash;" + grades[i + 1] + "%<br>" : "%+");
}
div.innerHTML += `<br><i style="background:#dcdcdc"></i> No 1920 Data`;
return div;
};
legend.addTo(map);
