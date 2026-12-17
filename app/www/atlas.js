"use strict";

// Reprojection and GeoJSON rounding can give adjacent vertices the same
// position. Keep every feature, including retraced segments and later visits.
function removeRepeatedVertices(line) {
  return line.filter((point, i) => i === 0 ||
    point[0] !== line[i - 1][0] || point[1] !== line[i - 1][1]);
}

function displayGeometry(json) {
  const geo = JSON.parse(json);
  for (const f of geo.features || [geo]) {
    const g = f.geometry;
    if (g.type === "LineString") g.coordinates = removeRepeatedVertices(g.coordinates);
    if (g.type === "MultiLineString") g.coordinates = g.coordinates.map(removeRepeatedVertices);
  }
  return geo;
}

// The local Leaflet widget supplies Leaflet, Shiny and the initial geometry.
window.setupAtlas = function(map, data) {
  const root = document.querySelector("main");
  const byId = id => document.getElementById(id);
  const send = (key, value) => Shiny.setInputValue(key, value, {priority: "event"});
  const on = (name, fn) => Shiny.addCustomMessageHandler(name, fn);
  const terrain = L.imageOverlay(data.terrain.url, data.terrain.bounds, {opacity: 0.64});
  const layers = {};
  const inventory = {};
  let highlight, showPoints = true;
  let clickLocation, pendingPopup;
  const popup = L.popup({maxWidth: 390, autoPanPadding: [18, 30]});
  const legend = root.querySelector(".legend");
  function avoidOverlap() {
    const box = map.getContainer().querySelector(".leaflet-popup");
    if (!box || !map.hasLayer(popup)) return legend.classList.remove("covered");
    const a = box.getBoundingClientRect(), b = legend.getBoundingClientRect();
    legend.classList.toggle("covered", a.right > b.left && a.left < b.right &&
      a.bottom > b.top && a.top < b.bottom);
  }
  map.on("popupopen moveend resize", avoidOverlap);
  map.on("popupclose", () => legend.classList.remove("covered"));
  new ResizeObserver(avoidOverlap).observe(legend);
  const colors = {elk: "#ae561c", deer: "#5642ab", inventory: "#006b63"};
  const boundary = {color: colors.inventory, weight: 1.6, fillOpacity: 0.16};
  on("geometry", ({name, json}) => {
    const isInventory = name === "inventory";
    const isArea = name.endsWith("Area");
    const color = colors[name.replace("Area", "")];
    layers[name] = L.geoJSON(displayGeometry(json), {
      interactive: isInventory, bubblingMouseEvents: false,
      style: isInventory ? boundary : {
        color, weight: isArea ? 1 : 1.35, opacity: 0.6, fillOpacity: 0.14
      },
      onEachFeature(feature, layer) {
        if (!isInventory) return;
        const key = feature.properties.key;
        inventory[key] = layer;
        layer.on("click", event => {
          if (!pick(event)) {
            clickLocation = event.latlng;
            send("polygon", key);
          }
        });
      }
    });
  });

  // One canvas and one hit test for the entire observation layer. Coordinates
  // are projected once. A mark always refers back to an original pair index.
  const canvas = L.DomUtil.create("canvas", "atlasPoints leaflet-zoom-hide", map.getPanes().overlayPane);
  const ctx = canvas.getContext("2d");
  const projected = data.lon.map((lon, i) => map.project([data.lat[i], lon], 0));
  let marks = {loc: [], color: [], palette: []};
  let visible = [];
  const latLng = id => [data.lat[id - 1], data.lon[id - 1]];
  function draw() {
    const size = map.getSize();
    const scale = window.devicePixelRatio || 1;
    const top = map.containerPointToLayerPoint([0, 0]);
    L.DomUtil.setPosition(canvas, top);
    canvas.style.width = size.x + "px";
    canvas.style.height = size.y + "px";
    canvas.width = size.x * scale;
    canvas.height = size.y * scale;
    ctx.scale(scale, scale);
    visible = [];
    if (!showPoints) return;
    const origin = map.getPixelOrigin().add(top);
    const zoom = map.getZoomScale(map.getZoom(), 0);
    const radius = Math.min(6, Math.max(2.5, map.getZoom() - 9));
    ctx.globalAlpha = 0.86;
    for (let i = 0; i < marks.loc.length; i++) {
      const key = marks.loc[i];
      const p = projected[key - 1];
      const x = p.x * zoom - origin.x, y = p.y * zoom - origin.y;
      if (x < -8 || x > size.x + 8 || y < -8 || y > size.y + 8) continue;
      visible.push({key, x, y, flagged: marks.flagged && marks.flagged[i]});
      const category = marks.color[i];
      ctx.beginPath();
      ctx.arc(x, y, radius, 0, 2 * Math.PI);
      ctx.globalAlpha = marks.flagged ? 0.22 : 0.86;
      ctx.fillStyle = category ? marks.palette[category - 1] : "#fff";
      ctx.fill();
      if (!category || radius > 3) {
        ctx.lineWidth = category ? 0.8 : 2;
        ctx.strokeStyle = category ? "#fff" : "#731099";
        ctx.stroke();
      }
    }
    if (marks.flagged) {
      ctx.globalAlpha = 1;
      ctx.fillStyle = "#ffdc5a";
      ctx.strokeStyle = "#49341b";
      ctx.lineWidth = 1;
      for (const mark of visible) {
        if (!mark.flagged) continue;
        ctx.beginPath();
        ctx.arc(mark.x, mark.y, radius + 1, 0, 2 * Math.PI);
        ctx.fill();
        ctx.stroke();
      }
    }
    if (highlight) {
      const p = projected[highlight - 1];
      ctx.globalAlpha = 1;
      ctx.beginPath();
      ctx.arc(p.x * zoom - origin.x, p.y * zoom - origin.y, radius + 5, 0, 2 * Math.PI);
      ctx.strokeStyle = "#fff"; ctx.lineWidth = 5; ctx.stroke();
      ctx.strokeStyle = "#132d35"; ctx.lineWidth = 2.5; ctx.stroke();
    }
  }
  function pick(event) {
    const p = event.containerPoint;
    let distance = 64, nearest;
    for (const mark of visible) {
      const d = (mark.x - p.x) ** 2 + (mark.y - p.y) ** 2;
      if (d < distance) { distance = d; nearest = mark.key; }
    }
    if (nearest) send("point", nearest);
    return Boolean(nearest);
  }
  map.on("moveend resize", draw);
  map.on("click", pick);
  on("marks", values => { marks = values; draw(); });
  on("highlight", ({loc}) => { highlight = loc; draw(); });
  on("zoomTo", ({loc}) => map.setView(latLng(loc), Math.max(16, map.getZoom())));
  function showPopup() {
    if (!pendingPopup) return;
    const {key, html, zoom} = pendingPopup;
    const layer = inventory[key];
    if (!layer || !map.hasLayer(layer)) return;
    if (zoom) map.fitBounds(layer.getBounds(), {padding: [42, 42], maxZoom: 17, animate: false});
    popup.setLatLng(zoom ? layer.getBounds().getCenter() : clickLocation)
      .setContent(html).openOn(map);
    popup.getElement().querySelector(".releaseArea").onclick = () => send("releaseArea", true);
    pendingPopup = null;
  }
  on("areaPopup", message => { pendingPopup = message; showPopup(); });
  on("visibility", ({show, relief, points, key, areas, colors, thematic}) => {
    function toggle(layer, enabled) {
      if (enabled && !map.hasLayer(layer)) layer.addTo(map);
      if (!enabled && map.hasLayer(layer)) map.removeLayer(layer);
    }
    toggle(terrain, relief);
    for (const name in layers) toggle(layers[name], show[name]);
    byId("fitLines").hidden = !(show.elk || show.deer);
    const matching = new Set(areas);
    if (!show.inventory || !matching.has(key)) map.closePopup(popup);
    if (layers.inventory) {
      for (const [id, layer] of Object.entries(inventory)) {
        const number = Number(id);
        if (!matching.has(number)) {
          layers.inventory.removeLayer(layer);
          continue;
        }
        if (!layers.inventory.hasLayer(layer)) layers.inventory.addLayer(layer);
        const fill = colors ? colors[number - 1] : boundary.color;
        layer.setStyle({
          color: number === key ? "#102b32" : thematic ? "#374850" : boundary.color,
          weight: number === key ? 3 : thematic ? 1.1 : boundary.weight,
          fillColor: fill, fillOpacity: thematic ? 0.72 : number === key ? 0.32 : boundary.fillOpacity
        });
      }
      if (show.inventory) layers.inventory.bringToFront();
    }
    showPopup();
    if (byId("fitAreas")) byId("fitAreas").disabled = !show.inventory || !areas.length;
    showPoints = points;
    draw();
  });

  function fit(ids) {
    if (!ids.length) return;
    const bounds = L.latLngBounds(ids.map(latLng));
    map.fitBounds(bounds, {padding: [24, 24], maxZoom: 18});
  }
  byId("home").onclick = () => fit(projected.map((_, i) => i + 1));
  byId("fit").onclick = () => fit(marks.loc);
  if (byId("fitAreas")) byId("fitAreas").onclick = () => {
    if (!layers.inventory) return;
    const bounds = layers.inventory.getBounds();
    if (bounds.isValid()) map.fitBounds(bounds, {padding: [24, 24], maxZoom: 17});
  };
  byId("fitLines").onclick = () => {
    const bounds = L.latLngBounds([]);
    for (const name of ["elk", "deer"]) {
      if (layers[name] && map.hasLayer(layers[name])) bounds.extend(layers[name].getBounds());
    }
    if (bounds.isValid()) map.fitBounds(bounds, {padding: [24, 24]});
  };
  byId("sidebarToggle").onclick = () => root.classList.toggle("flipSidebar");
  const compare = byId("compareToggle");
  function showComparison(open) {
    root.classList.toggle("showCompare", open);
    compare.setAttribute("aria-expanded", String(open));
    byId("map").parentElement.inert = open;
    byId("drawer").inert = open;
    if (open && window.matchMedia("(max-width:760px)").matches) root.classList.remove("flipSidebar");
    window.dispatchEvent(new Event("resize"));
  }
  if (compare) {
    on("returnMap", close => { if (close) showComparison(false); });
    compare.onclick = () => showComparison(!root.classList.contains("showCompare"));
    byId("closeCompare").onclick = () => showComparison(false);
  }
  function toggleTable() {
    if (root.classList.contains("showCompare")) {
      showComparison(false);
      if (root.classList.contains("showTable")) return;
    }
    const open = root.classList.toggle("showTable");
    byId("tableToggle").setAttribute("aria-expanded", String(open));
    window.dispatchEvent(new Event("resize"));
  }
  byId("tableToggle").onclick = toggleTable;
  byId("closeTable").onclick = toggleTable;
  document.addEventListener("click", event => {
    if (event.target.closest("#clearRange")) send("clearHighlight", true);
    const el = event.target.closest("[data-step],[data-row],[data-sort],[data-area-sort],[data-census]");
    if (!el) return;
    if (el.dataset.step) send("step", el.dataset.step);
    if (el.dataset.row) send("rowPick", Number(el.dataset.row));
    if (el.dataset.sort) send("sortField", el.dataset.sort);
    if (el.dataset.areaSort) send("areaSort", el.dataset.areaSort);
    if (el.dataset.census) send("censusRow", Number(el.dataset.census));
  });
  document.addEventListener("keydown", event => {
    if (event.key === "Enter" && event.target.matches("tr[data-row],tr[data-census]")) event.target.click();
  });
  new ResizeObserver(() => map.invalidateSize({pan: false})).observe(map.getContainer());
  send("atlasReady", true);
};
