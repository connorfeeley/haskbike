"use strict";

const TORONTO_CENTER = [43.6532, -79.3832];
const DEFAULT_ZOOM = 13;
const FOCUS_ZOOM = 16;
const MAX_SEARCH_RESULTS = 8;

const BASEMAP_URL =
  "https://{s}.basemaps.cartocdn.com/rastertiles/voyager/{z}/{x}/{y}{r}.png";
const BASEMAP_ATTRIBUTION =
  '&copy; <a href="https://www.openstreetmap.org/copyright">OpenStreetMap</a> contributors &copy; <a href="https://carto.com/attributions">CARTO</a>';

const AVAILABILITY_STYLE = Object.freeze({
  available: Object.freeze({
    fillColor: "#2e8540",
    strokeColor: "#1f5f2d",
    label: "Bikes & docks available",
  }),
  full: Object.freeze({
    fillColor: "#d97706",
    strokeColor: "#92400e",
    label: "Full (no docks)",
  }),
  empty: Object.freeze({
    fillColor: "#c62828",
    strokeColor: "#8e1c1c",
    label: "Empty (no bikes)",
  }),
  out_of_service: Object.freeze({
    fillColor: "#757575",
    strokeColor: "#424242",
    label: "Out of service",
  }),
});

const AVAILABILITY_ORDER = Object.freeze([
  "available",
  "full",
  "empty",
  "out_of_service",
]);

const CHARGING_RING_STYLE = Object.freeze({
  color: "#0b4f8a",
  weight: 2.5,
  label: "Charging station",
});

const REGULAR_RING_STYLE = Object.freeze({
  color: "#ffffff",
  weight: 1,
});

function toNonNegativeInt(value) {
  const num = Number(value);
  if (!Number.isFinite(num) || num < 0) {
    return 0;
  }
  return Math.trunc(num);
}

function classifyAvailability(status) {
  if (!status || typeof status !== "object") {
    return "out_of_service";
  }

  const isInService = status.status === "IN_SERVICE";
  const isInstalled = Boolean(status.is_installed);
  const isRenting = Boolean(status.is_renting);
  const isReturning = Boolean(status.is_returning);

  if (!isInService || !isInstalled || (!isRenting && !isReturning)) {
    return "out_of_service";
  }

  const bikesAvailable = toNonNegativeInt(
    status.num_bikes_available !== undefined
      ? status.num_bikes_available
      : status.bikesAvailable,
  );
  const docksAvailable = toNonNegativeInt(
    status.num_docks_available !== undefined
      ? status.num_docks_available
      : status.docksAvailable,
  );

  if (bikesAvailable === 0) {
    return "empty";
  }
  if (docksAvailable === 0) {
    return "full";
  }
  return "available";
}

function parseStationRecord(raw) {
  if (
    !raw ||
    typeof raw !== "object" ||
    !raw.station_information ||
    typeof raw.station_information !== "object" ||
    !raw.station_status ||
    typeof raw.station_status !== "object"
  ) {
    return null;
  }

  const info = raw.station_information;
  const status = raw.station_status;

  if (
    info.station_id === null ||
    info.station_id === undefined ||
    String(info.station_id).trim() === ""
  ) {
    return null;
  }

  const id = Number(info.station_id);
  if (!Number.isFinite(id)) {
    return null;
  }

  const lat = Number(info.lat);
  const lon = Number(info.lon);
  if (
    !Number.isFinite(lat) ||
    !Number.isFinite(lon) ||
    lat === 0 ||
    lon === 0 ||
    Math.abs(lat) > 90 ||
    Math.abs(lon) > 180
  ) {
    return null;
  }

  const vehicleCounts = {};
  if (Array.isArray(status.vehicle_types_available)) {
    for (const entry of status.vehicle_types_available) {
      if (entry && typeof entry.vehicle_type_id === "string") {
        vehicleCounts[entry.vehicle_type_id] = toNonNegativeInt(entry.count);
      }
    }
  }

  const bikesAvailable = toNonNegativeInt(status.num_bikes_available);
  const mechanicalAvailable =
    (vehicleCounts.ICONIC || 0) + (vehicleCounts.FIT || 0);

  let nonMechanicalCount = 0;
  let hasOtherVehicleTypes = false;
  for (const [vehicleTypeId, count] of Object.entries(vehicleCounts)) {
    if (vehicleTypeId !== "ICONIC" && vehicleTypeId !== "FIT") {
      hasOtherVehicleTypes = true;
      nonMechanicalCount += count;
    }
  }

  const ebikesAvailable = hasOtherVehicleTypes
    ? nonMechanicalCount
    : Math.max(0, bikesAvailable - mechanicalAvailable);

  const isCharging =
    info.is_charging_station !== undefined
      ? Boolean(info.is_charging_station)
      : Boolean(status.is_charging_station);

  return {
    id,
    name:
      typeof info.name === "string" && info.name.trim() !== ""
        ? info.name
        : `Station #${id}`,
    address: typeof info.address === "string" ? info.address : "",
    lat,
    lon,
    capacity: toNonNegativeInt(info.capacity),
    isCharging,
    isValet: Boolean(info.is_valet_station),
    isVirtual: Boolean(info.is_virtual_station),
    bikesAvailable,
    bikesDisabled: toNonNegativeInt(status.num_bikes_disabled),
    docksAvailable: toNonNegativeInt(status.num_docks_available),
    docksDisabled: toNonNegativeInt(status.num_docks_disabled),
    mechanicalAvailable,
    ebikesAvailable,
    vehicleCounts,
    status: typeof status.status === "string" ? status.status : "UNKNOWN",
    isInstalled: Boolean(status.is_installed),
    isRenting: Boolean(status.is_renting),
    isReturning: Boolean(status.is_returning),
    availabilityState: classifyAvailability(status),
  };
}

function buildStationStatusUrl(baseUrl, stationId, endTime) {
  const base =
    typeof baseUrl === "string" && baseUrl.trim() !== ""
      ? baseUrl.trim()
      : "/visualization/station-status";
  const queryIndex = base.indexOf("?");
  const path = queryIndex >= 0 ? base.slice(0, queryIndex) : base;
  const existingQuery = queryIndex >= 0 ? base.slice(queryIndex + 1) : "";

  const params = new URLSearchParams(existingQuery);
  params.set("station-id", String(stationId));

  if (typeof endTime === "string" && endTime.trim() !== "") {
    params.set("end-time", endTime.trim());
  }

  return `${path}?${params.toString()}`;
}

function filterStations(stations, options) {
  const opts = options || {};
  const typeFilter = opts.typeFilter || "all";
  const normalizedQuery =
    typeof opts.query === "string" ? opts.query.trim().toLowerCase() : "";

  return stations.filter((station) => {
    if (typeFilter === "charging" && !station.isCharging) {
      return false;
    }
    if (typeFilter === "regular" && station.isCharging) {
      return false;
    }
    if (normalizedQuery === "") {
      return true;
    }

    return (
      station.name.toLowerCase().includes(normalizedQuery) ||
      String(station.id).toLowerCase().includes(normalizedQuery) ||
      station.address.toLowerCase().includes(normalizedQuery)
    );
  });
}

function isCoarsePointer() {
  return (
    typeof window !== "undefined" &&
    typeof window.matchMedia === "function" &&
    window.matchMedia("(pointer: coarse)").matches
  );
}

function getMarkerRadius() {
  return isCoarsePointer() ? 8 : 6;
}

function createElement(tag, className, text) {
  const el = document.createElement(tag);
  if (className) {
    el.className = className;
  }
  if (text !== undefined) {
    el.textContent = text;
  }
  return el;
}

function renderLegend(legendEl) {
  if (!legendEl) {
    return;
  }
  legendEl.textContent = "";

  const list = createElement("ul", "station-map-legend-list");

  for (const stateKey of AVAILABILITY_ORDER) {
    const style = AVAILABILITY_STYLE[stateKey];
    const item = createElement("li", "station-map-legend-item");
    const swatch = createElement("span", "station-map-legend-swatch");
    swatch.style.backgroundColor = style.fillColor;
    swatch.style.borderColor = style.strokeColor;
    swatch.setAttribute("aria-hidden", "true");

    const label = createElement("span", "station-map-legend-label", style.label);
    item.appendChild(swatch);
    item.appendChild(label);
    list.appendChild(item);
  }

  const chargingItem = createElement("li", "station-map-legend-item");
  const chargingSwatch = createElement(
    "span",
    "station-map-legend-swatch station-map-legend-swatch--charging",
  );
  chargingSwatch.style.borderColor = CHARGING_RING_STYLE.color;
  chargingSwatch.setAttribute("aria-hidden", "true");

  const chargingLabel = createElement(
    "span",
    "station-map-legend-label",
    CHARGING_RING_STYLE.label,
  );
  chargingItem.appendChild(chargingSwatch);
  chargingItem.appendChild(chargingLabel);
  list.appendChild(chargingItem);

  legendEl.appendChild(list);
}

function buildBadge(text, modifierClass) {
  return createElement(
    "span",
    `station-map-badge station-map-badge--${modifierClass}`,
    text,
  );
}

function buildStatRow(label, value, detail) {
  const row = createElement("div", "station-map-popup-stat-row");
  const dt = createElement("dt", "station-map-popup-stat-label", label);
  const dd = createElement("dd", "station-map-popup-stat-value");
  const strong = createElement("strong", "station-map-popup-stat-number", value);
  dd.appendChild(strong);

  if (detail) {
    const detailSpan = createElement(
      "span",
      "station-map-popup-stat-detail",
      ` ${detail}`,
    );
    dd.appendChild(detailSpan);
  }

  row.appendChild(dt);
  row.appendChild(dd);
  return row;
}

function buildPopupElement(station, statusBaseUrl, endTime) {
  const root = createElement("div", "station-map-popup");

  const header = createElement("div", "station-map-popup-header");
  const title = createElement("h3", "station-map-popup-title", station.name);
  const idBadge = createElement(
    "span",
    "station-map-popup-id",
    `#${station.id}`,
  );
  header.appendChild(title);
  header.appendChild(idBadge);
  root.appendChild(header);

  const badges = createElement("div", "station-map-popup-badges");
  badges.appendChild(
    station.isCharging
      ? buildBadge("Charging", "charging")
      : buildBadge("Regular", "regular"),
  );
  if (station.isValet) {
    badges.appendChild(buildBadge("Valet", "meta"));
  }
  if (station.isVirtual) {
    badges.appendChild(buildBadge("Virtual", "meta"));
  }
  if (station.availabilityState === "out_of_service") {
    badges.appendChild(buildBadge("Out of Service", "oos"));
  }
  root.appendChild(badges);

  const stats = createElement("dl", "station-map-popup-stats");
  const ebikeWord = station.ebikesAvailable === 1 ? "e-bike" : "e-bikes";
  const bikeBreakdown = `(${station.mechanicalAvailable} mechanical, ${station.ebikesAvailable} ${ebikeWord})`;
  stats.appendChild(
    buildStatRow("Bikes available", String(station.bikesAvailable), bikeBreakdown),
  );
  stats.appendChild(
    buildStatRow("Docks available", String(station.docksAvailable)),
  );
  if (station.bikesDisabled > 0) {
    stats.appendChild(
      buildStatRow("Disabled bikes", String(station.bikesDisabled)),
    );
  }
  if (station.docksDisabled > 0) {
    stats.appendChild(
      buildStatRow("Disabled docks", String(station.docksDisabled)),
    );
  }
  stats.appendChild(buildStatRow("Capacity", String(station.capacity)));
  root.appendChild(stats);

  const cta = createElement("a", "station-map-popup-cta", "View Station Status");
  cta.href = buildStationStatusUrl(statusBaseUrl, station.id, endTime);
  root.appendChild(cta);

  return root;
}

function formatStatusCount(visibleCount, totalCount, typeFilter) {
  if (typeFilter === "charging") {
    const noun = visibleCount === 1 ? "station" : "stations";
    return `Showing ${visibleCount} charging ${noun}`;
  }
  if (typeFilter === "regular") {
    const noun = visibleCount === 1 ? "station" : "stations";
    return `Showing ${visibleCount} regular ${noun}`;
  }
  return `Showing ${visibleCount} of ${totalCount} stations`;
}

function initStationMap() {
  const mapEl = document.getElementById("station-map");
  if (!mapEl) {
    return;
  }

  const statusEl = document.getElementById("station-map-status");
  const legendEl = document.getElementById("station-map-legend");
  const searchInput = document.getElementById("station-map-search");
  const searchResultsEl = document.getElementById("station-map-search-results");
  const searchWrap = mapEl
    .closest(".station-map-content")
    ?.querySelector(".station-map-search-wrap");
  const filterInputs = Array.from(
    document.querySelectorAll('input[name="station-map-type"]'),
  );

  renderLegend(legendEl);

  if (typeof window.L === "undefined") {
    if (statusEl) {
      statusEl.textContent = "Failed to load map library.";
    }
    return;
  }

  const stationsUrl = mapEl.dataset.stationsUrl || "/data/station-list";
  const statusBaseUrl =
    mapEl.dataset.stationStatusBase || "/visualization/station-status";
  const selectedStationIdRaw = mapEl.dataset.selectedStationId;
  const selectedStationId =
    selectedStationIdRaw && selectedStationIdRaw.trim() !== ""
      ? Number(selectedStationIdRaw)
      : null;
  const endTime = mapEl.dataset.endTime || "";

  const coarse = isCoarsePointer();
  const canvasRenderer = window.L.canvas({
    padding: 0.5,
    tolerance: coarse ? 10 : 4,
  });

  const map = window.L.map(mapEl, {
    preferCanvas: true,
    center: TORONTO_CENTER,
    zoom: DEFAULT_ZOOM,
  });

  window.L.tileLayer(BASEMAP_URL, {
    subdomains: "abcd",
    maxZoom: 20,
    attribution: BASEMAP_ATTRIBUTION,
  }).addTo(map);

  const markerLayer = window.L.layerGroup().addTo(map);

  let allStations = [];
  const stationById = new Map();
  const markerById = new Map();
  let currentTypeFilter = getActiveTypeFilter();
  let currentMatches = [];
  let activeResultIndex = -1;

  function getActiveTypeFilter() {
    const checked = filterInputs.find((input) => input.checked);
    return checked ? checked.value : "all";
  }

  function getPopupMaxWidth() {
    return Math.min(280, Math.floor(window.innerWidth * 0.78));
  }

  function setStatusLoading() {
    if (!statusEl) {
      return;
    }
    statusEl.classList.remove("station-map-status--error");
    statusEl.textContent = "Loading stations...";
  }

  function setStatusCount(visibleCount) {
    if (!statusEl) {
      return;
    }
    statusEl.classList.remove("station-map-status--error");
    statusEl.textContent = formatStatusCount(
      visibleCount,
      allStations.length,
      currentTypeFilter,
    );
  }

  function setStatusError(message) {
    if (!statusEl) {
      return;
    }
    statusEl.classList.add("station-map-status--error");
    statusEl.textContent = "";

    const msgSpan = createElement("span", "station-map-error-text", message);
    const retryBtn = createElement("button", "station-map-retry-btn", "Retry");
    retryBtn.type = "button";
    retryBtn.addEventListener("click", () => {
      loadStations();
    });

    statusEl.appendChild(msgSpan);
    statusEl.appendChild(retryBtn);
  }

  function closeSearchDropdown() {
    if (!searchResultsEl) {
      return;
    }
    searchResultsEl.textContent = "";
    searchResultsEl.classList.remove("is-open");
    activeResultIndex = -1;
  }

  function focusStation(stationId) {
    const station = stationById.get(stationId);
    const marker = markerById.get(stationId);
    if (!station || !marker) {
      return;
    }

    if (!markerLayer.hasLayer(marker)) {
      markerLayer.addLayer(marker);
    }

    map.setView([station.lat, station.lon], FOCUS_ZOOM, { animate: true });
    marker.openPopup();
  }

  function updateHighlightedOption() {
    if (!searchResultsEl) {
      return;
    }
    const items = searchResultsEl.querySelectorAll(".station-map-search-result");
    items.forEach((item, index) => {
      const isSelected = index === activeResultIndex;
      item.classList.toggle("is-active", isSelected);
      item.setAttribute("aria-selected", isSelected ? "true" : "false");
    });
  }

  function renderSearchResults() {
    if (!searchInput || !searchResultsEl) {
      return;
    }
    const query = searchInput.value.trim();
    if (query === "") {
      currentMatches = [];
      closeSearchDropdown();
      return;
    }

    currentMatches = filterStations(allStations, {
      typeFilter: currentTypeFilter,
      query,
    }).slice(0, MAX_SEARCH_RESULTS);

    searchResultsEl.textContent = "";
    activeResultIndex = -1;

    if (currentMatches.length === 0) {
      const emptyItem = createElement(
        "li",
        "station-map-search-empty",
        "No matching stations",
      );
      searchResultsEl.appendChild(emptyItem);
      searchResultsEl.classList.add("is-open");
      return;
    }

    for (const station of currentMatches) {
      const item = createElement("li", "station-map-search-result");
      item.setAttribute("role", "option");
      item.setAttribute("aria-selected", "false");

      const button = createElement("button", "station-map-search-result-btn");
      button.type = "button";

      const topLine = createElement("span", "station-map-search-result-top");
      topLine.appendChild(
        createElement("span", "station-map-search-result-name", station.name),
      );
      topLine.appendChild(
        createElement("span", "station-map-search-result-id", `#${station.id}`),
      );

      const metaLine = createElement("span", "station-map-search-result-meta");
      const bikeLabel = station.bikesAvailable === 1 ? "bike" : "bikes";
      const dockLabel = station.docksAvailable === 1 ? "dock" : "docks";
      metaLine.appendChild(
        createElement(
          "span",
          "station-map-search-result-counts",
          `${station.bikesAvailable} ${bikeLabel} · ${station.docksAvailable} ${dockLabel}`,
        ),
      );

      if (station.isCharging) {
        metaLine.appendChild(
          createElement("span", "station-map-search-result-tag", "Charging"),
        );
      }

      button.appendChild(topLine);
      button.appendChild(metaLine);
      button.addEventListener("click", () => {
        searchInput.value = station.name;
        closeSearchDropdown();
        focusStation(station.id);
      });

      item.appendChild(button);
      searchResultsEl.appendChild(item);
    }

    searchResultsEl.classList.add("is-open");
  }

  function applyTypeFilter() {
    currentTypeFilter = getActiveTypeFilter();
    const visibleStations = filterStations(allStations, {
      typeFilter: currentTypeFilter,
      query: "",
    });

    markerLayer.clearLayers();
    for (const station of visibleStations) {
      const marker = markerById.get(station.id);
      if (marker) {
        markerLayer.addLayer(marker);
      }
    }

    setStatusCount(visibleStations.length);

    if (searchInput && searchInput.value.trim() !== "") {
      renderSearchResults();
    }
  }

  function createStationMarker(station, radius) {
    const fillStyle =
      AVAILABILITY_STYLE[station.availabilityState] ||
      AVAILABILITY_STYLE.out_of_service;
    const ringStyle = station.isCharging
      ? CHARGING_RING_STYLE
      : REGULAR_RING_STYLE;

    const marker = window.L.circleMarker([station.lat, station.lon], {
      renderer: canvasRenderer,
      radius,
      fillColor: fillStyle.fillColor,
      fillOpacity: 0.9,
      color: ringStyle.color,
      weight: ringStyle.weight,
      opacity: 1,
    });

    marker.bindPopup(
      () => buildPopupElement(station, statusBaseUrl, endTime),
      {
        maxWidth: getPopupMaxWidth(),
        minWidth: 210,
        autoPanPadding: [16, 16],
      },
    );

    return marker;
  }

  async function loadStations() {
    setStatusLoading();
    const fetchStart = performance.now();

    try {
      const response = await fetch(stationsUrl, {
        headers: { Accept: "application/json" },
      });
      if (!response.ok) {
        throw new Error(`HTTP ${response.status}`);
      }
      const payload = await response.json();
      const fetchMs = performance.now() - fetchStart;

      if (!Array.isArray(payload)) {
        throw new Error("Unexpected station list response format");
      }

      const renderStart = performance.now();
      const parsedStations = [];
      stationById.clear();
      markerById.clear();

      const radius = getMarkerRadius();

      for (const raw of payload) {
        const station = parseStationRecord(raw);
        if (!station) {
          continue;
        }
        parsedStations.push(station);
        stationById.set(station.id, station);
        markerById.set(station.id, createStationMarker(station, radius));
      }

      allStations = parsedStations;
      applyTypeFilter();

      const renderMs = performance.now() - renderStart;
      window.__stationMapMetrics = {
        stationCount: allStations.length,
        renderMs,
        fetchMs,
      };

      if (selectedStationId !== null && Number.isFinite(selectedStationId)) {
        focusStation(selectedStationId);
      }
    } catch (_err) {
      setStatusError("Could not load station data. ");
    }
  }

  for (const input of filterInputs) {
    input.addEventListener("change", () => {
      applyTypeFilter();
    });
  }

  if (searchInput) {
    searchInput.addEventListener("input", () => {
      renderSearchResults();
    });

    searchInput.addEventListener("focus", () => {
      if (searchInput.value.trim() !== "") {
        renderSearchResults();
      }
    });

    searchInput.addEventListener("keydown", (event) => {
      if (event.key === "Escape") {
        closeSearchDropdown();
        return;
      }

      if (event.key === "ArrowDown" && currentMatches.length > 0) {
        event.preventDefault();
        activeResultIndex = (activeResultIndex + 1) % currentMatches.length;
        updateHighlightedOption();
        return;
      }

      if (event.key === "ArrowUp" && currentMatches.length > 0) {
        event.preventDefault();
        activeResultIndex =
          activeResultIndex <= 0
            ? currentMatches.length - 1
            : activeResultIndex - 1;
        updateHighlightedOption();
        return;
      }

      if (event.key === "Enter" && currentMatches.length > 0) {
        event.preventDefault();
        const picked =
          activeResultIndex >= 0
            ? currentMatches[activeResultIndex]
            : currentMatches[0];
        searchInput.value = picked.name;
        closeSearchDropdown();
        focusStation(picked.id);
      }
    });
  }

  document.addEventListener("click", (event) => {
    if (searchWrap && !searchWrap.contains(event.target)) {
      closeSearchDropdown();
    }
  });

  window.addEventListener("resize", () => {
    map.invalidateSize();
  });

  const menuLink = document.getElementById("menuLink");
  if (menuLink) {
    menuLink.addEventListener("click", () => {
      window.setTimeout(() => {
        map.invalidateSize();
      }, 250);
    });
  }

  const layoutEl = document.getElementById("layout");
  if (layoutEl) {
    layoutEl.addEventListener("transitionend", () => {
      map.invalidateSize();
    });
  }

  loadStations();
}

if (typeof document !== "undefined") {
  document.addEventListener("DOMContentLoaded", initStationMap);
}

if (typeof module !== "undefined" && module.exports) {
  module.exports = {
    AVAILABILITY_STYLE,
    AVAILABILITY_ORDER,
    CHARGING_RING_STYLE,
    REGULAR_RING_STYLE,
    classifyAvailability,
    parseStationRecord,
    buildStationStatusUrl,
    filterStations,
  };
}
