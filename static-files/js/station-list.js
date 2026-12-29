const STATION_LIST_COLUMN_SPECS = [
  {
    name: "ID",
    width: 52,
    formatter: "constructLink",
    extract: (card) => card.station_information.station_id,
  },
  {
    name: "Name",
    width: 190,
    attributes: (value) => (value ? { title: String(value) } : {}),
    extract: (card) => card.station_information.name,
  },
  {
    name: "Type",
    width: 78,
    formatter: "formatStationType",
    extract: (card) =>
      card.station_information.is_charging_station ? "Charging" : "Regular",
  },
  {
    name: "# Docks",
    width: 84,
    extract: (card) => card.station_information.capacity,
  },
  {
    name: "Bikes Available",
    width: 400,
    children: [
      { name: "Mechanical", extract: vehicleTypeCount("ICONIC") },
      { name: "E-Fit", extract: vehicleTypeCount("EFIT") },
      { name: "E-Fit G5", extract: vehicleTypeCount("EFIT G5") },
      { name: "Astro", extract: vehicleTypeCount("ASTRO") },
    ],
  },
  {
    name: "Disabled",
    width: 144,
    children: [
      { name: "Bikes", extract: (card) => card.station_status.num_bikes_disabled },
      { name: "Docks", extract: (card) => card.station_status.num_docks_disabled },
    ],
  },
];

const LEAF_COLUMN_SPECS = STATION_LIST_COLUMN_SPECS.flatMap((spec) =>
  spec.children ? spec.children : [spec],
);

function vehicleCountByTypeId(vehicleTypesAvailable, vehicleTypeId) {
  if (!Array.isArray(vehicleTypesAvailable)) {
    return 0;
  }
  const match = vehicleTypesAvailable.find(
    (entry) => entry != null && entry.vehicle_type_id === vehicleTypeId,
  );
  return match && Number.isFinite(match.count) ? match.count : 0;
}

function vehicleTypeCount(vehicleTypeId) {
  return (card) =>
    vehicleCountByTypeId(
      card.station_status.vehicle_types_available,
      vehicleTypeId,
    );
}

function toGridLeafColumn(spec, formatters) {
  if (!spec.width && !spec.formatter && !spec.attributes) {
    return spec.name;
  }
  const column = { name: spec.name };
  if (spec.width) {
    column.width = spec.width;
  }
  if (spec.attributes) {
    column.attributes = spec.attributes;
  }
  if (spec.formatter) {
    const formatter = formatters[spec.formatter];
    if (typeof formatter !== "function") {
      throw new Error(`Missing column formatter: ${spec.formatter}`);
    }
    column.formatter = formatter;
  }
  return column;
}

function buildGridColumns(formatters) {
  return STATION_LIST_COLUMN_SPECS.map((spec) =>
    spec.children
      ? {
          name: spec.name,
          width: spec.width,
          columns: spec.children.map((child) =>
            toGridLeafColumn(child, formatters),
          ),
        }
      : toGridLeafColumn(spec, formatters),
  );
}

function toStationListRow(card) {
  return LEAF_COLUMN_SPECS.map((spec) => spec.extract(card));
}

const grid =
  typeof document !== "undefined"
    ? new gridjs.Grid({
        ...tableBase,
        style: {
          ...tableBase.style,
          th: { padding: "14px 6px" },
          td: {
            padding: "12px 6px",
            overflow: "hidden",
            textOverflow: "ellipsis",
          },
        },
        columns: buildGridColumns({ constructLink, formatStationType }),
        server: {
          url: "/data/station-list",
          then: (data) => data.map(toStationListRow),
        },
      })
    : null;

if (typeof module !== "undefined" && module.exports) {
  module.exports = {
    buildGridColumns,
    toStationListRow,
  };
}
