'use strict';

const assert = require('node:assert/strict');
const fs = require('node:fs');
const path = require('node:path');
const test = require('node:test');
const vm = require('node:vm');

const STATION_LIST_JS = path.resolve(
  __dirname,
  '../../../static-files/js/station-list.js',
);
const STATION_LIST_TABLE_JS = path.resolve(
  __dirname,
  '../../../static-files/js/station-list-table.js',
);

const { buildGridColumns, toStationListRow } = require(STATION_LIST_JS);

function wireVehicleTypes(overrides = {}) {
  const counts = {
    BOOST: 10,
    ICONIC: 11,
    EFIT: 12,
    'EFIT G5': 13,
    CHLOE: 14,
    COSMO: 15,
    ASTRO: 16,
    METRO: 17,
    METRO_BASE: 18,
    METRO_CONNECTED: 19,
    TRAILER: 20,
    ...overrides,
  };
  return Object.entries(counts).map(([vehicle_type_id, count]) => ({
    vehicle_type_id,
    count,
  }));
}

function sampleCard() {
  return {
    station_information: {
      station_id: '7123',
      name: 'Union Station',
      is_charging_station: true,
      capacity: 30,
    },
    station_status: {
      vehicle_types_available: wireVehicleTypes(),
      num_bikes_disabled: 2,
      num_docks_disabled: 4,
    },
  };
}

const stubFormatters = {
  constructLink: (id) => `link:${id}`,
  formatStationType: (type) => `type:${type}`,
};

function leafColumns(gridColumns) {
  return gridColumns.flatMap((col) =>
    typeof col === 'string' ? [col] : col.columns ? col.columns : [col],
  );
}

test('Bikes Available exposes Mechanical, E-Fit, E-Fit G5, Astro before Disabled', () => {
  const cols = buildGridColumns(stubFormatters);
  assert.deepEqual(
    cols.map((col) => (typeof col === 'string' ? col : col.name)),
    ['ID', 'Name', 'Type', '# Docks', 'Bikes Available', 'Disabled'],
  );
  assert.deepEqual(cols[4].columns, ['Mechanical', 'E-Fit', 'E-Fit G5', 'Astro']);
  assert.deepEqual(cols[5].columns, ['Bikes', 'Docks']);
});

test('buildGridColumns rejects missing DOM formatters', () => {
  assert.throws(() => buildGridColumns({}), Error);
});

test('station name cells expose the full station name as a tooltip', () => {
  const nameColumn = buildGridColumns(stubFormatters).find((col) => col.name === 'Name');
  assert.deepEqual(nameColumn.attributes('Bay St / College St (East Side)'), {
    title: 'Bay St / College St (East Side)',
  });
});

test('each leaf header sits over its matching station value', () => {
  const labels = leafColumns(buildGridColumns(stubFormatters)).map((col) =>
    typeof col === 'string' ? col : col.name,
  );
  const row = toStationListRow(sampleCard());
  assert.equal(row.length, labels.length);
  assert.deepEqual(row, ['7123', 'Union Station', 'Charging', 30, 11, 12, 13, 16, 2, 4]);
});

test('vehicle counts match by vehicle_type_id even if server array order changes', () => {
  const card = sampleCard();
  card.station_status.vehicle_types_available.reverse();
  card.station_information.is_charging_station = false;
  assert.deepEqual(toStationListRow(card), [
    '7123',
    'Union Station',
    'Regular',
    30,
    11,
    12,
    13,
    16,
    2,
    4,
  ]);
});

test('missing ASTRO entry renders 0 without disturbing other columns', () => {
  const card = sampleCard();
  card.station_status.vehicle_types_available =
    card.station_status.vehicle_types_available.filter(
      (entry) => entry.vehicle_type_id !== 'ASTRO',
    );
  assert.deepEqual(toStationListRow(card).slice(4), [11, 12, 13, 0, 2, 4]);
});

test('missing vehicle_types_available renders 0 for vehicle cells without disturbing other columns', () => {
  const card = sampleCard();
  card.station_status.vehicle_types_available = undefined;
  assert.deepEqual(toStationListRow(card).slice(4), [0, 0, 0, 0, 2, 4]);
});

test('classic script pair renders global grid once through station-list-table.js', () => {
  const listeners = [];
  const domNode = { id: 'station-list-table' };
  const grids = [];

  class FakeGrid {
    constructor(config) {
      this.config = config;
      this.renderCount = 0;
      grids.push(this);
    }
    render(el) {
      this.renderCount += 1;
      this.renderedElement = el;
    }
  }

  const sandbox = {
    URL,
    URLSearchParams,
    document: {
      addEventListener(type, fn) {
        if (type === 'DOMContentLoaded') listeners.push(fn);
      },
      getElementById(id) {
        return id === 'station-list-table' ? domNode : null;
      },
      createElement(tag) {
        return {
          tagName: tag,
          href: '',
          textContent: '',
          style: {},
          get outerHTML() {
            return tag === 'a'
              ? `<a href="${this.href}">${this.textContent}</a>`
              : `<span>${this.textContent}</span>`;
          },
        };
      },
    },
    window: { location: { href: 'http://localhost/visualization/station-list' } },
    gridjs: { Grid: FakeGrid, html: (html) => html },
  };

  const ctx = vm.createContext(sandbox);
  vm.runInContext(fs.readFileSync(STATION_LIST_TABLE_JS, 'utf8'), ctx, {
    filename: STATION_LIST_TABLE_JS,
  });
  vm.runInContext(fs.readFileSync(STATION_LIST_JS, 'utf8'), ctx, {
    filename: STATION_LIST_JS,
  });

  assert.equal(grids.length, 1);
  assert.equal(grids[0].renderCount, 0);

  for (const fn of listeners) fn();

  assert.equal(grids[0].renderCount, 1);
  assert.equal(grids[0].renderedElement, domNode);

  const { server, columns } = grids[0].config;
  assert.equal(server.url, '/data/station-list');
  assert.deepEqual(Array.from(server.then([sampleCard()])[0]), [
    '7123',
    'Union Station',
    'Charging',
    30,
    11,
    12,
    13,
    16,
    2,
    4,
  ]);
  assert.equal(
    columns[0].formatter('7123'),
    ctx.gridjs.html('<a href="/visualization/station-status?station-id=7123">7123</a>'),
  );
});
