# Revision history for haskbike

## 0.0.0.1 -- 2023-03-18

* First version. Released on an unsuspecting world.

## 1.1.0 -- 2023-11-21

* Added support for export of performance data as CSV.

## 1.2.0 -- 2023-11-29

* Added database support for system information.

## 1.3.0 -- 2023-12-12

* Log query results (success, errors) to table.
* Replaced the messy polling implementation that I hated.

## 1.3.1 -- 2023-12-12

* Fix tests broken by prior refactoring.

## 1.3.2 -- 2023-12-13

* Show latest time the bike share Toronto API was queried in the sidebar.

## 2.0.0 -- 2023-12-20

* Rework station information database schema:
  * Insert new station information records (when changed).
  * Use station information serial ID column as station status foreign key.

## 2.1.1 -- 2023-12-20

* Track nixpkgs-unstable.

## 2.1.2 -- 2023-12-20

* Track nixos-unstable; fix build failures with latest nixpkgs.

## 3.0.0 -- 2023-12-28

* Add station status lookup table.

## 3.1.0 -- 2024-01-03

* Optimize various database operations.
* Add charging infrastructure statistics to system status page.

## 3.1.1 -- 2024-01-03

* Optimize query used for station list rendering.

## 3.2.0 -- 2024-01-05

* Add query to query how much time a station spends empty.
* Show more station information on station status visualization page.

## 3.3.0 -- 2024-03-12

* Major optimizations for station empty/full query.
* Add station empty/full list page.
* Fix number of database connections in pool: only open same number of connections as number of capabilities (threads).
* Open station status page using same time range as the empty/full station list.
* Add `station_status_changes` table to store only station status records where the status is different from the preceding record (per station).
* Use GridJS (searchable, sortable tables) for rendering station empty/full list.
* Use ADT pattern for generating form inputs.
* Fixed query for single-station empty/full calculation.
* Added empty/full values to performance CSV.

## 3.3.1 -- 2024-03-12

* Add CLI option for populating `station_status_changes` table from the existing `station_status` table.
* Refactored `queryRowCount` to return an easier type to use.

## 3.4.0 -- 2024-03-22

* Fixes for ghc 9.6 compatibility.
* Generic constraints are now utilized in environment monads.
* API:
  * Refactor of API implementation including endpoint implementations for vehicle_types and versions.
  * Addition of system_regions and system_pricing_plans to the API.
  * Addition of 'Fit' to TorontoVehicleType definitions.
* CLI:
  * Add logInfo and logDebug logging functionality.
  * Run tests in parallel.
  * Add PollClientEnv.
  * Add polling test.
* Client: Run tests in parallel.
* Database:
  * Introduce library for db test utilities.
  * Add TestDatabaseRoundtrip functionality.
  * Database tests have been improved with better exception logging.
* Server:
  * Show cabal version in side bar.
* Nix:
  * Add configuration for treefmt.
  * Implement multi-package build fixes.
  * Update tracking to nixpkgs-unstable branch.
* Test:
  * Assertion added for successful response decoding.
  * Adjustments to tests when run under nix platform.
* CI:
  * Add licensing check

## 3.4.1 -- 2024-03-27

* Fix station empty/full calculation.
* Add support for importing and exporting compressed database dumps.
* Added `FromJSON` and `ToJSON` instances for `StationInformation` (database version).
* Fix `StationInformation` (API client version) `vehicle_types_available` decoding.
* Move `reset` CLI command to new `database` subcommand.
* Move CLI options to submodules.
* Updated benchmark baselines using M1 MBP.

## 3.5.0 -- 2024-03-29

* Database
  * Added `Oddities` module for various queries which analyze odd patterns in the station data.
  * Fixed station occupancy calculation.
  * Use `Data.Text` more pervasively, instead of `String`.
* CLI
  * Fixed abort caused by `undefined` in database dispatch.
* Server
  * Load assets asynchronously using HTML's `defer`
  * Added `<meta>` `description`.
  * Fixed rendering on mobile.
  * Use GridJS for the station list table.
  * Consolidate station list and station occupancy tables.
  * Use DD:HH:MM:SS format for station occupancy time formats.
  * Make selection form label optional.

## 3.6.1 -- 2024-04-03

* Database
  * Add `station_occupancy `table to store cached occupancy query results.
  * Rename ops to StationOccupancy
  * Move EmptyFull and EmptyFullRecord to StationOccupancy
  * Print migrations compactly
  * Add foreign key constraint
  * Rename station occupancy expr
  * Add function to cache occupancy
  * Fix table names
  * Move currentTimestampUtc_ to custom expr module
  * Add fn to insert cached occupancy
  * Add occupancy insertion test
  * Unused imports
  * Run migrations in transaction
  * Don't export schema versions, only final tables
  * Insert from SELECT w/ on conflict update
  * Remove calculated from PK
  * Make empty and full columns nullable
  * Defer runInsertReturningList to callsite
  * Use cached occupancy query
  * Remove unused
  * Add operation for pg_sleep
  * Add operation to lock table and sleep
  * Always use cached occupancy table
  * Update benchmark baseline

* Client
  * Fix incorrect JSON schema when re-serializing API responses.

* CLI
  * Add `database migrate` command
  * Remove unused option
  * Add mock-server command
  * Manual test tree instead of autodiscover
  * Query mock server
  * Add test for poll queue insertion
  * Add log before attempting db insert
  * Move thread creation to function
  * Use bounded queue
  * Rename function and cleanup
  * Consolidate logging for response wrapper
  * Simplify and cleanup

* Client
  * Use BaseUrl from environment
  * Simplify vehicle types
  * Convert to NamedRoutes
  * Add mock pricing plans
  * Add mock PBSC API server
  * Add mock versions data
  * Add mock vehicle type data
  * Add mock station info
  * Add mock station status
  * Add putDataField to HasDataField class
  * Use putDataField in ResponseWrapper ToJSON
  * Use test tree instead of tasty-discover

* Server
  * Refactor server to launch using natural transformation function

* Nix
  * Use fork of beam packages with support for `insertOnlyOnConflict`
  * Fix module graph generation script

## 3.6.2 -- 2024-04-04

* Server
  * Cache station occupancy when querying `DataAPI` (`/data/`)
  * Propagate query parameters from station occupancy list to `DataAPI` query

## 3.7.0 -- 2024-06-21

* Server
  * Add hidden debug page.

## 3.7.1 -- 2024-06-25

* Server
  * Fix charging infrastructure component link on System Status page.

## 3.7.2 -- 2024-06-25

* Server
  * Tweak index page style to align content in the center with a maximum width.

## 5.0.0 -- 2026-12-15

* Effects
  * Replace monolithic `AppM`/`ServerAppM`/`HasEnv` monad stack with `effectful` (`Log`, `Database`, `GbfsClient`, `Concurrent`, `Reader`, `Error`, `IOE`).
  * Remove legacy `Haskbike.AppEnv`, `Haskbike.ServerEnv`, and unused dependencies.
* REPL
  * Add `haskbike-repl` package (`Haskbike.REPL`) with session and one-shot runners plus relocated exploratory/maintenance helpers.
* Client & Database
  * Add `NOT_IN_SERVICE` to `StationStatusString` and `BeamStationStatusString`.
  * Add `MetroBase`, `MetroConnected`, and `Trailer` vehicle types.
  * Add sequential `V007` database migration adding `vehicle_types_available_metro_base`, `vehicle_types_available_metro_connected`, and `vehicle_types_available_trailer` to `station_status` and `station_status_changes`.
  * Exclude `Trailer` events from bicycle docking/undocking totals.

## 5.1.0 -- 2026-12-16

* Server
  * Add mobile-compatible interactive station map at `/visualization/station-map` powered by Leaflet 1.9.4 (CDN and vendored with SRI hashes) and muted OpenStreetMap tiles.
  * Support searching stations by name, ID, or address, filtering by station type (`All`, `Charging`, `Regular`), inspecting live bike/dock availability in popups, deep-linking via `?station-id=`, and navigating between `/visualization/station-map` and `/visualization/station-status`.
  * Link the station map from the sidebar, home page, and station status header (`View on Map`).
  * Add pure `haskbike-server-test` unit test suite for `StationMapPage` and Leaflet external assets.
* Database & CLI
  * Use LATERAL as-of lookup, diff historic station information, and paginate query replay.
  * Align database members.
* Licensing
  * Attribute vendored Leaflet 1.9.4 assets under `BSD-2-Clause` in `.reuse/dep5`.

## 5.1.1 -- 2026-12-27

* Server
  * Fix GoatCounter analytics by removing the integrity attribute from the floating CDN script and updating the vendored script and integrity hash.
  * Add regression tests for GoatCounter asset URLs, integrity attributes, and head rendering.
  * Add direct JSON encoding, single-flight TTL caches, request deduplication, and runtime and frontend optimizations.
* Database
  * Eliminate unpruned partition scans and optimize station status, occupancy, docking, factor, and query history operations.
  * Move single-station status deduplication and time delta calculations into SQL.
  * Enable `-O2` for `haskbike-database`.
* Client and development
  * Fix the mock-server poll test.
  * Add `HASKBIKE_ENV_FILE` selection and production-host guards to development database commands.
  * Track Beam performance optimizations.
* Licensing
  * Attribute the GoatCounter script under `ISC`.

## 5.2.0 -- 2026-12-27

* Packaging
  * Advance the minor version for the public modules and exported functions added since 5.1.0.
  * Include the same application changes as 5.1.1.

## 6.0.0 -- 2026-12-28

* CLI
  * Buffer polled responses in a persistent writer queue so polling continues through database outages and retries writes when the database recovers.
  * Add `Haskbike.CLI.Poll.Writer`, expose the polling endpoint specifications and outcomes, and expand `TestPoll` coverage.
  * Remove the unused `Haskbike.API.APIEntity` module and the legacy `makePollThreadPair` helper.
* Database
  * Add `Haskbike.Database.Error` to classify transient and permanent PostgreSQL failures and decide when to purge the connection pool.
  * Add `Pg` cores for station status, table checks, and query logs, plus idempotent `Pg` inserts for system information and query logs.
  * Add a bounded connection timeout with TCP keepalives, configurable through `HASKBIKE_PG_CONNECT_TIMEOUT`.
  * Roll back transactions safely when the connection drops, and purge pooled connections when a transient failure invalidates them.
* CI and licensing
  * Scope workflow permissions, use per-workflow concurrency, and pin GitHub Actions to commit SHAs.
  * Attribute the `bench/` scripts under `BSD-3-Clause` in `.reuse/dep5`.
* Packaging
  * Advance the major version for the breaking removal of `Haskbike.API.APIEntity` and the legacy poller helper.

## 7.0.0 -- 2026-12-29

* Client and database
  * Decode station information payloads that omit `altitude` during replay.
  * Parse station status `is_charging_station` as `Maybe Bool` and resolve missing values from the linked historical `station_information` row while keeping database columns non-null.
  * Add the `NOT_INSTALLED` station status value across the API, database, and fast JSON encoders.
  * Export `StationInfoLink` and `resolveStatusIsChargingStation` for the status insert paths.
* Tests
  * Add decoder, resolver, fallback, conflict, and end-to-end replay tests for missing outage fields.
* Packaging
  * Advance the major version for the breaking `StationStatus` field type, updated status converters, and added `StationStatusString` constructor.

## 8.0.0 -- 2026-12-29

* Database
  * Replace the raw SQL as-of station information lookup with a Beam `values_` and `lateral_` query.
  * Add `Haskbike.Database.Schema.V008` with the `station_occupancy_buckets` table in the Beam schema bundle.
  * Remove `OccupancyCacheDb` and `occupancyCacheDb`; occupancy cache queries now use `BikeshareDb`.
  * Return chronological change points for system information with window-function `LAG`/`LEAD` deduplication ordered by `(reported, id)` instead of global `DISTINCT ON`.
* Server
  * Add the Astro count to the station list and look up vehicle counts by `vehicle_type_id`.
  * Derive station list headers and row values from one ordered spec tree with explicit column widths and tighter cell padding.
* Tests
  * Add a multi-station as-of status lookup test and a V008 upgrade table check.
  * Add a `node:test` suite for station list vehicle mapping, reordered and missing vehicle entries, and the render hook.
  * Add regression tests for chronological system information change points when count tuples recur.
* Packaging
  * Advance the major version for the removed `OccupancyCacheDb` exports and the changed `BikeshareDb` constructor.
* Nix
  * Use the default GHC package set and bump the Beam fork pin to relax cabal bounds for GHC 9.12.
  * Replace `substituteAll` with `replaceVars` in the package overrides.
