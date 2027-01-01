# Changelog

## Unreleased

### Fixed

- `sync` honours `depsolve-pins.edn`, as `upgrade` already did. A lib a pin covers,
  in the pinned project or in every project, is listed as HELD with its recorded
  reason and never written; every other coordinate still moves. Before, `sync`
  raised a held pin like any other.
