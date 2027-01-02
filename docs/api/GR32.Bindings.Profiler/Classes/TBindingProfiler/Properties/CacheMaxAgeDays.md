---
layout: doc
docType: api
unit: GR32.Bindings.Profiler
parent: TBindingProfiler
entity: TBindingProfiler.CacheMaxAgeDays
kind: Property
scope: Public
declaration: "class property CacheMaxAgeDays: Cardinal read GetCacheMaxAgeDays write SetCacheMaxAgeDays;"
summary: "Maximum age in days for cached per-binding profile entries before they are treated as stale and re-profiled. Default is 90 days; 0 disables expiration."
seealso:
  - "[[TBindingProfiler.LibraryVersion]]"
  - "[[TBindingProfiler.ClearCache]]"
---

## Description

`CacheMaxAgeDays` controls the time-to-live (TTL) of persisted profile entries (default `90`). Each profiled binding records a `ProfiledDate` (`YYYY-MM-DD`) in the cache INI file. When loading a cached binding, any entry whose age is greater than or equal to `CacheMaxAgeDays` (or whose `ProfiledDate` is missing or malformed) is treated as a cache miss and re-profiled on demand.

Set `CacheMaxAgeDays` to `0` to disable age-based expiration.
