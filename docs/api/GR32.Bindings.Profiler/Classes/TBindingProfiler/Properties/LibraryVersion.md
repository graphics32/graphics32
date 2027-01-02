---
layout: doc
docType: api
unit: GR32.Bindings.Profiler
parent: TBindingProfiler
entity: TBindingProfiler.LibraryVersion
kind: Property
scope: Public
declaration: "class property LibraryVersion: string read GetLibraryVersion write SetLibraryVersion;"
summary: "Library version string included in the environment fingerprint so upgrades automatically invalidate cached profiles."
seealso:
  - "[[TBindingProfiler.EnvironmentFingerprint]]"
  - "[[TBindingProfiler.CacheMaxAgeDays]]"
  - "[[GR32.Graphics32Version]]"
---

## Description

`LibraryVersion` is hashed into [[TBindingProfiler.EnvironmentFingerprint]] and recorded under `[Meta] LibraryVersion` in the persisted cache file. When [[GR32]] initializes with `BINDING_PROFILING` enabled, it sets `LibraryVersion` to `Graphics32Version` automatically so that upgrading Graphics32 starts from a fresh profile cache without requiring manual version bumps on every binding.
