---
layout: doc
docType: api
unit: GR32.Bindings.Profiler
parent: TBindingProfiler
entity: TBindingProfiler.ProfileDebugBuilds
kind: Property
scope: Public
declaration: "class property ProfileDebugBuilds: Boolean read GetProfileDebugBuilds write SetProfileDebugBuilds;"
summary: "Controls whether run-time profiling is active in DEBUG builds. Default is False."
seealso:
  - "[[TBindingProfiler.Enabled]]"
  - "[[TBindingProfiler.EnvironmentFingerprint]]"
---

## Description

By default, `ProfileDebugBuilds` is `False` so `DEBUG` builds skip profiling overhead during development and never pollute Release profiles. When set to `True` in a `DEBUG` build, profiling runs normally and writes to a separate cache file whose [[TBindingProfiler.EnvironmentFingerprint]] includes the `Debug` build tag.
