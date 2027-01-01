---
layout: doc
docType: api
unit: GR32.Bindings.Profiler
parent: TBindingProfiler
entity: TBindingProfiler.CurrentCacheFileName
kind: Method
scope: Public
declaration: "class function CurrentCacheFileName: string; static;"
summary: "Returns the full file path of the INI profile cache file for the current environment."
returns:
  - type: string
    description: "Full path to `profiles_<fingerprint>.ini`, or an empty string if no cache directory could be resolved."
seealso:
  - "[[TBindingProfiler.CachePath]]"
  - "[[TBindingProfiler.EnvironmentFingerprint]]"
---

## Description

`CurrentCacheFileName` resolves the active cache directory ([[TBindingProfiler.CachePath]] if set, otherwise `%LOCALAPPDATA%\Graphics32` on Windows or `$XDG_CACHE_HOME/graphics32` / `~/.cache/graphics32` on POSIX) and appends `profiles_<EnvironmentFingerprint>.ini`.
