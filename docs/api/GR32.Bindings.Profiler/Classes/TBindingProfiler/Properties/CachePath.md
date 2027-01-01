---
layout: doc
docType: api
unit: GR32.Bindings.Profiler
parent: TBindingProfiler
entity: TBindingProfiler.CachePath
kind: Property
scope: Public
declaration: "class property CachePath: string read GetCachePath write SetCachePath;"
summary: "Optional override for the directory where profile cache INI files are stored."
seealso:
  - "[[TBindingProfiler.CurrentCacheFileName]]"
---

## Description

When `CachePath` is empty (the default), cache files are stored in the OS per-user cache directory (`%LOCALAPPDATA%\Graphics32` on Windows, or `$XDG_CACHE_HOME/graphics32` / `~/.cache/graphics32` on POSIX). Assign a custom directory path before profiling runs to store cache files in an application-specific location.
