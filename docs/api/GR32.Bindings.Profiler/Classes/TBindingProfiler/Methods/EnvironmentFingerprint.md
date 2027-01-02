---
layout: doc
docType: api
unit: GR32.Bindings.Profiler
parent: TBindingProfiler
entity: TBindingProfiler.EnvironmentFingerprint
kind: Method
scope: Public
declaration: "class function EnvironmentFingerprint: string; static;"
summary: "Computes the 64-bit hexadecimal fingerprint identifying the current CPU, ISA support, architecture, compiler version/build mode, and library version."
returns:
  - type: string
    description: "16-character uppercase hexadecimal FNV-1a hash string."
seealso:
  - "[[TBindingProfiler.CurrentCacheFileName]]"
  - "[[TBindingProfiler.LibraryVersion]]"
  - "[[GR32_System.CPU]]"
---

## Description

`EnvironmentFingerprint` hashes `CPU.Vendor`, `CPU.Signature`, `CPU.InstructionSupport`, target CPU architecture (`x86`, `x64`, `arm`, `arm64`), compiler version and build configuration (e.g., `Delphi-37.0-Release`, `Delphi-37.0-Debug`, `FPC-3.2.2-Release`, `FPC-3.2.2-Debug`), and [[TBindingProfiler.LibraryVersion]] into a deterministic 64-bit FNV-1a hex string. This ensures profile caches never collide across different machines, OS-masked SIMD features, bitness, compiler versions, Debug/Release builds, or Graphics32 releases.
