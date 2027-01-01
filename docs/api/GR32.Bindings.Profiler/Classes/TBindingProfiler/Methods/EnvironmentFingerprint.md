---
layout: doc
docType: api
unit: GR32.Bindings.Profiler
parent: TBindingProfiler
entity: TBindingProfiler.EnvironmentFingerprint
kind: Method
scope: Public
declaration: "class function EnvironmentFingerprint: string; static;"
summary: "Computes the 64-bit hexadecimal fingerprint identifying the current CPU, ISA support, architecture, and compiler/build mode."
returns:
  - type: string
    description: "16-character uppercase hexadecimal FNV-1a hash string."
seealso:
  - "[[TBindingProfiler.CurrentCacheFileName]]"
  - "[[GR32_System.CPU]]"
---

## Description

`EnvironmentFingerprint` hashes `CPU.Vendor`, `CPU.Signature`, `CPU.InstructionSupport`, target CPU architecture (`x86`, `x64`, `arm`, `arm64`), and compiler/build configuration (`Delphi-Release`, `Delphi-Debug`, `FPC-Release`, `FPC-Debug`) into a deterministic 64-bit FNV-1a hex string. This ensures profile caches never collide across different machines, OS-masked SIMD features, bitness, or Debug/Release builds.
