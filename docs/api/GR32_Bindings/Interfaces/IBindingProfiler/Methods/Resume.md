---
layout: doc
docType: api
unit: GR32_Bindings
parent: IBindingProfiler
entity: IBindingProfiler.Resume
kind: Method
scope: Public
declaration: "procedure Resume;"
summary: "Resumes the active invocation timer after a call to Pause."
seealso:
  - "[[IBindingProfiler.Pause]]"
  - "[[IBindingProfiler.Next]]"
---

## Description

`Resume` restarts the invocation timer that was previously suspended by [[IBindingProfiler.Pause]]. Has no effect if the timer is not currently paused.
