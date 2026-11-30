---
name: gortex-e2e-tui
description: "Work in the e2e · tui area — 6 symbols across 2 files (75% cohesion)"
---

# e2e · tui

6 symbols | 2 files | 75% cohesion

## When to Use

Use this skill when working on files in:
- `test/e2e/10-chat-roundtrip.sh`
- `test/e2e/lib.sh`

## Key Files

| File | Symbols |
|------|---------|
| `test/e2e/10-chat-roundtrip.sh` | scenario_cleanup |
| `test/e2e/lib.sh` | press, submit_line, tui, type_text, cleanup |

## Entry Points

- `test/e2e/lib.sh::cleanup`
- `test/e2e/lib.sh::press`
- `test/e2e/lib.sh::submit_line`
- `test/e2e/lib.sh::type_text`
- `test/e2e/10-chat-roundtrip.sh::scenario_cleanup`

## How to Explore

```
analyze(operation:"communities", id:"community-1")
explore(operation:"context", task:"understand e2e · tui", format:"gcx")
relations(operation:"usages", target:{symbol:"test/e2e/lib.sh::cleanup"}, format:"gcx")
```

_`format: "gcx"` returns the [GCX1 compact wire format](../../docs/wire-format.md) — round-trippable, ~27% fewer tokens than JSON. Drop it for JSON output; agents using `@gortex/wire` or the Go `github.com/gortexhq/gcx-go` package decode either._
