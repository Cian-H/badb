---
name: gortex-e2e-fail
description: "Work in the e2e · fail area — 5 symbols across 1 files (75% cohesion)"
---

# e2e · fail

5 symbols | 1 files | 75% cohesion

## When to Use

Use this skill when working on files in:
- `test/e2e/lib.sh`

## Key Files

| File | Symbols |
|------|---------|
| `test/e2e/lib.sh` | fail, expect_exited, expect_visible, expect_hidden, pass |

## Entry Points

- `test/e2e/lib.sh::expect_exited`
- `test/e2e/lib.sh::expect_hidden`
- `test/e2e/lib.sh::expect_visible`

## Connected Communities

- **e2e · tui** (4 cross-edges)

## How to Explore

```
analyze(operation:"communities", id:"community-0")
explore(operation:"context", task:"understand e2e · fail", format:"gcx")
relations(operation:"usages", target:{symbol:"test/e2e/lib.sh::expect_exited"}, format:"gcx")
```

_`format: "gcx"` returns the [GCX1 compact wire format](../../docs/wire-format.md) — round-trippable, ~27% fewer tokens than JSON. Drop it for JSON output; agents using `@gortex/wire` or the Go `github.com/gortexhq/gcx-go` package decode either._
