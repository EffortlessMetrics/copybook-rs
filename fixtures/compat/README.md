<!-- SPDX-License-Identifier: AGPL-3.0-or-later -->
# `copybook compat` golden fixtures

Paired copybooks and pinned machine JSON under `golden/` exercise the compat
classifications from #1099. Goldens are compared **byte-for-byte** against CLI
stdout (including the trailing newline).

| Golden | Base → head | Verdict | Exit |
| --- | --- | --- | --- |
| `compatible.json` | `base.cpy` → `head_same.cpy` | compatible | 0 |
| `cosmetic.json` | `base.cpy` → `head_level88.cpy` | compatible | 0 |
| `additive.json` | `base.cpy` → `head_redefines.cpy` | compatible | 0 |
| `risky.json` | `base.cpy` → `head_risky.cpy` | compatible (`--fail-on breaking`) | 0 |
| `semantic.json` | `base.cpy` → `head_semantic.cpy` | incompatible | 3 |
| `incompatible_blocked.json` | `base.cpy` → `head_odo.cpy` | incompatible | 3 |
| `incompatible_breaking.json` | `base.cpy` → `head_resized.cpy` | incompatible | 3 |
| `inconclusive.json` | `base_invalid.cpy` → `base.cpy` | inconclusive | 2 |

Regenerate after intentional contract changes:

```bash
copybook compat fixtures/compat/base.cpy fixtures/compat/head_same.cpy --format json \
  > fixtures/compat/golden/compatible.json
```

Repeat for each pair; stderr must stay empty (redirect only JSON).