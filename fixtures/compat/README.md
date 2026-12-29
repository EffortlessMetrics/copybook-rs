<!-- SPDX-License-Identifier: AGPL-3.0-or-later -->
# `copybook compat` golden fixtures

Paired copybooks and pinned machine JSON under `golden/` exercise the closed
compat classifications from #1099:

| Golden | Verdict | Exit |
| --- | --- | --- |
| `compatible.json` | compatible | 0 |
| `incompatible_blocked.json` | incompatible (blocked scenario) | 3 |
| `incompatible_breaking.json` | incompatible (breaking layout) | 3 |
| `additive.json` | compatible (additive REDEFINES view) | 0 |
| `inconclusive.json` | inconclusive (invalid base) | 2 |

Regenerate after intentional contract changes:

```bash
copybook compat fixtures/compat/base.cpy fixtures/compat/head_same.cpy --format json > fixtures/compat/golden/compatible.json
```