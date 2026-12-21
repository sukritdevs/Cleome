# Version history

Cleome was developed for several months before it was kept in git. The history before
4 December 2026 was recreated from the saved copies of each version, using their file
dates; every tagged version below is byte-for-byte the code as it was saved.

| Tag | Date | What it is |
|---|---|---|
| `v1` | 13 Jul 2026 | First working app: import, diagnostics, estimation, visualisation, centrality, stability, communities, bridge, predictability, comparison and reporting |
| `v2` | 22 Jul 2026 | Decision log, variable presets, batch networks, DAG estimation, APA Word export, one-click setup scripts |
| `v3` | 25 Sep 2026 | Redesigned shell and home page, test suite and CI, power analysis, moderated and relative importance networks, named projects |
| `v1.0.0` | 4 Dec 2026 | v4: Cleome as a golem R package, released under AGPL-3.0 |
| `v.1.0.1` | 20 Dec 2026 | EGA pipeline page and group-comparison matrix |

To look at an old version: `git checkout v2` (then `git checkout main` to return), or
`git worktree add ../cleome-v2 v2` to keep it beside the current code.
