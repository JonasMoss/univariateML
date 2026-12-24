# Upstream defect reports for extraDistr, actuar, scipy and fBasics

Tracked in [#129](https://github.com/JonasMoss/univariateML/issues/129).

**Status:** banked 2026-11-15 (card TASK-108 archived in the board cleanup); Jonas decides whether
and when. The R package no longer depends on either package (2026-10-30), so these reports
matter only as courtesy to their maintainers.

Drafts are in [dev/research/upstream](../research/upstream/) (TASK-92); the defects are listed in
[KNOWN_ISSUES](../KNOWN_ISSUES.md). Filing an issue or a pull request publishes to a third party,
so it needs Jonas's explicit go-ahead.

**Added 2026-11-30:** NIG defects in scipy 1.18.0 `norminvgauss` and fBasics 4052.98
`pnig`, found while validating our NIG d/p/q (TASK-601.1): centre CDF of 0 or 1 near the
normal limit, lost heavy tails near Cauchy and skew-Cauchy, errors at extreme scale, and
for fBasics a non-monotone `pnig` and no direct upper tail. Drafts:
[scipy](../research/upstream/scipy-norminvgauss.md),
[fBasics](../research/upstream/fBasics-nig.md). Neither package is or was a dependency;
these are courtesy reports, same go-ahead rule.
