# HANDOFF.md

This file is for two readers:
- **The user:** progress, and what is on deck.
- **Whoever takes over the work:** what is in flight right now, and what is waiting on the user.

Everything else has its own home, so it isn't here:
- history: git
- issues: braid (skein `causalgenerics`)
- designs and decisions: the strands, and `NEWS.md` for what changed

**Last updated:** 2026-12-23.

## Progress

`[x]` merged into its work branch; `[<-]` done and waiting to merge into its work branch; `[o]` in progress; `[ ]` not
started. Only `[x]` counts as done.

**causalgenerics 0.2.0 CRAN update -- 6 of 9 done (67%)**  (the 0.2.0 update, prepared on `cran-prep` and ending once CRAN accepts it)

- [x] Sibling API coverage for positively and balancing (`br-huozepdd`)
- [x] r-cran-extrachecks audit and fixes (`br-laidt1ts`)
- [x] Writing review of the roxygen docs, Codex then Fable (`br-78genxy9`)
- [x] Refuse positional and abbreviated dots in `as.data.frame()` (`br-xotw6rq0`)
- [x] Version 0.2.0, NEWS, and cran-comments (`br-mywbkqzx`)
- [x] Final gates and `R CMD check --as-cran` with 0 errors, 0 warnings, 0 notes on the 0.2.0 tarball (`br-v1sp4tv1`)
- [ ] The user reviews and pushes `cran-prep`, then CI is green
- [ ] win-builder and R-hub checks, then submission to CRAN (the user)
- [ ] Accepted on CRAN, tag `v0.2.0`, merge to `main`

Then: positively and balancing change to `causalgenerics (>= 0.2.0)`, drop `Remotes`, and submit.

Branch `cran-prep` was cut from `main` at 7a98f37. Nothing is pushed. `R CMD check` locally needs the Positron pandoc on
`PATH` (`/Applications/Positron.app/Contents/Resources/app/quarto/bin/tools/aarch64`).

## On Deck

1. Submit causalgenerics 0.2.0 (the user).
2. positively and balancing CRAN submissions, which wait on 0.2.0 being on CRAN.

Backlog: three open questions below, filed in braid as `question` strands.

## Waiting on the user

- Review `cran-prep` (41 commits since `main`) and push it.
- Choose whether `causalgenerics_error` should be a parent class on every causalgenerics error, not only the exposure-type refusals (`br-a2jhfs4n`). Either change alters behavior, so 0.2.0 documents things as they are.
- Choose whether `joint_exposure` cast refusals should carry a causalgenerics class; today they are vctrs errors only (`br-bh5tlamj`).
- Choose whether `new_ipw()` should refuse empty-string `effect` and `group` labels (`br-3tzhnzgi`).
