---
name: execute
description: Carry out one implementation change to the BehavioralDataAnalysis R package, test-first, from start to finish. The change is a GitHub issue (a bug, enhancement or documentation fix such as "boot_ci_regression() ignores the formula's structure") or a change described in words. The skill claims the issue, agrees the test plan with the user, then runs the red-green loop with testthat, gates on the full test suite and R CMD check --as-cran, commits on a branch, merges it into develop locally and closes the issue. Use it for /execute, and whenever the user asks to fix, implement, work on or "do" an issue number or a concrete code change in this package ("fix #15", "work on issue 13", "make paired_assign() keep factor ids"), even if they don't say "execute" or "test-first". Do not use it for wayfinder tickets (research, grilling, prototype, task), which are decisions, not code.
---

# Execute an implementation change, test-first

This skill takes one change to the package from "described" to "merged into `develop`, tested and checked". Every change is made test-first: a failing testthat test that shows the problem comes before the code that fixes it. The package is the companion code to the book *Behavioral Data Analysis with R and Python*. Readers run the book's notebooks against it, so a change that silently alters results is worse than one that fails loudly.

The R-specific testing practices this skill relies on, and the sources behind them, are in [references/r-testing.md](references/r-testing.md). Read it once before you write the first test of a session.

## Tools on this machine

Run R through the helper script, from the package root, with an Rscript that has testthat, pkgload, roxygen2 and rcmdcheck. On this machine that is R 4.5.2, not 4.6.1 (which lacks them). Rtools and qpdf are not installed, and pandoc comes only with Quarto.

```bash
RS="/c/Program Files/R/R-4.5.2/bin/Rscript.exe"
"$RS" .claude/skills/execute/scripts/dev.R test-file tests/testthat/test-pair.R   # one file (~2 s)
"$RS" .claude/skills/execute/scripts/dev.R test-file tests/testthat/test-pair.R "character id"  # the one test whose description matches
"$RS" .claude/skills/execute/scripts/dev.R test       # full suite, parallel (~6 s)
"$RS" .claude/skills/execute/scripts/dev.R document   # roxygen2: man/ and NAMESPACE
"$RS" .claude/skills/execute/scripts/dev.R check      # R CMD check --as-cran (~80 s)
```

Each command exits non-zero on failure. `test-file` loads the current `R/` code (internal functions included) with `pkgload::load_all()` before running. `check` runs `document` first. It ignores two warnings caused by this machine's setup: missing qpdf, and pandoc problems. It also tells pkgbuild not to look for Rtools while the package has no `src/`. Everything else counts.

The baseline before #10 lands: `check` gives 0 errors, 0 warnings, and 2 metadata NOTEs. One NOTE says the Title isn't in title case and the Maintainer field doesn't match Authors@R. The other is CRAN incoming feasibility: "New submission" plus two README URLs. A change must not add to that list.

## 1. Read the change

**If it is an issue**, read it in full:

```bash
gh issue view <n> --json number,title,body,labels,assignees,state,comments
gh api repos/BehavioralDataAnalysis/R_package/issues/<n>/dependencies/blocked_by --jq '[.[] | select(.state=="open") | {number,title}]'
```

Stop and tell the user, without claiming, if any of these holds:
- It carries a `wayfinder:*` label. Wayfinder tickets resolve decisions through `/wayfinder`; this skill writes code.
- It is closed, or assigned to someone (another session may hold it).
- It has an open blocker.

**If it is free text**, there is no issue to claim or close. Restate the change in one sentence and carry on. If the request is really an API decision (a new argument, a rename, a different return shape), say so and suggest a grilling ticket instead of deciding it here.

**Then gather context**, in this order:
1. Issues the body links to, especially the "Expected" section's decisions (for example #7 for stratified randomization, #3 for the correctness audit). Comments can override the body.
2. `GLOSSARY.md`. Test names, messages and docs use its terms: "subject", "matched set", "experimental group", "matching variable", "stratified randomization".
3. ADRs in `docs/adr/` that touch the area. ADR 0001: matching stays greedy, and leftover subjects form an incomplete matched set. ADR 0002: native code is Rust, never C++/Rcpp. If the change would contradict one, stop and raise it.
4. The `R/` file and its existing test file. Note the existing style of tests and error messages.

**Know what is still undecided.** Some questions belong to open grilling tickets: the Bootstrap API (#6), rounding of logistic coefficients (#14), testing random output (#8), and a Rust solver (#26). If the change needs one of those answers, don't invent it. Do the part that doesn't depend on it, or stop and ask. Check `gh issue view` on the ticket first: it may have closed since this was written, and then its decision applies.

**Book compatibility.** The book's chapter 9 notebook calls `paired_assign(property_data, id = "ID", n.groups = 3)` and `boot_ci(data, metric_fun)`. Keep those calls working. Where you can, keep seeded results for book readers unchanged, and say in the commit when they change.

## 2. Claim and set up

**Claim** the issue before any other write: `gh issue edit <n> --add-assignee BuissonFlorent`.

**Branch** from `develop`, named after the change: `fix/<n>-<slug>` for a bug, `feat/<n>-<slug>` for an enhancement, `docs/<n>-<slug>` for documentation. Use `change/<slug>` for free text. Keep the slug to 3 or 4 words. Never commit to `main`; it changes only through a GitHub pull request.

Check `git status` first. Other sessions often work in this same checkout, and their uncommitted files are not yours. Switching branches under them would move their work onto your branch.
- **Clean tree, on `develop`:** `git switch -c <branch> develop`.
- **Anything else** (uncommitted changes you didn't make, or not on `develop`): work in a worktree, so the shared checkout is untouched. Run `git worktree add .claude/worktrees/<branch-with-dashes> -b <branch> develop`, and run every command from there.

Whichever you use, stage only the files you changed, by name. Never use `git add -A` or `git add .`, and never stash or revert changes you didn't make.

## 3. Agree the test plan (wait for the user)

Before writing any test, show the user a short plan and wait for their OK:

- **Seam**: the exported function(s) the tests call. Test behaviour through the public API (`boot_ci()`, `boot_ci_regression()`, `paired_assign()`). Call an internal function directly only when the public route can't reach the behaviour, and say why.
- **Tests**, one line each, written as the `test_that()` description you will use, with the file it goes in and where the expected value comes from. For a bug, the first test is the issue's "Reproduce" case, asserting the "Expected" behaviour.
- **What stays out**: behaviour you will not test, and anything in the issue you're leaving for another ticket.
- **Open points**: any place where the issue, a decision or an ADR is ambiguous.

Expected values must come from somewhere independent of the code under test. That can be a hand-worked literal, the issue's stated expectation, or a reference implementation (`glm()`, `lm()`, `quantile()`, `boot::boot()`). A test that recomputes the answer the way the function does passes by construction and catches nothing.

If the user changes the plan, adjust and carry on. You don't need a second round of approval unless the change is large.

## 4. Red, green, one slice at a time

Work in vertical slices: one test, then just enough code to pass it, then the next test. Don't write all the tests first. Each slice teaches you something that should shape the next test.

A slice is one behaviour, not necessarily one expectation. When several tests are the same behaviour applied to different inputs (the same input check for `B`, then for `conf.level`; one missing check per argument), write them together as one slice. Run them, see every one of them fail, then write the code. That keeps the discipline (each test seen red) without a full cycle per near-identical check. A test whose failure would teach you something new gets its own slice.

For each slice:

1. **Write one test** in the matching `tests/testthat/test-<name>.R` file (keep the existing file names, even `test-boot_CI.R`).
2. **Run it and watch it fail** with `test-file` (add a name filter to run just that test). Read the failure: it must fail *because of the missing behaviour*, with the wrong value or the missing error. It must not fail on a typo, an `object not found`, or a broken fixture. A test you have never seen fail proves nothing.
3. **Write the least code that passes it**, in `R/`. No speculative arguments, no handling of cases no test asks for. New code looks like the code around it. In particular, a new error message copies the wording of its neighbours: a check next to `"the value provided for the confidence level is negative"` says `"the value provided for the confidence level is NA"`. Don't add a better-sounding style of your own. Rewording the package's messages is a separate change for the user to ask for.
4. **Run the file again** and see it pass, along with the file's other tests.

When the slices are done, tidy the code you touched with the tests green: clear names, no duplication. Re-run the file after each tidy. Leave code you didn't need to touch alone, however tempting.

If the code change affects documented behaviour (arguments, return value, errors, examples), update the roxygen comments in `R/` in the same slice and run `document`. Never hand-edit `man/*.Rd` or `NAMESPACE`: roxygen2 overwrites them.

If you find another bug on the way, don't fix it in this change. Note it for the report (step 7), with a reproduction.

## 5. Gate: full suite, then R CMD check

1. `test`: the full suite must pass with no failures and no new warnings or skips.
2. `check`: 0 errors and 0 warnings besides the ignored machine-setup ones, and no NOTE beyond the baseline. If a NOTE or warning is new, fix it. It usually comes from undeclared packages in tests or examples, a non-ASCII character, a missing `@examples`, or a long example.

Don't commit until both pass. If one can't pass for a reason outside the change, stop and tell the user rather than working around it.

## 6. Commit, merge into develop, close the issue

**Commit** with an imperative subject of 72 characters or fewer that names the behaviour, not the code ("Keep leftover subjects and row order in paired_assign()"). The body says what was wrong, what happens now, and what it means for book readers when that applies. End with `Fixes #<n>` (one line per issue) and the attribution trailer. Use a heredoc for the message. Follow `git log` for the house style.

**Merge** into `develop` locally, as a merge commit, from the checkout that has `develop`:

```bash
git switch develop          # in the main checkout; skip if it is already on develop
git merge --no-ff <branch> -m "Merge <branch> into develop"
```

If the main checkout is on another branch, or its uncommitted changes touch the same files, don't force it: stop and tell the user. After the merge, run `test` once more on `develop`, because it may have moved since you branched. Then delete the merged branch with `git branch -d <branch>` and the worktree if you made one. Don't push: the user pushes, and `main` only changes through a pull request.

**Close the issue** with a comment, then close it. `Fixes #<n>` only closes it once the merge reaches `main`, and that may take a while.

```bash
gh issue comment <n> --body-file <file>   # what changed, tests added, merge commit, check result
gh issue close <n>
```

Implementation issues aren't wayfinder tickets, so the map's "Decisions so far" doesn't change.

## 7. Report

Tell the user, briefly:
- what changed in behaviour, and the commit and merge SHAs;
- the tests added (by description) and the gate results (test count, check summary);
- anything left out on purpose, any change to book readers' seeded results, and any new bug you found along the way, with its reproduction. Offer to file each new bug as an issue; don't file it unasked.
- that `develop` is ahead of `origin/develop` and not pushed.
