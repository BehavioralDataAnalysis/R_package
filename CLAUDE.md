This is the R package for the companion code to a book I wrote, Behavioral Data Analysis with R and Python. 

## Branching workflow

- `develop` is the working branch. Work either directly on `develop`, or on a temporary local branch that is then merged into `develop` locally.
- `main` changes only through a pull request on GitHub from `develop`. Never commit or merge into `main` locally.

## Issue tracker

GitHub Issues on `BehavioralDataAnalysis/R_package`, driven with the `gh` CLI.

### Wayfinding operations

- **Map**: an issue labelled `wayfinder:map`. The current one is #1, "Wayfinder: first CRAN release of BehavioralDataAnalysis".
- **Tickets**: GitHub sub-issues of the map, each labelled with one of `wayfinder:research`, `wayfinder:prototype`, `wayfinder:grilling`, `wayfinder:task`. Add one with `gh api -X POST repos/BehavioralDataAnalysis/R_package/issues/<map>/sub_issues -F sub_issue_id=<issue database id>` (the database id is `gh api repos/BehavioralDataAnalysis/R_package/issues/<n> --jq .id`).
- **Blocking**: GitHub's native issue dependencies: `gh api -X POST repos/BehavioralDataAnalysis/R_package/issues/<blocked>/dependencies/blocked_by -F issue_id=<blocker database id>`. List with `gh api repos/BehavioralDataAnalysis/R_package/issues/<n>/dependencies/blocked_by`.
- **Claim**: assign the ticket to `BuissonFlorent` before any work.
- **Frontier**: open sub-issues of the map with no assignee whose blockers are all closed.
- **Resolve**: post the answer as a comment, close the issue, and add a line to the map's "Decisions so far".

## Agent skills

### Issue tracker

GitHub Issues on `BehavioralDataAnalysis/R_package`, via the `gh` CLI. See `docs/agents/issue-tracker.md`.

### Domain docs

Single-context: `GLOSSARY.md` + `docs/adr/` at the repo root. See `docs/agents/domain.md`.
