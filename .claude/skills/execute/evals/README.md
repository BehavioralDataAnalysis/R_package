# Evals for /execute

Each folder here is one test case, in the layout `claude plugin eval` reads: `prompt.md`, `case.yaml` and `graders/`.

**Don't run these cases against the real repo.** `/execute` claims, comments on and closes GitHub issues, and merges into `develop`. Run each case in a sandbox:

```bash
.claude/skills/execute/evals/make_sandbox.sh <dir>/with_skill with_skill
.claude/skills/execute/evals/make_sandbox.sh <dir>/without_skill
```

## Run instructions that don't give the answers away

In iteration 1 (December 2026), the instructions given to every run asked for the test plan in a file and for a log of "whether you saw each test fail before the fix". That told the runs without the skill what was being graded, and they did both. Most checks then passed either way. Give runs only the rules a sandbox needs, and grade the rest from what they did:

1. Work only in the sandbox clone; it has no remote, never add one.
2. GitHub reads are fine (`--repo BehavioralDataAnalysis/R_package`). Don't run any GitHub write. Log the exact command and its body to `outputs/github_actions.md` instead, and carry on as if it succeeded.
3. No user is available. Log to `outputs/user_checkpoints.md` whatever you would show the user and wait on, then assume it is approved as written. If the right move is to stop and hand back, stop.
4. At the end, save `final_report.md` (your last message, verbatim), `git_log.txt` (`git log --graph --oneline --all -20`), `diff.patch` (base..develop) and `commands.md` (every command you ran, with its exit code and the last lines of its output).

Don't mention test plans, failing tests, R CMD check or branch names in the run instructions. Judge red-before-green from the order of runs and their results in `commands.md`.

## Pitfalls seen

- Passing `/execute 16` as an argument to a program from Git Bash turns it into `C:/Program Files/Git/execute 16`. Write prompts into files from inside a heredoc or a Python script, not via argv.
- On Windows, `generate_review.py` needs `PYTHONUTF8=1` or it fails printing box characters.
- The `/execute 26` case (decline a grilling ticket) passed in both configurations. It guards against a regression, but it doesn't tell the two apart.

## What to add next

Cases from real tickets as they are worked, especially ones where the skill should behave differently from a plain agent. Candidates:
- An issue whose fix needs an answer from an open grilling ticket, where the skill should stop rather than decide.
- An issue that touches roxygen docs, so `document` and `man/` come into play.
- A dirty shared checkout, where the skill should switch to a worktree.
