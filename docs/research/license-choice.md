# Is MIT the right license for BehavioralDataAnalysis?

Research for issue #11 (map: #1). Snapshot taken 2026-12-19. This is a summary of primary sources, not legal advice.

## Answer

**Keep `MIT + file LICENSE`.** Nothing forces a different license, and MIT fits the package best.

- **No dependency forces a license.** The only copyleft package in the planned Imports is fastLogisticRegressionWrap (GPL-3). MIT is GPL-compatible, so an MIT package can use it. dplyr and magrittr are MIT themselves. stats, parallel and methods are part of R (GPL-2 | GPL-3), and the R Foundation has said that code using R need not be GPL.
- **The book does not force anything either.** The book's companion-code repo has been MIT since its first commit in June 2020, and O'Reilly's own short link for the book points to it. The O'Reilly "Using Code Examples" terms give readers permissions. They don't limit the author. Issue #9 already recorded that O'Reilly has no claim on the package code.
- **It matches the ecosystem.** `MIT + file LICENSE` is the most common License string on CRAN: 7,586 of 26,131 packages. dplyr, magrittr and the tidymodels and DeclareDesign packages use it too.
- **A permissive license suits the book's purpose.** Readers should be able to reuse the functions in their own work, commercial work included, with no conditions. That is what MIT allows and what the companion repo already offers.
- **Changing later is cheap.** Florent Buisson is the only copyright holder, so only his consent is needed. CRAN only asks that the change be highlighted when the update is submitted. Releases already on CRAN stay MIT.

**Hard constraints found:**

1. **GPL-2 (only) is ruled out.** fastLogisticRegressionWrap is GPL-3, and the FSF says GPLv2-only and GPLv3 code cannot be combined. `GPL (>= 2)` and `GPL-3` would both work.
2. **The `COPYRIGHT HOLDER` must be a real legal entity.** Writing R Extensions says it must be "not something vague like 'Name-of-package authors'". The current LICENSE says `BehavioralDataAnalysis authors`. Issue #9 already decided to change it to `Florent Buisson`, and #10 will make the change. This applies whatever the license.
3. **A license change after release must be highlighted** in the CRAN submission.
4. **Don't copy GPL code into the package while it is MIT.** Calling functions from GPL packages is fine. Copying their source, for example pasting code from fastLogisticRegressionWrap or from R's own `glm.fit` as a fallback, would put GPL code in the package. The package would then have to be GPL.

**Alternatives considered:**

| License | Works with the dependencies? | Verdict |
|---|---|---|
| MIT | Yes. It is GPL-compatible. | **Keep.** It is the simplest and the most common, and it matches the companion repo and the tidyverse. |
| GPL-3 or GPL (>= 2) | Yes | Only worth it if you *want* copyleft, so that redistributed modified versions must stay open. The book's goal of letting readers reuse the code doesn't need that. |
| GPL-2 (only) | **No.** It conflicts with fastLogisticRegressionWrap (GPL-3). | Ruled out. |
| Apache-2.0 | Yes, now that doParallel (GPL-2) is dropped. Apache-2.0 is compatible with GPL-3 but not with GPL-2. | The FSF recommends it over MIT "for substantial programs" because of its patent clause. For a small package of statistics helpers that adds little, and it is rare on CRAN (647 packages). It would also become a problem again if a GPL-2-only dependency came back. |

## 1. Licenses of the planned Imports

Data from CRAN's package database (`tools::CRAN_package_db()`, R 4.6.1, read 2026-12-19). It is the same data as the "License" row of each package's CRAN page, `https://cran.r-project.org/package=<name>`.

| Import | CRAN version | License | What it means for this package |
|---|---|---|---|
| dplyr | 1.2.1 | MIT + file LICENSE | Permissive. Nothing is required of a package that calls it. |
| magrittr | 2.0.5 | MIT + file LICENSE | Same as dplyr. |
| fastLogisticRegressionWrap | 1.2.0 | **GPL-3** ([CRAN page](https://cran.r-project.org/web/packages/fastLogisticRegressionWrap/index.html)) | The only copyleft Import. See below. |
| stats, parallel, methods | (base R) | "Part of R 4.6.1" (their DESCRIPTION files), and [R is "licensed under GPL-2 \| GPL-3"](https://www.r-project.org/Licenses/) | Using R does not make your code GPL (see below). |

These are being dropped, so they no longer matter: Rcpp, GPL (>= 2); stringr, MIT; scales, MIT; foreach, Apache License (== 2.0); doParallel, **GPL-2**. doParallel was the only GPL-2-only dependency, so dropping it is what makes Apache-2.0 a possible choice at all.

The recursive dependencies of fastLogisticRegressionWrap are all permissive or GPL (>= 2): Rcpp GPL (>= 2), RcppEigen GPL (>= 2) | file LICENSE, RcppNumerical GPL (>= 2), checkmate BSD_3_clause, backports GPL-2 | GPL-3, MASS GPL-2 | GPL-3. The recursive dependencies of dplyr are all MIT, except utf8, which is Apache License (== 2.0) | file LICENSE.

**What a GPL-3 Import requires.** There are two views, and MIT passes under both.

- **The R community view (only calling functions):** R Packages (2e), §12.5 ["Code you use"](https://r-pkgs.org/license.html), says this is the authors' "personal opinion": "the license of your package doesn't need to be compatible with the licenses of R packages that you merely use by calling their exported R functions (i.e. via Suggests or Imports)". It adds that `LinkingTo` against compiled code needs "more investigation". This package will have no `LinkingTo` and no `src/` once Rcpp is dropped. This is a secondary source, written by the tidyverse and RStudio authors.
- **The strict FSF view (treating it as a combined work):** the [GPL FAQ #IfLibraryIsGPL](https://www.gnu.org/licenses/gpl-faq.html#IfLibraryIsGPL) says that software using a GPL library must be "under the GPL or a GPL-compatible license". The modules "may be under various GPL compatible licenses", but the combination as a whole is GPL. [#IfInterpreterIsGPL](https://www.gnu.org/licenses/gpl-faq.html#IfInterpreterIsGPL) says the same applies to interpreted programs that use GPL facilities through bindings. The FSF's [license list](https://www.gnu.org/licenses/license-list.html#Expat) calls the Expat license (the "MIT" text R uses) "a lax, permissive non-copyleft free software license, compatible with the GNU GPL". So even in the strict view, the package's own files can stay MIT. Only someone who redistributes the package *bundled with* fastLogisticRegressionWrap has to follow GPL-3 for that bundle.
- **GPL-2 vs GPL-3:** [GPL FAQ #v2v3Compatibility](https://www.gnu.org/licenses/gpl-faq.html#v2v3Compatibility): "Is GPLv3 compatible with GPLv2? No." It adds that "version 2 or later" code is compatible with GPLv3. That is why GPL-2-only is ruled out for this package, while `GPL (>= 2)` is not.
- **Apache-2.0:** the [FSF license list](https://www.gnu.org/licenses/license-list.html#apache2) says it is "compatible with version 3 of the GNU GPL" but "not compatible with GPL version 2".

**Base R.** R itself is [GPL-2 | GPL-3](https://www.r-project.org/Licenses/). On behalf of the R Foundation, Robert Gentleman [wrote on R-devel on 2009-05-01](https://stat.ethz.ch/pipermail/r-devel/2009-May/053248.html) that the Foundation has "no desire to discourage other license forms that developers feel are required". Packages "must respect the rights of the copyright holders and the terms of the R license." Thousands of MIT packages on CRAN rely on this.

**What CRAN and Writing R Extensions require.**

- [CRAN Repository Policy](https://cran.r-project.org/web/packages/policies.html): packages under an Open Source license may not require, directly or indirectly, "a package or external software which restricts users or usage". GPL-3 and MIT restrict neither, so this is met. Licenses not listed in [`share/licenses/license.db`](https://svn.r-project.org/R/trunk/share/licenses/license.db) "will generally not be accepted". MIT is listed there as `FOSS: yes`.
- [Writing R Extensions §1.1.2 "Licensing"](https://cran.r-project.org/doc/manuals/r-release/R-exts.html#Licensing): "Please ensure that the license you choose also covers any dependencies … it is particularly important that any restrictions on the use of such dependencies are evident to people reading your DESCRIPTION file." Listing fastLogisticRegressionWrap in `Imports` does that.

## 2. O'Reilly terms and the companion-code repo

- **Companion repo license:** [FlorentBuissonOReilly/BehavioralDataAnalysis](https://github.com/FlorentBuissonOReilly/BehavioralDataAnalysis) is under the **MIT License**, per the GitHub API `license.spdx_id`. Its [LICENSE](https://github.com/FlorentBuissonOReilly/BehavioralDataAnalysis/blob/master/LICENSE) reads "Copyright (c) 2020 FlorentBuissonOReilly". It was added in the repo's initial commit `c13d268` on 2020-06-27, a year before the book came out. The repo is now owned by the `BuissonFlorent` account.
- **O'Reilly points readers to it:** O'Reilly's short link [oreil.ly/BehavioralDataAnalysis](https://oreil.ly/BehavioralDataAnalysis) answers with `301 Moved Permanently` to that repo (checked with `curl -I`). So the supplemental code that O'Reilly links to has been published under MIT all along.
- **The book's "Using Code Examples" section:** oreilly.com returned HTTP 403 to every automated request, including the [book's preface page](https://www.oreilly.com/library/view/behavioral-data-analysis/9781492061366/preface01.html), so **I could not read this book's own wording**. **Check it in your copy (Preface → "Using Code Examples").** In O'Reilly books of that period the section usually says three things. Readers may use example code "in your programs and documentation". Permission is needed only to reproduce "a significant portion of the code" or to sell or distribute the examples. Attribution is appreciated but not required. This is based on how search results summarized other O'Reilly titles' preface pages, for example [MySQL in a Nutshell](https://www.oreilly.com/library/view/mysql-in-a/9780596514334/pr03s04.html), which also returned 403 to direct fetches. O'Reilly's older general policy, ["O'Reilly Policy on Re-Use of Code Examples from Books"](https://svn.apache.org/repos/asf/forrest/tags/forrest_07/lib/core/oreilly.codepolicy.txt) (Ask Tim, 2001; this copy is kept by Apache Forrest), allows reuse with attribution. It reserves only things like republishing the examples as a collection or competing with O'Reilly.
- **What this means:** the section grants *readers* rights to code in the book. It does not limit what the author does with code he owns. The real question is whether the author's publishing agreement assigned the code copyright to O'Reilly. Issue #9 already settled that O'Reilly has no claim on the package code. The MIT companion repo, which O'Reilly links to, is consistent with that.
- **Code inherited from the book (e.g. `boot_CI_fun()`):** it comes from MIT code with the same author as the package, so relicensing it as part of the package needs no one else's consent. CRAN asks that "any copyright/license statements are preserved and authorship is not misrepresented" when code is derived from others' work ([Policy](https://cran.r-project.org/web/packages/policies.html)). That doesn't apply here, because the author is the same person. `Authors@R` with `cph` = Florent Buisson (decided in #9) covers it.

**Git history of this repo:** every commit on `develop` is by Florent Buisson, under four email and GitHub identities. GitHub lists the contributors as `BuissonFlorent`, `FlorentBuissonOReilly` and `BehavioralDataAnalysis`, all his accounts. There are no pull requests from others. So there is one copyright holder.

## 3. What comparable CRAN packages use, and changing the license later

**Comparable packages** (CRAN package database, 2026-12-19):

| Area | Package | License |
|---|---|---|
| Bootstrap | boot | Unlimited |
| | bootstrap | BSD_3_clause + file LICENSE |
| | boot.pval | MIT + file LICENSE |
| | rsample | MIT + file LICENSE |
| | infer | MIT + file LICENSE |
| Matching / balance | MatchIt | GPL (>= 2) |
| | Matching | GPL-3 |
| | optmatch | MIT + file LICENSE |
| | nbpMatching | GPL (>= 2) |
| | designmatch | GPL-2 \| GPL-3 |
| | WeightIt, cobalt | GPL (>= 2) |
| Experimental design / randomization | blockTools | GPL (>= 2) \| file LICENSE |
| | randomizr | MIT + file LICENSE |
| | DeclareDesign, fabricatr, estimatr | MIT + file LICENSE |
| | quickblock | GPL (>= 3) |
| Causal / effect estimation | marginaleffects | GPL (>= 3) |
| | fixest, grf, sensemakr | GPL-3 |
| | mediation | GPL (>= 2) |
| | DoubleML | MIT + file LICENSE |
| | ggdag | MIT + file LICENSE |
| | dagitty | GPL-2 |

The older matching and econometrics packages are mostly GPL. The experimental-design (DeclareDesign family) and tidymodels (rsample, infer) packages are MIT. Both are normal on CRAN, so neither choice looks out of place.

**How common MIT is on CRAN** (26,131 packages in `CRAN_package_db()` on 2026-12-19; dual-licensed packages count in each family):

| License string | Packages | Share |
|---|---|---|
| `MIT + file LICENSE` (exact) | 7,586 | 29.0%, the most common single string |
| `GPL-3` (exact) | 5,510 | 21.1% |
| `GPL (>= 2)` (exact) | 4,297 | 16.4% |
| `GPL (>= 3)` (exact) | 2,851 | 10.9% |
| `GPL-2` (exact) | 2,178 | 8.3% |
| Any MIT | 7,634 | 29.2% |
| Any GPL (excluding LGPL and AGPL) | 16,066 | 61.5% |
| Any Apache | 647 | 2.5% |

The GPL family as a whole is still the majority. MIT has grown, though: R Packages (2e), [§12.1](https://r-pkgs.org/license.html), found "~20%" of CRAN permissive in 2022. The tidyverse moved its packages to MIT in 2021 (its [relicensing post](https://www.tidyverse.org/blog/2021/12/relicensing-packages/), cited in R Packages 2e §12.2).

**Changing the license after the first CRAN release:**

- **CRAN policy:** "Any change to a package's license must be highlighted when an update is submitted (for there have been instances of an undocumented license change removing even the right of CRAN to distribute the package)." Also: "The package's license must give the right for CRAN to distribute the package in perpetuity." ([Policy](https://cran.r-project.org/web/packages/policies.html)) In practice you say so in `cran-comments.md` and NEWS.
- **Automated check:** R's incoming check, `tools:::.check_package_CRAN_incoming` in R 4.6.1, automatically flags a license change only when the new license is non-FOSS ("Change to non-FOSS package license."). A change from one FOSS license to another, such as MIT to GPL-3, is not flagged automatically. It relies on you highlighting it by hand.
- **Consent:** relicensing needs "the permission of all copyright holders", which means everyone who contributed non-trivial code ([R Packages 2e, "Relicensing"](https://r-pkgs.org/license.html)). Here that is Florent Buisson alone. Once outside contributors merge PRs, a change will need their consent too, so a switch is easiest before outside contributions arrive.
- **Earlier releases:** releases already on CRAN stay on CRAN's archive under the license they were released with. A later change only affects new versions.

## Method

- **License data:** `tools::CRAN_package_db()` in R 4.6.1, on 2026-12-19. Counts are regex matches on the `License` column. Base package licenses come from `packageDescription()`.
- **R's incoming check:** read with `deparse(tools:::.check_package_CRAN_incoming)` and `tools:::format.check_package_CRAN_incoming`.
- **Companion repo:** checked with the GitHub API (`gh api repos/FlorentBuissonOReilly/BehavioralDataAnalysis`, `/license`, and `/commits?path=LICENSE`).
- **Short-link redirect:** checked with `curl -I`.
- **Web pages:** CRAN Policy (Revision 6985), Writing R Extensions (r-release), the R Licenses page, the GNU GPL FAQ and license list, and R Packages 2e chapter 12 were downloaded and read directly.
- **Not read directly:** oreilly.com blocked automated access (HTTP 403), so the book's own "Using Code Examples" text was not read.
