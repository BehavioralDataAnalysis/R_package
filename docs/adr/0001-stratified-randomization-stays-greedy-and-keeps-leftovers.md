# Stratified randomization stays greedy and keeps leftover subjects

`paired_assign()` forms matched sets with the book's greedy nearest-neighbour matching, in input row order, rather than optimal matching. It also keeps the subjects left over when their number isn't a multiple of `n.groups`: they form one incomplete matched set and each gets a different experimental group at random. We chose greedy matching because the book's R and Python code both use it. Its matched sets are already tight on the book's chapter 9 data. Optimal matching would add a dependency for pairs and is NP-hard for three or more experimental groups. We keep the leftovers because no subject is lost, group sizes differ by at most one, the assignment stays random, and the chapter 9 code runs unchanged.

## Considered options

- **Optimal matching** (non-bipartite matching, e.g. nbpMatching) for pairs. Rejected: it covers two experimental groups only, adds a dependency, and would make the package disagree with the book.
- **Leftovers dropped at random before matching**, as the book's Python `stratified_assgnt_fun()` does. Rejected: it loses subjects. The R code also dropped leftovers before this decision, but silently and not at random (#20).
- **Leftovers kept with an NA experimental group**, or **dropped with a warning**. Rejected: either way, the leftovers end up in no experimental group.

## Consequences

- The matched sets depend on row order and not on the random seed. Only the assignment is random. The docs say so.
- The package and the book's Python notebook treat leftover subjects differently.
