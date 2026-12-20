# BehavioralDataAnalysis

Companion tools for the book *Behavioral Data Analysis with R and Python* (O'Reilly): Bootstrap confidence intervals and stratified randomization for experiments on behavioral data.

## Stratified randomization

**Stratified randomization**:
Random assignment of subjects to experimental groups after grouping similar subjects into matched sets, so that the experimental groups are balanced on the matching variables.
_Avoid_: stratified assignment, paired assignment, pair matching (as names for the whole method)

**Subject**:
One unit that receives an experimental group, identified by a single id that is unique within the data (e.g. a property, a customer).
_Avoid_: row, unit, individual

**Experimental group**:
One of the conditions subjects are assigned to, such as the control group or a treatment group.
_Avoid_: arm, treatment, group (alone, when ambiguous)

**Matching variable**:
A subject characteristic used to judge which subjects are similar to each other.
_Avoid_: covariate, feature, stratification variable

**Matched set**:
A group of subjects similar to each other on the matching variables, as many as there are experimental groups, each of whom gets a different experimental group at random.
_Avoid_: stratum, block, pair (for more than two experimental groups)

**Pair**:
A matched set when there are exactly two experimental groups.

**Incomplete matched set**:
The leftover subjects, fewer than the number of experimental groups, that remain when the number of subjects isn't a multiple of it; each still gets a different experimental group.
_Avoid_: leftovers, remainder (as the term for the set)

## Bootstrap

**Metric function**:
A function that computes one number of interest (a mean, a difference, a coefficient) from a dataset.
_Avoid_: statistic function, fct

**Bootstrap sample**:
A dataset of the same size as the original, drawn from it at random with replacement.
_Avoid_: resample (as a noun, when ambiguous), replicate

**Bootstrap replicate**:
The value of the metric function computed on one Bootstrap sample.
_Avoid_: draw, iteration, simulation

**Percentile confidence interval**:
A confidence interval whose bounds are the Bootstrap replicates at the matching lower and upper percentiles, taken from the sorted replicates without interpolating between them.
_Avoid_: quantile interval, Bootstrap interval (alone)
