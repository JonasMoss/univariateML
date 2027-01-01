# Uniform Wilks sets near model boundaries

A self-contained paper-in-progress. Started 2027-01-01. Everything about when Wilks sets keep their coverage
uniformly goes in this folder. Tracked in [#181](https://github.com/JonasMoss/univariateML/issues/181).

**Question.** A Wilks set keeps the parameter values whose likelihood is within a cutoff of the maximum over the model *closure*. When does it have
its nominal coverage uniformly over the model, and what is the right cutoff when the usual one fails?

**Answer so far.** Zoom in at the local scale, with the information as the metric. Let $k$ be the dimension of the interest parameter.

| Local geometry | Uniformly valid cutoff |
|---|---|
| Projecting onto the null never leaves the model | $\chi^2_k$, the usual one |
| At most $m$ flat faces, interest gradient [linearly independent](criterion.md#when-the-null-touches-a-corner) of their normals | quantile of $\tfrac14\chi^2_{m+k-2}+\tfrac12\chi^2_{m+k-1}+\tfrac14\chi^2_{m+k}$, and this is sharp |
| Any shape, $d$ local coordinates | $\chi^2_d$ |
| No Gaussian limit | outside the theory |

For a scalar parameter at 95 percent the second row gives

| Faces $m$ | 0 | 1 | 2 | 3 | 4 | 5 |
|---|---:|---:|---:|---:|---:|---:|
| Cutoff | 3.84 | 4.23 | 6.25 | 8.02 | 9.66 | 11.23 |
| Worst size of 3.84 | .05 | .06 | .16 | .28 | .43 | .57 |

The cutoffs are proved for all $m$. In the last row the values for $m\ge3$ are proved as lower bounds only, because the theorem needs a cutoff of at least $m+1$. Numerically they are also the upper bounds to two decimals.

## Chapters

1. [The criterion](criterion.md): setup, when no correction is needed, one face and its correlation, edges in our families.
2. [Several boundaries](faces.md): the sharp bound and its proof.
3. [Interest parameters](interest.md): smooth functions such as means and quantiles, and the uniform coverage theorem for them.
4. [Gompertz](gompertz.md): uniform coverage over a whole base family.
5. [Truncated normal](truncated-normal.md) over its whole parameter space.
6. [GB2](gb2.md) near the lognormal.
7. [Survey](survey.md): which of our families need which cutoff. At regular edges $3.84$ is nearly right everywhere.

Checks: [faces](check_faces.py), [truncated normal](check_truncated_normal.py), [interest parameters and Gompertz](check_interest.py), [survey](survey.py) and [GB2](check_gb2.py), each about a minute or less.

## Status

The proofs are written and none are in Lean. Chapters 1 to 6 have been through one review by independent AI agents. They found no false theorem, and their corrections to the surrounding text are included. No person has reviewed the proofs.
The GB2 chapter assumes its limit experiment. The numbers are checked by quadrature and simulation.

## Open

Tracked in [#181](https://github.com/JonasMoss/univariateML/issues/181).

- Tips that are not made of finitely many flat sides, such as a zero covariance matrix: is $\tfrac12\chi^2_{d-1}+\tfrac12\chi^2_d$ the sharp bound for convex sets in $d$ local coordinates?
- The edges the survey left unclassified.
- Cutoffs that use the estimated information matrix and distances, compared with the constant above.
- More families over their whole parameter space. Gompertz is done; log-concavity in linear coordinates makes the next ones easiest.
- Estimated truncation bounds.

## Prior work

The framework of drifting truths and least favorable cutoffs is due to Andrews and Guggenberger (2009), and the boundary limits to Chernoff (1954) and Self and Liang (1987).
The literature search so far is short, and papers marked * have been seen only in summary.

- Menéndez, Rueda and Salvador* ([1992](https://www.projecteuclid.org/euclid.aos/1176348904)) study obliqueness of cone hypotheses. Theorem 1 of chapter 1 is in that spirit.
- Hjort and Pollard (1993), *Asymptotics for minimisers of convex processes*, is the source of the convexity argument in chapter 4. Cited from memory.
- Cavaliere, McCloskey, Pedersen and Rahbek ([2025](https://arxiv.org/abs/2507.19603)) give uniform adaptive cutoffs with several boundary nuisances, by simulation and a Bonferroni step.
- Batlle, Patil, Stanley, Owhadi and Kuusela ([2023](https://arxiv.org/abs/2310.02461)) refute the Burrus conjecture that $\chi^2_1$ always suffices, and show that no law with finite mean works in all dimensions.
- Shedden and Ekvall ([2026](https://arxiv.org/abs/2610.33912)) give uniform score-based sets.
- Bertinelli Salucci* ([2026](https://arxiv.org/abs/2601.03909)) gives the limit at a boundary point with inequality-constrained nuisance parameters.

We have not found the sharp bound of chapter 2 stated elsewhere. That is not evidence that it is new.
