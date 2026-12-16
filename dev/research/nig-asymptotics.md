# When the data are normal, how often does the normal win?

Draw independent observations from a normal distribution. Fit the
four-parameter **normal inverse Gaussian** (NIG) family by maximum
likelihood. Allow its limiting distributions to compete too, including
the normal with its mean and variance fitted to the sample.

As the sample grows, the fitted distribution converges to the true normal.
What is the limiting probability that the normal itself wins?

**Zero.**

![For normal data with all four NIG parameters free, the limiting probabilities are 50% for a finite NIG fit, 25% for each inverse Gaussian side and 0% for the exact normal at the lower vertex.](figures/nig-triangle.svg)

Each point in the triangle represents a shape. The ordinary NIG family
fills the interior. On either sloping side the best likelihood can only
be approached by sending parameters to a limit. There the winning law
is a shifted inverse Gaussian, reflected for left skew.

All three ways of winning bring the fit closer to the bottom vertex.
That is how the fitted law can converge to the normal even as the
probability of landing exactly on it goes to zero.

## What decides the winner?

Even normal samples have a little skewness. Near the normal vertex,
the fit can follow that skewness in either direction along the sides.
To first order, positive sample excess kurtosis sends the fit into the
interior. Negative excess kurtosis leaves it on a side, with the sign of
the skewness deciding which one. Under normal sampling the two fluctuations
are asymptotically independent and symmetric. That gives the 50–25–25 split.

Now hold just the NIG location parameter fixed. This removes the
independent skewness direction near the vertex. The limiting probability
of an exact normal fit jumps **from zero to one half**. The other half
still gives an ordinary NIG fit.

These are [written results for the global likelihood](evaluations/2026-12-13-nig-normal.md).
They concern the exact maximum over the family and its limits. A
numerical fitter with a stopping tolerance can make a different decision.

<details>
<summary>The coordinates and the rates</summary>

For the usual NIG parameters, put
$\gamma=\sqrt{\alpha^2-\beta^2}$,
$\xi=(1+\delta\gamma)^{-1/2}$ and $\chi=\xi\beta/\alpha$.
Plot $\chi$ horizontally and $\xi$ vertically. The normal is at
$(0,0)$ and the sloping sides satisfy $|\chi|=\xi$. With all four
parameters free, the fitted height above the vertex shrinks on the
$n^{-1/4}$ scale in the interior and the $n^{-1/2}$ scale on the sides.

The open top edge gives a Cauchy law after centering at $\mu$ and
scaling by $\delta$. The [upper corners](evaluations/2026-11-30-nig-math-report.md#shape-limits-and-boundary-rates)
depend on the path and normalization. If the data actually come from a
[Cauchy distribution](evaluations/2026-12-13-nig-cauchy.md), the fitted
height tends to one while the horizontal coordinate converges in
distribution to the arcsine law on $(-1,1)$.

</details>

## Beyond the triangle

The [NIG guide](evaluations/2026-12-13-nig-guide.md) and the
[additional fixed-parameter results](law-closure/extra-nig.md) cover
all 15 ways of leaving at least one NIG parameter free. The boundary
proofs are written, with [parts of the analysis](../lean/Asymptotics/Families/NIGBoundaryNormalSeam.lean)
formalized in Lean.

Across 88 families, our [asymptotics map](asymptotics-coverage/README.md)
classifies 1,049 cases by the parameters being fitted and the distribution
generating the data. It records 842 cases with a limiting law for the
estimator. Of these, [720 link directly to Lean results](asymptotics-coverage/qualifications.md),
including conditional theorems and laws for sets of estimates. The other
cases in the map include unbounded likelihoods, unattained suprema and
distributions incompatible with the fixed parameters.

For a different surprise, see [Tukey lambda](evaluations/2026-12-13-tukey-guide.md).
As the shape changes, the rate for estimating a moving endpoint can pass
from $\sqrt n$ through $\sqrt{n\log n}$ to $n^\lambda$.

[Back to univariateML](../../README.md) · [How hard can it be to fit a binomial?](why-univariateML.md)
