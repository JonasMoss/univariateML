# The squared score controls the doubled root

[Lean proof](../../../lean/Asymptotics/Intrinsic/ScoreChart.lean) · [checks](CheckRoot.lean) · [axioms](root-axioms.txt)

Take a density chart $h\mapsto f_h$ on a closed ball about zero in a real normed space, with $p=f_0$. Off one common null set assume that for every $h$ in the ball,
$$
f_h(x)>0,\qquad Df_h(x)=f_h(x)s_h(x),\qquad
f_h(x)\|s_h(x)\|^2\le W(x),\qquad W\in L^1(\mu).
$$
Here $s_h(x)$ is a continuous linear functional on directions. The envelope controls a product at the same parameter. It need not separately dominate the supremum of each factor.

The chain rule gives
$$
D(2\sqrt{f_h(x)})=\sqrt{f_h(x)}s_h(x).
$$
The squared operator norm is exactly the bounded product. The mean value inequality on the ball, followed by squaring, gives
$$
\big[2(\sqrt{f_h(x)}-\sqrt{p(x)})\big]^2\le W(x)\|h\|^2 .
$$
In particular no factor of four is lost. Density differentiability also gives the observation-wise continuity on the ball. Neither step differentiates the score.

**What Lean constructs.** Supply a continuous linear map $A$ into $L^2(\mu)$ representing $h\mapsto\sqrt{p(x)}s_0(x)h$, membership of the ball image in the fitted set $Q$, and local coverage. Coverage means that for every $b>0$, all sufficiently Hellinger-close trials in $Q$ are representable with $\|h\|\le b$. Then `FirstChart.of_score` gives the full `FirstChart` structure. Its local data only need a positive radius, with no dimension cutoff.

**Two-piece Student.** Center the reported chart at the truth by translation. [joint_envelopes and density_deriv](../../../lean/Asymptotics/Families/TwoPieceStudentMoments.lean#L25) give the analytic inputs, including at the moving join. Set
$$
W(x)=CB^2(1+x^2)^{-(a-2b)}.
$$
The supplied strict margin $a-2b>1/2$ suffices. No $a-4b$ margin or derivative of the score across the join is needed. This application is a written calculation. The [review](two-piece-review.md) explains why the classical score derivative route fails there.

**Where this stops.** The [Gaussian result](../../../lean/Asymptotics/Intrinsic/ChartGaussian.lean#L86) separately uses a finite-dimensional whitened score frame with an invertible coordinate map, probability laws, score centering, local VC control, an IID sample, Hellinger consistency, likelihood comparison and fit measurability. For two-piece Student, obtaining local coverage and VC control in Lean and connecting the fit would still be necessary. Keep its current limit proof. The constructor also requires positivity throughout the ball off a common null set, so moving support requires separate reasoning.
