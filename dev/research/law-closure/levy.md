# The infinite-mean face that loses every finite comparison

[Law inventory](README.md) · [Closure proof](mixtures.md) ·
[Inverse Gaussian](../../../univariateML-cpp/include/cppunivariate/distributions/invgauss/README.md) ·
[Poisson inverse Gaussian](../../../univariateML-cpp/include/cppunivariate/distributions/pig/README.md)

The [PIG existence proof](../evaluations/2026-11-25-pig-math-report.md#joint-paths-to-the-boundary)
already identifies the Poisson–Lévy limit and proves that it loses on
every sample with positive total. It has no row in the original pointwise
map. There is nevertheless a precise answer when that limit generates
the data. It is shared by two quite different observation schemes.

## One theorem for both observations

Let $X$ have inverse Gaussian mean $\mu$ and shape $\lambda$, and put
$s=1/\mu$. Write $L_\lambda$ for the Lévy law on $(0,\infty)$ with density
$$
 f_\lambda(x)=\sqrt{\lambda/(2\pi)}x^{-3/2}e^{-\lambda/(2x)}.
$$
Observe either $Y=X$ directly or $Y\mid X\sim\operatorname{Pois}(X)$.
Take iid observations at $s=0$, i.e. $X\sim L_{\lambda_0}$ with
$0<\lambda_0<\infty$. Fit $s$ freely and either hold $\lambda=\lambda_0$
or fit it. In each of these **four** cases a unique finite ordinary
global MLE exists with probability tending to one. Jointly, with
$S=\sum Y_i$,
$$
 \left(S/n^2,\ \hat\mu/n,\ n\hat s,\ \sqrt n(\hat\lambda-\lambda_0)\right)
 \Rightarrow (W,W,1/W,G),\qquad
 W\sim L_{\lambda_0},\quad G\perp W .
$$
Omit $G$ for held shape. Otherwise $G\sim N(0,1/I)$, where
$$
 U(Y)=E_0[1/(2\lambda_0)-1/(2X)\mid Y],\qquad
 I=E_0 U^2 .
$$
For direct observation $I=1/(2\lambda_0^2)$. In both experiments the
gain in twice log likelihood over the best fit on the infinite-mean
face converges jointly to $\lambda_0/W\sim\chi^2_1$. There is no atom
at zero. The shape of this likelihood ratio alone would hide the
random curvature and the rate $n$ for inverse mean.

## Stable total and independent score

Since $\lambda_0/X\sim\chi^2_1$, the stated direct information follows.
The Laplace transform of $X$ is $e^{-\sqrt{2\lambda_0 t}}$ by Gaussian
integration. For counts replace $t$ by $1-e^{-t}$. Thus $S/n^2$
has the asserted limit. The conditional score is centered and square
integrable. It has positive variance for counts since the zero mass
$e^{-\sqrt{2\lambda}}$ is strictly decreasing with nonzero derivative.

For the joint convergence with $Z_n=\sum U(Y_i)/\sqrt n$ expand the
one-observation Laplace and characteristic transform. The cross term
between $1-e^{-tY/n^2}$ and $e^{iuU/\sqrt n}-1$ is $o(1/n)$.
For bounded $U$ use $E(1-e^{-tY/n^2})=O(1/n)$. For the tail use
Cauchy–Schwarz and $|e^{ix}-1|\le |x|$ to bound it by
$O(1/n)\|U\mathbf1_{\{|U|>K\}}\|_2$, then increase $K$. Taking
the $n$th power gives independence.

## Direct observation

The density at finite mean is
$f_\lambda(x)\exp(\lambda s-\lambda s^2 x/2)$.
Maximizing in $s$ gives $\hat s=n/S$ exactly and adds
$\lambda n^2/(2S)$ to the face log likelihood. At free shape
$\hat\lambda^{-1}=\overline{1/X}-n/S>0$ almost surely for $n\ge2$.
The face estimate omits $n/S=O_P(n^{-1})$. The CLT and delta method
give the result. Reoptimizing shape changes the gain by $o_P(1)$,
by the face Hessian $-n/(2\lambda^2)$ and the $O_P(1/n)$ displacement.

## Counts

The key identity handles Poisson observation noise without replacing
the unobserved sample by its average. Let $g_b$ be the count mass
under $L_b$, and put $c=1+\lambda s^2/2$. The change of variable
$x'=cx$ in the mixing integral gives exactly
$$
 p_{\lambda,s}(y)=e^{\lambda s} c^{-y}g_{\lambda c}(y).                 \tag{1}
$$

**Localization.** Here is a useful general count-law argument. For
truth $p$ on a countable space with finite entropy, almost surely the
empirical law $P_n$ has $D(P_n\Vert p)\to0$. Indeed its cross entropy
converges by the strong law, and its entropy has liminf at least that
of $p$ by Fatou, summing nonnegative terms. Hence any sequence matching
the true log likelihood up to $o(n)$ total loss has
$D(P_n\Vert p_{\rm fit})\to0$ and tends in total variation to truth
by Pinsker and the empirical law of large numbers. The argument holds
in probability for stochastic slack. Finite entropy here follows from
$E\log(1+Y)\le E\log(1+X)<\infty$ by comparison with masses proportional
to $(1+y)^{-2}$.

To see what this implies for coefficients put $t=\lambda s$ and
$d=\sqrt{t^2+2\lambda}-t$. Then $p(0)=e^{-d}$ and
$p(1)/p(0)=\lambda/(t+d)=d(t+d/2)/(t+d)$ by the count generating
function. The first value forces $d\to\sqrt{2\lambda_0}$, and the
second forces $t\to0$ since its limit is $d_0/2$. Thus all competitive
fits have $\lambda\to\lambda_0$ and $s\to0$. This includes sequences
on the face itself. The ordinary supremum dominates the truth by
continuity. Almost surely for large $n$ every competitor at least as
good as truth lies in a compact box allowing $s=0$ and strictly positive
shape. For example, if competitors outside a fixed such neighborhood
occurred infinitely often the preceding argument on that subsequence
would contradict the two mass limits. Compact continuity gives attainment
there. The inward derivative at zero is $n\lambda>0$ by (1), so the
winner is finite. Uniqueness follows from the
[finite-sample profile](../evaluations/2026-11-25-pig-math-report.md#existence-and-uniqueness-by-held-mask)
on positive totals. These occur eventually almost surely. The face alone
has a compact maximizer by the same argument for its own comparison.

**Expansion.** Let $F_n(b)=\sum\log g_b(Y_i)$. On any compact positive
shape interval the first three log-mass derivatives are bounded uniformly
in the count. Differentiating under the integral expresses them via
conditional moments of $X^{-1}$ through order three. Each such moment
is largest at count zero, since multiplying the conditional density by
$x^y$ tilts toward larger $x$. At zero these moments are continuous and
bounded on the interval by exponential damping at both ends. The same
bounds justify summing derivatives of masses, for instance by integrating
absolute density derivatives before summing the Poisson kernel.
Hence $F_n'(\lambda_0)=\sqrt n Z_n$ and $F_n''/n\to -I$ on shrinking
neighborhoods in probability, by the LLN and the third derivative bound.

Relative to $F_n(\lambda)$ the gain is
$$
 n\lambda s-S\log c+F_n(\lambda c)-F_n(\lambda).                      \tag{2}
$$
At a winner it is nonnegative, the last difference is $O(ns^2)$,
and $\log c\ge C s^2$ locally for a fixed $C>0$. Since $S/n^2$
converges to a strictly positive variable, $n\hat s=O_P(1)$.
Uniformly on bounded $h=ns$ and compact positive shape intervals (2) is
$$
 \lambda(h-h^2 S/(2n^2))+o_P(1).
$$
Its shape derivative is $O_P(1)$ there by the same bounds. Thus at free
shape the score gives $\sqrt n(\hat\lambda-\lambda_0)=Z_n/I+o_P(1)$,
and the maximizing shape on the face has the same expansion.
Their face log likelihoods differ by $o_P(1)$ by Taylor expansion.
Quadratic separation in $h$ gives $n\hat s=n^2/S+o_P(1)$, first with
$S/n^2$ bounded above and away from zero, then by tightness of it and
its reciprocal. Substitution proves the gain and the joint law.
The exact identity $\hat\mu=S/n$ also follows for both coefficients
free from the finite-sample profile. It was not needed with shape held.
