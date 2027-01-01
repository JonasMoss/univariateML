# The criterion

Part of [Uniform Wilks sets](README.md). [Numerical check](check_faces.py).

**Answer.** Look at the limit experiment and ask whether the null can be reached by an
information-orthogonal projection without leaving the model.

| Local geometry | Wilks set for a scalar |
|---|---|
| Projection onto the null stays in the model | Valid with the usual $\chi^2_1$ cutoff |
| One smooth face, oblique to the null | Valid with a cutoff $c(\rho)$ between $3.84$ and $4.23$ at 95 percent |
| $m$ faces | Valid with a [sharp cutoff that grows with $m$](faces.md): 6.25 for two faces, 8.02 for three |
| No Gaussian limit (moving support, singular information, lost identifiability) | Nothing here applies |

## Setup

Let $D$ be twice the log-likelihood drop from the model closure to the null. Assume

**(R)** every sequence of truths has a subsequence along which, in local coordinates with unit information and the truth at the origin,
$$D\Rightarrow\operatorname{dist}(G,C_0)^2-\operatorname{dist}(G,C)^2,\qquad G\sim N(0,I_d),$$
for closed sets $C_0\subseteq C$ containing the origin. The limit has no atom at any $c>0$.

It is enough to have a uniform quadratic expansion, localization of both maximizers at the local scale, and local parameter sets that converge (Painlevé–Kuratowski).
Under (R) the limiting size is the supremum of the limit tail probabilities over all such subsequences.
Let $L$ be a linear subspace of codimension $k$, with orthogonal projection $P_L$. In the original coordinates $P_L$ changes the interest parameter to its null value
along the least favorable direction.

## Case 1: no correction

**Theorem 1.** If $P_LC\subseteq C_0\subseteq L$, then $D\le|G-P_LG|^2\sim\chi^2_k$ pointwise. If this holds in every limit experiment, the Wilks set with the $\chi^2_k$ cutoff has uniform
asymptotic coverage at least nominal.

*Proof.* Let $p$ be a closest point to $G$ in $C$. Since $P_Lp\in C_0$,
$$D\le|G-P_Lp|^2-|G-p|^2=|P_{L^\perp}G|^2-|P_{L^\perp}(G-p)|^2\le|P_{L^\perp}G|^2.\qquad\square$$

For convex cones this is due to Menéndez, Rueda and Salvador ([1992](https://doi.org/10.1214/aos/1176348904), Lemma 2.1 and (2.9)). Convexity is not needed. The condition holds when

- there is no boundary nearby,
- the interest parameter **is** the boundary coordinate, so the null is parallel to the face, or
- the efficient estimate of the interest parameter is uncorrelated with that of the boundary coordinate.

## Case 2: one smooth face

Let $k=1$, $L=\{w\cdot h=0\}$ and $C=\{\nu\cdot h\ge-\delta\}$ with unit vectors $w,\nu$ and $\delta\ge0$, and $C_0=C\cap L$. Then
$\rho=w\cdot\nu$ is the limit correlation between the unrestricted efficient estimates of the interest parameter and of the distance to the face. Put $|\rho|=\cos\varphi$.

**Theorem 2.** The limit law depends only on $\rho$ and $\delta$, not on $d$. For $0<|\rho|<1$,
$$\sup_{\delta\ge0}P(D>c)=\max\{P(\varphi,0),\,P(\chi^2_1>c)\},$$
where $P(\varphi,0)=P(D_{\varphi,0}>c)$ for the planar variable in [Proposition B](faces.md#reduction-to-one-ray). For $c\ge2$ and every $\rho$ it is at most
$$\kappa(c)=\tfrac12P(\chi^2_1>c)+\tfrac14P(\chi^2_2>c),$$
and $\kappa(c)$ is the limit as $|\rho|\to1$.

*Proof.* Both sets are unrestricted orthogonally to $\operatorname{span}(w,\nu)$, so those coordinates cancel. In the plane $C$ is a half-plane and $C_0$ a ray at angle $\varphi$ to its edge,
with the truth at distance $\delta/\sin\varphi$ along it. Apply Proposition B and its Step 1 with $N=2$. If $|\rho|=1$ or $\rho=0$, Theorem 1 applies, and $P(\chi^2_1>c)\le\kappa(c)$ is the case $\varphi=\pi/2$. $\square$

So a model whose limit experiments all have at most one smooth face, with null $C\cap L$, has a uniformly valid 95 percent Wilks set with cutoff **$4.23$**, whatever the number of nuisance
parameters. This covers any smooth scalar whose level sets are [not tangent to the face](interest.md#where-a-smooth-function-goes-wrong). Put $c(\pm1)=4.23$, which makes $c(\cdot)$ continuous. Then $c(\hat\rho)$ also
works when $\rho$ is estimated consistently along the sequences in (R). At $|\rho|=1$ the smaller $3.84$ needs the condition of Theorem 1 to be checked, for example by Proposition 3:

| $\lvert\rho\rvert$ | 0 | 0.5 | 0.71 | 0.8 | 0.9 | 0.95 | 0.99 | $\to1$ |
|---|---:|---:|---:|---:|---:|---:|---:|---:|
| Size of the cutoff 3.84 | .0500 | .0500 | .0502 | .0505 | .0521 | .0544 | .0583 | .0616 |
| 95 percent cutoff $c(\rho)$ | 3.84 | 3.84 | 3.85 | 3.86 | 3.92 | 4.00 | 4.13 | 4.23 |

### A quick test: one value on the face

Let the closure have regular local coordinates $(b,\eta)$ with the face at $b=0$.

**Proposition 3.** Suppose that near the face every level set of the interest parameter is a graph $b=\beta(\eta)$ with $\beta>0$, or the face itself, and that
$\beta\to0$ and $\nabla\beta\to0$ uniformly, for $\eta$ in a compact set with the truths in its interior, along the level sets through truths that tend to the face. Assume the expansion and localization behind (R). Then along truths tending to the face, $D$ is asymptotically at most $\chi^2_1$ in distribution.

*Proof.* Let the truth be at $(b_n,\eta_n)$ with $b_n\to0$. At the scale $n^{-1/2}$ the level set through it is a graph whose slope tends to zero, so it converges to the hyperplane parallel to the face through the truth. The local set
is a half-plane containing that line. Projection onto the line stays in it, and Theorem 1 applies. If the truth is on the face, the null is the edge of the half-plane and the same argument works. $\square$

The assumption says that the parameter takes a **single value on the whole face**, possibly infinite, and approaches it regularly. A sufficient condition is $g(\psi)=b\,u(b,\eta)$ for a monotone $g$ and a smooth $u>0$:
the gradient $(u+bu_b,\,bu_\eta)$ tends to $(u,0)$. This covers shapes that diverge at the face, such as the degrees of freedom of a t family.

For the truncated normal mean, $-1/(2\mu)=b/|\theta_1|$ with $b=-\theta_2$. So $u=1/|\theta_1|$, which is fine on a half-line after scaling. On a bounded window it blows up at the uniform law $\theta_1=0$.

So with one face nearby there are three cases for a scalar:

1. one value on the face: $3.84$,
2. varies along the face, uncorrelated with the distance to it: $3.84$,
3. varies and is correlated: $c(\rho)$, at most $4.23$.

and one that is not covered: a level set that **touches** the face tangentially at some point.

### When the null touches a corner

Theorems 2 and A need the local null to be all of $C\cap L$. Setup (R) gives only $C_0\subseteq C\cap L$, and curvature can make it smaller, down to a single point.

**Independence condition.** It is enough that $\nabla g$ and the normals of the faces meeting at the limit point are linearly independent. Then $g$ and the boundary functions can be used as coordinates, as in
[Theorem 4](interest.md#uniform-coverage-for-a-smooth-function).

Without it, in regular Gaussian models with the truth at the origin:

| Interest | Faces | Local null | Limit of $D$ | Size of the cutoff in the table |
|---|---|---|---|---:|
| $y+x^2$ | $y\ge0$ | a point | $\tfrac12\chi^2_1+\tfrac12\chi^2_2$ | 8.0% at 4.23 |
| $y+x^3$ | $y\ge0$ | a ray in the edge | $\kappa_2$ | 5.0% at 4.23, 6.2% at 3.84 |
| $b_1+b_2+\eta^2$ | $b_1,b_2\ge0$, almost parallel to each other and to the null | a point | $\tfrac12\chi^2_2+\tfrac12\chi^2_3$ | 7.2% at 6.25 |

In the last row the level set is not tangent to either face, only to their intersection. The cutoff $\chi^2_d$ is always valid.

**The jump at $|\rho|=1$.** Nearly parallel is the worst case. Exactly parallel is harmless when the local null is a full line. What matters is whether the null line meets the face at a local distance. For the truncated normal mean it
does so at the uniform law, which breaks Wilks on a bounded window. On a half-line the corresponding point is missing from the closure, so Wilks holds.

## Case 3: several faces

See [Several boundaries at once](faces.md). With $m$ faces the sharp worst-case tail for a scalar is $\tfrac14\chi^2_{m-1}+\tfrac12\chi^2_m+\tfrac14\chi^2_{m+1}$. Case 2 is $m=1$.

## Edges in our families

The [survey](survey.md) goes through the package. Three calculations by hand:

At the unit exponential the Gompertz scores are $1-x$ for $a$ and $x-x^2/2$ for $b$, with information $\begin{pmatrix}1&1\\1&2\end{pmatrix}$. At the standard normal the scores for
$\log\sigma$ and $1/\nu$ are $z^2-1$ and $(z^4-2z^2-1)/4$, with information $\begin{pmatrix}2&2\\2&7/2\end{pmatrix}$. To first order $\log\mathrm{SD}=\log\sigma+1/\nu$, whose estimate is uncorrelated with that of $1/\nu$.
For the negative binomial the mean and size are information-orthogonal. Location follows by symmetry.
