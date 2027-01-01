# When does a Wilks set have uniform coverage?

[#139](https://github.com/JonasMoss/univariateML/issues/139), 2027-01-01. Written proofs, no Lean.
[Numerical check](check_wilks.py). Worked example: [truncated normal](truncation.md).

**Answer.** Look at the limit experiment and ask whether the null can be reached by an
information-orthogonal projection without leaving the model.

| Local geometry | Wilks set for a scalar |
|---|---|
| Projection onto the null stays in the model | Valid with the usual $\chi^2_1$ cutoff |
| One smooth face, oblique to the null | Valid with a cutoff $c(\rho)$ between $3.84$ and $4.23$ at 95 percent |
| Several faces, $d$ local coordinates | $\chi^2_d$ cutoff always works. No cutoff works for all $d$ |
| No Gaussian limit (moving support, singular information, lost identifiability) | Nothing here applies |

## Setup

Let $D$ be twice the log-likelihood drop from the model closure to the null. Assume

**(R)** every sequence of truths has a subsequence along which, in local coordinates with unit information and the truth at the origin,
$$D\Rightarrow\operatorname{dist}(G,C_0)^2-\operatorname{dist}(G,C)^2,\qquad G\sim N(0,I_d),$$
for closed sets $C_0\subseteq C$ containing the origin, and the limit has no atom at the cutoff.

It is enough to have a uniform quadratic expansion, localization of both maximizers at the local scale, and local parameter sets that converge (Painlevé–Kuratowski).
Under (R) the limiting size is the supremum of the limit tail probabilities over all such subsequences.
Let $L$ be a linear subspace of codimension $k$, with orthogonal projection $P_L$. In the original coordinates $P_L$ changes the interest parameter to its null value
along the least favorable direction.

## Case 1: no correction

**Theorem 1.** If $P_LC\subseteq C_0\subseteq L$, then $D\le|G-P_LG|^2\sim\chi^2_k$ pointwise. If this holds in every limit experiment, the Wilks set with the $\chi^2_k$ cutoff has uniform
asymptotic coverage at least nominal.

*Proof.* Let $p$ be a closest point to $G$ in $C$. Since $P_Lp\in C_0$,
$$D\le|G-P_Lp|^2-|G-p|^2=|P_{L^\perp}G|^2-|P_{L^\perp}(G-p)|^2\le|P_{L^\perp}G|^2.\qquad\square$$

Convexity is not needed. The condition holds when

- there is no boundary nearby,
- the interest parameter **is** the boundary coordinate, so the null is parallel to the face, or
- the efficient estimate of the interest parameter is uncorrelated with that of the boundary coordinate.

## Case 2: one smooth face

Let $k=1$, $L=\{w\cdot h=0\}$ and $C=\{\nu\cdot h\ge-\delta\}$ with unit vectors $w,\nu$ and $\delta\ge0$, and $C_0=C\cap L$. Then
$\rho=w\cdot\nu$ is the limit correlation between the unrestricted efficient estimates of the interest parameter and of the distance to the face. Put $|\rho|=\cos\varphi$.

**Theorem 2.** The limit law depends only on $\rho$ and $\delta$, not on $d$. For $0<|\rho|<1$,
$$\sup_{\delta\ge0}P(D>c)=\max\{P(\varphi,0),\,P(\chi^2_1>c)\},$$
with $P(\varphi,0)$ as in [Proposition 5](truncation.md#the-corner-is-the-worst-case). For $c\ge2.7$ and every $\rho$ it is at most
$$\kappa(c)=\tfrac12P(\chi^2_1>c)+\tfrac14P(\chi^2_2>c),$$
and $\kappa(c)$ is the limit as $|\rho|\to1$.

*Proof.* Both sets are unrestricted orthogonally to $\operatorname{span}(w,\nu)$, so those coordinates cancel. In the plane $C$ is a half-plane and $C_0$ a ray at angle $\varphi$ to its edge,
with the truth at distance $\delta/\sin\varphi$ along it. Apply Proposition 5. If $|\rho|=1$ or $\rho=0$, Theorem 1 applies, and $P(\chi^2_1>c)\le\kappa(c)$ by Lemma 6 there. $\square$

So a model whose limit experiments all have at most one smooth face has a uniformly valid 95 percent Wilks set for any smooth scalar with cutoff **$4.23$**, whatever the number of nuisance
parameters. Since $\rho$ is a continuous function of the truth, $c(\hat\rho)$ also works when $\rho$ is estimated consistently along the sequences in (R):

| $\lvert\rho\rvert$ | 0 | 0.5 | 0.71 | 0.8 | 0.9 | 0.95 | 0.99 | $\to1$ |
|---|---:|---:|---:|---:|---:|---:|---:|---:|
| Size of the cutoff 3.84 | .0500 | .0500 | .0502 | .0505 | .0521 | .0544 | .0583 | .0616 |
| 95 percent cutoff $c(\rho)$ | 3.84 | 3.84 | 3.85 | 3.86 | 3.92 | 4.00 | 4.13 | 4.23 |

**The jump at $|\rho|=1$.** Nearly parallel is the worst case and exactly parallel is harmless. What matters is whether the null line meets the face at a local distance. For the truncated normal mean it
does so at the uniform law, which breaks Wilks on a bounded window. On a half-line the corresponding point is missing from the closure, so Wilks holds.

## Case 3: several faces

Since the origin lies in $C_0$, $D\le|G|^2\sim\chi^2_d$, so that cutoff is always valid under (R). It cannot be replaced by a constant.
Already for two faces let $C$ be a wedge in the plane with angle close to $\pi$ and $C_0$ its apex. Then $D$ tends to $\tfrac12\chi^2_1+\tfrac12\chi^2_2$, and the size of $3.84$ is $9.8\%$.
Batlle et al. ([arXiv:2310.02461](https://arxiv.org/abs/2310.02461)) prove that no finite-mean law dominates $D$ for all dimensions. Here a numerical least favorable or adaptive cutoff is needed.

## Edges in our families

These concern the edge only. A uniform statement over a whole family needs (R) at every other limit too.

| Model → edge | Interest | $\rho$ at the edge | Wilks there |
|---|---|---:|---|
| Gompertz → exponential | $b$ | boundary coordinate | valid |
| Gompertz → exponential | $a$ | $-1/\sqrt2$ | size $5.02\%$ |
| negative binomial → Poisson | mean | $0$ | valid |
| Student t → normal | location, or SD | $0$ | valid |
| Student t → normal | ordinary scale $\sigma$ | $-2/\sqrt7$ | size $5.03\%$ |

*Calculations.* At the unit exponential the Gompertz scores are $1-x$ for $a$ and $x-x^2/2$ for $b$, with information $\begin{pmatrix}1&1\\1&2\end{pmatrix}$. At the standard normal the scores for
$\log\sigma$ and $1/\nu$ are $z^2-1$ and $(z^4-2z^2-1)/4$, with information $\begin{pmatrix}2&2\\2&7/2\end{pmatrix}$. To first order $\log\mathrm{SD}=\log\sigma+1/\nu$, whose estimate is uncorrelated with that of $1/\nu$.
For the negative binomial the mean and size are information-orthogonal. Location follows by symmetry.

## Prior work

The ingredients are known. The framework of drifting truths and least favorable cutoffs is due to Andrews and Guggenberger (2009), and the boundary limits to Chernoff (1954) and Self and Liang (1987).
Menéndez, Rueda and Salvador (1992) studied obliqueness of cone hypotheses; Theorem 1 is in that spirit, but their paper has not been read in full here.
Cavaliere, McCloskey, Pedersen and Rahbek ([arXiv:2507.19603](https://arxiv.org/abs/2507.19603)) give uniform adaptive cutoffs with several boundary nuisances, and Shedden and Ekvall
([arXiv:2610.33912](https://arxiv.org/abs/2610.33912)) uniform score-based sets.
A short search on 2027-01-01 did not find the closed form $\kappa(c)$ as a sharp bound over $\rho$ and distance. That is not evidence that it is new.
