# Several boundaries at once

Part of [Uniform Wilks sets](README.md). The setup is in [the criterion](criterion.md#setup). [Numerical check](check_faces.py).

For $N\ge2$ put
$$\kappa_N(c)=\tfrac14P(\chi^2_{N-2}>c)+\tfrac12P(\chi^2_{N-1}>c)+\tfrac14P(\chi^2_N>c),\qquad\chi^2_0=0.$$

**Theorem A.** Let $G\sim N(0,I_d)$, let $C=\{h:\nu_i\cdot h\ge-\delta_i,\ i\le m\}$ with $m\ge1$ and $\delta_i\ge0$, let $L$ be a linear subspace of codimension $k\ge1$ and $C_0=C\cap L$. Then
$$P\{\operatorname{dist}(G,C_0)^2-\operatorname{dist}(G,C)^2>c\}\le\kappa_{m+k}(c)\qquad\text{for all }c\ge m+k.$$
For $d\ge m+k$ the constant is sharp: the supremum over such $C$ and $L$ equals $\kappa_{m+k}(c)$.

So suppose every limit experiment has at most $m$ faces and null $C_0=C\cap L$, or is a limit of such pairs $(C_n,C_n\cap L_n)$. Then solving $\kappa_{m+k}(c)=\alpha$ gives a uniformly valid cutoff. The condition on $C_0$ is not
automatic: it follows from the [independence condition](criterion.md#when-the-null-touches-a-corner). The condition $c\ge m+k$ holds in every case of the table.

| Scalar interest, faces $m$ | 1 | 2 | 3 | 4 | 5 | 10 |
|---|---:|---:|---:|---:|---:|---:|
| 90 percent | 2.95 | 4.78 | 6.40 | 7.90 | 9.35 | 16.06 |
| 95 percent | 4.23 | 6.25 | 8.02 | 9.66 | 11.23 | 18.41 |
| 99 percent | 7.29 | 9.64 | 11.68 | 13.55 | 15.33 | 23.37 |

**What counts as a face.** Only constraints active at the local scale count. A smooth curved boundary looks flat there, so it is one face, as long as the null does not touch it tangentially. One whose normal is orthogonal, in the information metric, to the interest directions and to all
the other face normals splits off and cancels. So $m$ is the number of faces that are linked to the interest parameter through correlations. The number of nuisance parameters does not matter.

## What the worst case looks like

Take a scalar interest parameter $w\cdot h$. Let all faces be almost parallel to the null, $\nu_i\propto w+\varepsilon u_i$ with $u_i\in L$ and $\varepsilon\to0$. Then $C$ tends to the half-space
$\{w\cdot h\ge0\}$, so the free fit is hardly constrained. But on the null, where $w\cdot h=0$, the constraints become $u_i\cdot h\ge0$, which can be **any** cone with $m$ faces. Choose a narrow
one, close to a ray. The truth is at its apex.

The null fit is then nailed down in $m-1$ directions and half nailed in one more, while the free fit is half free in the interest direction:
$$D\approx\chi^2_{m-1}+(Z_1^+)^2+(Z_2^+)^2.$$
This is the mixture in $\kappa_{m+1}$. Each additional face costs about one degree of freedom, because each can remove one nuisance direction from the null fit while leaving the free fit alone. In statistical terms, the
nuisance parameters are all near their boundaries, and their efficient estimates are strongly correlated with that of the interest parameter.

Since $D\ge\chi^2_{m-1}$ here, no constant cutoff works for every $m$. The mean of the variable is $m$. With one face the mean is $1$, the same as for $\chi^2_1$, and only the tail is
slightly heavier. That is why one face is so benign.

## Proof of Theorem A

### Reduction to one ray

Coordinates orthogonal to $L^\perp$ and to all $\nu_i$ are unrestricted in both sets and cancel. Let $u_i=P_L\nu_i$, $V=\operatorname{span}(u_i)$ and $s=\dim V\le m$. We may replace $L$ by $V$ and work in
$V\oplus L^\perp$, which has dimension $s+k$. In $V$ the set $C_0=\{u_i\cdot h\ge-\delta_i\}$ contains no line, since the $u_i$ span $V$.

*If $s<m$*, then $D\le|G|^2\sim\chi^2_{s+k}$ because the truth $0$ is in $C_0$. Its tail is at most that of $\chi^2_{m+k-1}$.

*If $s=m$*, the $u_i$ are independent and $C_0=p+K$, where $p$ solves $u_i\cdot p=-\delta_i$ for all $i$ and $K=\{u_i\cdot h\ge0\}$. Since $0\in C_0$, $-p\in K$. Let $R$ be the ray from $p$ through $0$ (if $p=0$, any ray
in $K$). Then $R\subseteq C_0$. Pick one face and let $H=\{\nu_1\cdot h\ge-\delta_1\}\supseteq C$. So
$$D\le\operatorname{dist}(G,R)^2-\operatorname{dist}(G,H)^2.$$
The apex $p$ lies on the boundary of $H$. Let $\varphi\in[0,\pi/2]$ be the angle between $R$ and that boundary, and $t=|p|$. Coordinates orthogonal to both $R$ and $\nu_1$ contribute
squares of independent normals, $m+k-2$ of them. Hence the right side is distributed as $S+D_{\varphi,t}$, where $S\sim\chi^2_{m+k-2}$ is independent of the planar variable
$$D_{\varphi,t}=v^2+(a^-)^2-\{(a\sin\varphi+v\cos\varphi)^-\}^2,\qquad a\sim N(t,1),\ v\sim N(0,1).$$
Here $a$ and $v$ are the positions along and across the ray. (If $R$ is orthogonal to the boundary, the plane is spanned by $R$ and any other direction.)

Both cases follow from the next result with $N=m+k$: the first because $S+D_{\pi/2,0}\sim\chi^2_{N-1}$.

**Proposition B.** For $N\ge2$, $c\ge N$, all $\varphi\in[0,\pi/2]$ and $t\ge0$, $P(S+D_{\varphi,t}>c)\le\kappa_N(c)$, where $S\sim\chi^2_{N-2}$. Equality holds at $\varphi=t=0$.

### Step 1: only $t=0$ and $t=\infty$ matter

Let $0<\varphi<\pi/2$, $s=\sin\varphi$, $k=\cos\varphi$ and $M(a)=P(S+D_{\varphi,t}>c\mid a)$.

*For $a\ge0$* the variable $D_{\varphi,t}$ is nondecreasing in $a$ at each $v$, so $M$ increases.

*For $a=-\alpha<0$*, fix $S$ and put $q=\sqrt{c-S}$ when $S<c$. With $v=-w<0$, $D=(ws-\alpha k)^2$. With $v>0$, $D=v^2+\alpha^2$ if $vk\ge\alpha s$ and $(\alpha k+vs)^2$ otherwise. So with $\bar\Phi=1-\Phi$,
$$P(D>q^2\mid a=-\alpha)=\begin{cases}\bar\Phi(\sqrt{q^2-\alpha^2})+\bar\Phi((q+\alpha k)/s),&\alpha\le qk,\\
\bar\Phi((q-\alpha k)/s)+\bar\Phi((q+\alpha k)/s),&\alpha>qk.\end{cases}$$
Up to the factor $(2\pi)^{-1/2}$ its derivative in $\alpha$ is $J^+-J^-$ with
$$J^-=\frac ks e^{-(q+\alpha k)^2/2s^2},\qquad J^+=\begin{cases}\dfrac{\alpha}{\sqrt{q^2-\alpha^2}}e^{-(q^2-\alpha^2)/2},&\alpha<qk,\\[2mm]\dfrac ks e^{-(q-\alpha k)^2/2s^2},&\alpha>qk.\end{cases}$$
Multiply by $e^{\alpha^2k^2/2s^2}$. Then $J^-$ becomes $\frac ks e^{-q^2/2s^2-q\alpha k/s^2}$, decreasing in $\alpha$. And $J^+$ becomes nondecreasing: on the first piece both factors grow, on the second it is
$\frac ks e^{-q^2/2s^2+q\alpha k/s^2}$, and the pieces agree at $\alpha=qk$. The multiplier does not depend on $q$, so averaging over $S$ keeps both properties. Hence the weighted derivative of $M(-\alpha)$ is nondecreasing, and $M(-\alpha)$
decreases first (possibly not at all) and then increases.

Altogether $M$ is continuous, decreasing up to some $a_0\le0$ and increasing after it. With $\phi$ the normal density,
$$\partial_t\!\int\!\phi(a-t)M(a)\,da=\int\phi(a-t)\,dM(a)=\sqrt{2\pi}\,\phi(t-a_0)\int\phi(a-a_0)e^{(a-a_0)(t-a_0)}\,dM(a).$$
The last integral is nondecreasing in $t$: the exponential falls where $dM\le0$ and rises where $dM\ge0$. So the probability falls and then rises in $t$, and its supremum is at $t=0$ or in the limit $t\to\infty$. In that limit
$D\to v^2$ and $S+D\sim\chi^2_{N-1}$, which is the value at $\varphi=\pi/2$ for every $t$. So $t=0$ remains. The case $\varphi=0$, $t>0$ is the limit $\varphi\downarrow0$ at fixed $t$.

### Step 2: the angle

At $t=0$ the planar point has a uniform angle and $|G|^2/2$ is unit exponential. Write $D=|G|^2h$, with $h$ depending on the angle. Given $S<c$ and $\gamma=(c-S)/2$, the probability of $D>c-S$ is the average of $e^{-\gamma/h}$. Going round the circle from the ray,
$h$ is $\sin^2$ of the angle to the ray, then $1$, then the squared cosine of the angle to the edge, and finally $\sin\varphi\sin(2y+\varphi)$ at angle $y$ below the edge. Subtract the value at $\varphi=0$:
$$2\pi\{P(D_{\varphi,0}>2\gamma)-P(D_{0,0}>2\gamma)\}=2\int_0^\varphi e^{-\gamma/\sin^2x}dx+\int_\varphi^{\pi/2}e^{-\gamma/(\sin\varphi\sin x)}dx-\varphi e^{-\gamma}.$$
At $\varphi=0$, $D=(v^+)^2+(a^-)^2$, so $S+D_{0,0}$ has tail $\kappa_N$. Average over $S$ on $\{S<c\}$; on $\{S\ge c\}$ the two probabilities agree. With
$$r(\lambda)=\frac{E[e^{-\lambda(c-S)/2};S<c]}{E[e^{-(c-S)/2};S<c]},\qquad\lambda\ge1,$$
the difference $P(S+D_{\varphi,0}>c)-\kappa_N(c)$ is a positive multiple of
$$F(\varphi)=2\int_0^\varphi r\Bigl(\frac1{\sin^2x}\Bigr)dx+\int_\varphi^{\pi/2}r\Bigl(\frac1{\sin\varphi\sin x}\Bigr)dx-\varphi.$$

**If $r(\lambda)\le1/\lambda$ for all $\lambda\ge1$, then $F\le0$.** Indeed, replacing $r(\lambda)$ by $1/\lambda$ gives
$$2\int_0^\varphi\sin^2x\,dx+\sin\varphi\int_\varphi^{\pi/2}\sin x\,dx-\varphi=(\varphi-\sin\varphi\cos\varphi)+\sin\varphi\cos\varphi-\varphi=0.$$

**Lemma C.** If $c\ge N$, then $r(\lambda)\le1/\lambda$ for $\lambda\ge1$.

*Proof.* Inserting the density of $S$ shows that $r(\lambda)=E e^{-(\lambda-1)X}$ with $X=\frac c2B$. Here $B\sim\operatorname{Beta}(1,\frac{N-2}2)$, and $B=1$ for $N=2$. The mean is $\mu=EX=c/N\ge1$, and the survival function
$\bar F(x)=(1-2x/c)^{(N-2)/2}$ on $[0,c/2]$ is log-concave. It starts at $1$ and has the same integral as $e^{-x/\mu}$, so it is first above and then below that function, crossing once. Therefore
$\int_0^\infty e^{-tx}\{\bar F(x)-e^{-x/\mu}\}dx\ge0$ for $t\ge0$, and
$$Ee^{-tX}=1-t\int_0^\infty e^{-tx}\bar F(x)\,dx\le\frac1{1+t\mu}\le\frac1{1+t}.$$
Put $t=\lambda-1$. $\square$

This proves Proposition B and the bound in Theorem A.

### Sharpness

Let $d\ge m+k$. Fix a unit vector $w\in L^\perp$ and independent $u_1,\dots,u_m$ in an $m$-dimensional subspace of $L$. Let $\nu_i$ be the normalized $w+\varepsilon u_i$ and $\delta_i=0$. As $\varepsilon\to0$, $C$ converges to $\{w\cdot h\ge0\}$ while
$C_0$ stays the cone $K=\{u_i\cdot h\ge0\}$. Distances to converging closed sets converge. Now let $K$ narrow to a ray, which simplicial cones can do. The limit of $D$ is the sum of $k-1$ squared normals from $L^\perp$, $(Z_1^+)^2$ from $w$, $m-1$ squared
normals across the ray and $(Z_2^+)^2$ along it. Its tail is $\kappa_{m+k}$. $\square$

## Bounds in terms of the dimension

- For any closed $C$, $D\le|G|^2$, so the $\chi^2_d$ cutoff always works. It beats $\kappa_{m+k}$ when $d<m+k$.
- A wedge in the plane with angle near $\pi$ and the null at its apex gives $\tfrac12\chi^2_1+\tfrac12\chi^2_2$, and size $9.8\%$ for the cutoff $3.84$. The same construction in $d$ coordinates gives
  $\tfrac12\chi^2_{d-1}+\tfrac12\chi^2_d$ for scalar interest.

**Proposition D.** Let $C\subsetneq\mathbb R^d$ be closed and convex, $d\ge2$, and $0\in C_0=C\cap L$. Write $\beta_d(c)=\tfrac12P(\chi^2_{d-1}>c)+\tfrac12P(\chi^2_d>c)$. Then $P(D>c)\le\beta_d(c)$

1. for every $c$, if the truth $0$ is on the boundary of $C$, and
2. for $c\ge d$, if $C_0$ is unbounded.

*Proof.* (1) A supporting half-space $H\supseteq C$ has $0$ on its edge. Since $0\in C_0$, $D\le|G|^2-\operatorname{dist}(G,H)^2$, which has tail $\beta_d$.
(2) Let $r$ be a recession direction of $C_0$ and go from $0$ along $-r$. If the whole line stays in $C_0$, then $D\le\chi^2_{d-1}$. Otherwise we leave $C_0$, and hence $C$, at a point $p\in\partial C$. The ray from $p$ through $0$ lies in
$C_0$, and a supporting half-space at $p$ contains $C$. Proposition B with $N=d$ gives $P(D>c)\le\kappa_d(c)\le\beta_d(c)$. $\square$

At 95 percent the cutoffs are $5.14$, $7.05$ and $8.76$ for $d=2,3,4$, against $5.99$, $7.81$ and $9.49$ from $\chi^2_d$. They also beat $\kappa_{m+1}$ when $m\ge d$. By the wedge, the bound is sharp for scalar interest.
**Open:** the truth inside $C$ and $C_0$ bounded ([#181](https://github.com/JonasMoss/univariateML/issues/181)). The half-space argument and the bound in (1) are those of Perlman ([1969](https://doi.org/10.1214/aoms/1177697723), Theorem 6.2) for a point null.

## Using it

The constant is the price of knowing only the number of faces. With more information the cutoff can be smaller:

- the information matrix at the corner fixes the angles between the faces and the null, which can be estimated,
- if Theorem 1 of [the criterion](criterion.md#case-1-no-correction) applies there, no correction is needed, and
- the distances to the faces cannot be estimated consistently. They can only be bounded, as Cavaliere et al. ([2025](https://arxiv.org/abs/2507.19603)) do.

In 80 random configurations for each of $m=2,3$, including nearly parallel faces, no simulated size at the cutoff above exceeded $5\%$ by more than the simulation error.
