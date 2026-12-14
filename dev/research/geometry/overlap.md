# Why 95 percent suffices for the modulus converse

[Modulus theorem](modulus.md#an-exact-criterion-for-honest-diameter-rates) ·
[Exact arithmetic](check_overlap.py) · [Proof audit](transfer-audit.md) · 14 December 2026

A 95 percent honest procedure has two error allowances of 0.05
when comparing two truths. To force it to include both targets
with positive probability, the two product laws must overlap by
more than 0.10. The usual affinity inequality at $nH^2=1$ only
guarantees $1-\sqrt{1-e^{-2}}\approx0.0701$ in the limit.

**Lemma.** For arbitrary pairs of laws $P,Q$ varying with $n$,
if $nH^2(P,Q)\le1+o(1)$ then
$$
 \liminf_n\big(1-\mathrm{TV}(P^{\otimes n},Q^{\otimes n})\big)
 \ \ge\ \frac{0.2775}{e}>\frac{111}{1088}>0.102.                \tag{1}
$$
Here $H^2=1-\rho$ with affinity $\rho=\int\sqrt{pq}$ and TV is
the supremum over events. The number is a sufficient bound.
Its optimality is open here.

**Consequence.** There is a fixed $t>1$ such that for all large
$n$ and all pairs with $H(P,Q)\le t/\sqrt n$, overlap is at
least $0.102$. Otherwise take $t_j\downarrow1$ and counterexamples
at increasing sample sizes, contradicting (1) along this sequence.
For uniformly asymptotically honest 95 percent sets the chance
under $P$ of including both target values is then at least
$0.002-o(1)$, by comparing coverage at $Q$ and taking a union
bound. This gives the strictly larger radius required in the
[necessity proof](modulus.md#an-exact-criterion-for-honest-diameter-rates).
No smoothness or common support assumption is used.

## The iid calculation

Use densities relative to $P+Q$. Eventually $\rho>0$. Under the
probability law $R$ of density $\sqrt{pq}/\rho$ let
$X=\tfrac12\log(q/p)$ and take $S$ to be the sum of $n$ independent
copies. Integrating the minimum of the product densities gives
$$
 1-\mathrm{TV}(P^{\otimes n},Q^{\otimes n})
   =\rho^n E[\exp(-|S|)].
$$
On the common support define a measure on the line by weighting
the law of $X$ under $R$ by $\cosh x-1$. Complete it to a measure
$\nu$ on the extended line by adding masses
$Q\{p=0\}/(2\rho)$ at $+\infty$ and $P\{q=0\}/(2\rho)$ at
$-\infty$. Its total mass is $1/\rho-1$. Put
$$
 (A,B,C,V)(x)=
 \frac{(1-\cos x,\ \sinh x-\sin x,\ \sinh x-x,\ x^2)}{\cosh x-1}.
$$
Use the continuous values $(1,0,0,2)$ at zero and
$(0,\pm1,\pm1,0)$ at the two infinities. Since
$E_R\sinh X=(P\{q=0\}-Q\{p=0\})/(2\rho)$, the added masses give
$$
 E_R e^{iX}=1-\int(A+iB)d\nu,\qquad
 E_R X=-\int C\,d\nu,\qquad E_R X^2=\int V\,d\nu .
$$
These moments exist by the finite exponential moments at $\pm1$.

Take any subsequence and pass further until the four integrals
multiplied by $n$ converge to $(a,b,c,v)$. This is possible by
boundedness and $n\nu([-\infty,\infty])\le1+o(1)$. The vector
lies in the compact convex hull of the displayed curve and zero.
Independence now gives
$$
 E\cos S\longrightarrow e^{-a}\cos b,\qquad
 E S^2\longrightarrow v+c^2 .
$$
The inequalities proved below are
$$
 V+C^2\le2,\qquad |B|\le1.5,\qquad e^{-A}\cos B\ge0.31,\qquad
 e^{-|s|}\ge0.23-0.015s^2+0.25\cos s.                            \tag{2}
$$
The first three pass to the convex hull by convexity of the
square and concavity of $(a,b)\mapsto-a+\log\cos b$ on the
indicated strip. The last one yields
$\liminf E e^{-|S|}\ge0.23-0.030+0.25(0.31)=0.2775$ on this
subsequence. Since $\liminf\rho^n\ge e^{-1}$ and the subsequence
was arbitrary, (1) follows.

## Certificates for the scalar bounds

For the first inequality multiply $2-V-C^2$ by $(\cosh x-1)^2$.
The result is
$\cosh^2 x-4\cosh x+3-x^2\cosh x+2x\sinh x$.
Its constant term vanishes and its coefficient of $x^{2k}$ times
$(2k)!$ for $k\ge1$ is
$2^{2k-1}-4-2k(2k-1)+4k$. This vanishes for $k=1,2$ and is
positive and increasing thereafter by taking consecutive differences.

For $|x|\ge4$, $\cosh x-1>25$, so $A\le2/25$ and
$|B|\le1+2/25$. Use $e^{-A}\ge1-A$ and $\cos B\ge1-B^2/2$.
For $t=x^2\in[0,16]$ define
$$
 D=\sum_{i=0}^4\frac{t^i}{(2i+2)!},\quad
 N=\sum_{i=0}^4\frac{(-t)^i}{(2i+2)!},\quad
 U=t(1/3+t^2/2520+t^4/19000000)^2 .
$$
Then $0\le A\le N/D\le1$ by Taylor bounds on cosine and cosh.
Also $B^2\le U/D^2$ by the positive series for
$(\sinh x-\sin x)/x^3$. From the $x^8$ term onward the ratio is
at most $256/(12\cdot13\cdot14\cdot15)$. For
$h(y)=1-y/2+y^2/24-y^3/720$, $h$ decreases on $[0,\infty)$,
$\cos B\ge h(B^2)$ and $e^A\le1+A+0.72A^2$ by $e<2.72$.
The polynomial
$$
 D^6\big[h(U/D^2)-0.31(1+N/D+0.72(N/D)^2)\big]
$$
has all degree 27 Bernstein coefficients on $[0,16]$ greater
than $0.0017$. Thus $h(B^2)\ge0.31e^A$, which also forces
$|B|<1.5$ since $h(1.5^2)<0.31$.

Finally take $s\ge0$ by symmetry. Above six the right side of
the last inequality in (2) is negative. On $[0,6]$ use the
Taylor lower bound through degree 21 for $e^{-s}$ and upper
bound through degree 20 for $\cos s$. The resulting polynomial
for the lower bound on the difference has all degree 21 Bernstein
coefficients greater than $0.0006$ on each of 16 equal subintervals.
The cosine bounds follow by repeatedly integrating alternating
bounds starting from $\cos s\le1$ and using the values at zero.

The [rational certificate](check_overlap.py) computes both finite
coefficient checks using fractions. After changing an interval
to $[0,1]$, for power coefficients $p_i$ and degree $m$ the
Bernstein coefficient at $k$ is
$\sum_{i\le k}p_i\binom{k}{i}/\binom{m}{i}$ by the binomial
theorem. The Bernstein basis is nonnegative and sums to one.
These calculations certify polynomial inequalities on whole
intervals.
