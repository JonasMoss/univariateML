# Joint discretized gamma rounding

[Issue 90](https://github.com/JonasMoss/univariateML/issues/90) ·
[Arb verifier](dgamma_joint.py) · [Tests](check_dgamma_joint.py) ·
[Replay records](dgamma_joint.jsonl)

The research verifier accepts a nonempty sequence of nonnegative signed
64-bit Python integers. Both latent shape $a$ and rate $b$ are free.
A constant sample has a point mass limit. Adjacent counts have a shifted
Bernoulli limit. Both suprema are unattained. For range at least two the
[computer-assisted uniqueness proof](../../research/evaluations/2026-12-13-dgamma-uniqueness.md)
gives exactly one stationary point, the global maximum. Replay relies on
that theorem and trusts python-flint interval arithmetic. These records
have no Lean checker.

## Endpoint enclosures

For each occupied cell $[x,x+1)$ difference the endpoint CDFs. At zero
the CDF and all parameter derivatives vanish. At a positive endpoint
$k$ put $z=bk$. The regularized lower incomplete gamma function satisfies

$$
F=H\sum_{j\ge0} t_j,\qquad H=\frac{z^a e^{-z}}{\Gamma(a+1)},
\qquad t_0=1,\quad t_j=\frac{z t_{j-1}}{a+j}.
$$

Differentiate the recurrence twice in shape. The series converges locally
uniformly with both derivatives, since $|t_j'|\le j t_j$ and
$|t_j''|\le 2j^2 t_j$ by logarithmic differentiation and $a>0$.
Once $2z<a+j+1$ on the whole box, $t_{j+n}\le t_j2^{-n}$ for $n\ge1$.
Summing those bounds gives errors at most
$t_j$, $(j+2)t_j$ and $2(j^2+4j+6)t_j$ respectively for truncation
after term $j$. The verifier adds all three errors before multiplying
by $H$. With $u=\log z-\psi(a+1)$ the other needed derivatives are

$$
H_a=Hu,\quad H_{aa}=H(u^2-\zeta(2,a+1)),\quad
bF_b=aH,\quad abF_{ab}=aH(1+au),\quad b^2F_{bb}=aH(a-1-z).
$$

## From a dyadic point to two words

At a dyadic proposal $(a,b)$ use the affine chart $(a(1+s),b(1+t))$.
Differentiate the weighted sum of log cell probabilities in this chart
to obtain score $g$ and negative Hessian $J$. On a box the code divides
out the varying relative factors to recover derivatives in the fixed chart.
For a dyadic approximate inverse $C$ with verified positive determinant,
the mean value theorem encloses the map $v\mapsto v+Cg(v)$ on a square
$B$ about zero by

$$
Cg(0)+(I-CJ(B))B .
$$

Strict containment in $B$ gives a fixed point by Brouwer, hence the
unique score zero. The image bounds that point and must put both
coefficients strictly inside the proposed nearest-even binary64 cells.
Replay recomputes the inclusion and rounding tests directly from the
stored point. Difficult ties, failed proposals and exhausted budgets
return `inconclusive`. The 2048-term limit in particular excludes very
large shapes such as those needed for $[2^{62},2^{62}+2]$.

## Reproduction

From this directory run

```sh
python3 -m unittest check_dgamma_joint
python3 check_dgamma_joint.py
```

The five tests check ten recorded examples, compare both words against
independently differentiated 256-bit mpmath interval masses for five
samples, reject altered proposals and words, and exercise deferral.
The seeded 90-sample campaign replayed 83 certified pairs and six
unattained samples. The pair `[4583239879038509619, 4598342915216769006]` was inconclusive.
