# A finite cover of global FKML shape maximizers

[Issue #114](https://github.com/JonasMoss/univariateML/issues/114).
[Run the exact calculation](shape_cover.py) from the repository root
with `python3 dev/research/fkml/shape_cover.py`.
It covers the entire fitted square, allowing arbitrary location and
positive scale. A retained cell may be empty of maximizers. No
coefficient or uniqueness claim follows from retention.

## Turning a likelihood witness into rank bounds

Let $x_0<\cdots<x_m$ be distinct, $m\ge2$, and let $W=x_m-x_0$.
A global maximum exists by [strict sub-half attainment](subsets.md).
Suppose a feasible fit has likelihood at least $L_0>0$. For every fit
matching or improving on it, put $p_i=F(x_i)$ and $f_i=f(x_i)$.
By the [chord inequality](global_uniform.md) on each adjacent pair and
on the two extremes,

$$
\prod_{i=1}^m m(p_i-p_{i-1})
\ge m^m \prod_i (x_i-x_{i-1})\,
\frac{\prod_{j=0}^m f_j}{\sqrt{f_0 f_m}}
\ge m^m W L_0\prod_{i=1}^m (x_i-x_{i-1})=:B.
$$

Compare the mass vector of the $m$ spacings and the two empty tails
with a reference assigning $1/m$ to each spacing and zero to each tail.
The KL divergence **from the reference to the fit** is at most
$-\log(B)/m$. If $B(1+2\delta^2)^m\ge1$, this is at most
$\log(1+2\delta^2)\le2\delta^2$. Pinsker's inequality in natural logs
then gives $|p_i-i/m|\le\delta$ simultaneously, by taking prefix events.
This is deterministic and uses no sampling approximation.

## From ranks to shapes

Choose interior indices with their probability bands strictly inside
$(0,1)$. For any two with disjoint bands, the common reciprocal scale
must equal

$$
\frac{1}{\sigma}=
\frac{I_a(p_i,p_j)+I_b(1-p_j,1-p_i)}{x_j-x_i},
\qquad I_a(l,r)=\int_l^r t^{a-1}\,dt .
$$

The integral decreases with its exponent parameter. For each closed
shape rectangle take the inner band endpoints and largest shapes for
a lower bound, and the outer endpoints and smallest shapes for an upper
bound. Drop a rectangle only if the resulting intervals for reciprocal
scale have empty intersection. Thus every global maximizer stays in
the union, including any maximizers on cell boundaries.

## Exact computation and examples

The code uses distinct sorted integer ticks in units $1/S$, $S=2^{36}$.
Density lower bounds in the same units use integer square roots. The
first benchmark has $(\mu,\sigma,a,b)=(0,1,1/2,1/2)$ and density
$(4-x^2)/(4\sqrt{8-x^2})$ for $|x|<2$. The second uses $(0,1,1,1/2)$
and density $1-1/\sqrt{3-x}$ for $-1\le x<2$. Both follow by
differentiating the inverse quantile. Every positive multiplication in
the rank test rounds down in fixed point with 80 fractional bits.
Failure returns no cover. For shapes $i/32$, repeated integer square
roots enclose $t^{1/32}$, then rational powers bound the primitive
$32t^{i/32}/i$ monotonically even for negative $i$. At zero the two
neighboring exponents bracket the integral without evaluating a log.

The two samples are dyadic approximations of the respective benchmark
quantiles at $i/16384$ for $i=1,\ldots,16383$. The inputs are defined
by the integer formulas in the script. In both examples use
$\delta=7/512$, eleven anchors, and 4096 closed cells.

| Benchmark | Retained cells | All maximizing $a$ | All maximizing $b$ |
|---|---:|---:|---:|
| Symmetric half shapes | 144 | [7/32, 25/32] | [7/32, 25/32] |
| Left contact | 96 | [20/32, 1] | [7/32, 21/32] |

The first calculation proves every maximum is interior. The subsequent
[stationary-point exclusion](exclusion.md) proves uniqueness for that sample. The second
excludes three edges and all corners. The [contact proof](edge.md)
then excludes the interior and isolates a unique maximum on $a=1$. These are separate research checks.
The C++ fitter does not upgrade a fit status on the basis of the cover.
