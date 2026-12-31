# Finite-sample inference on the FKML square

[Issue #114](https://github.com/JonasMoss/univariateML/issues/114) ·
[Standalone base R code](inference.R) · [Pointwise theory](asymptotics.md)

Use independent observations from a continuous FKML law with arbitrary
location, positive scale and shapes in $[-1,1]^2$. Both procedures work
at every sample size $n\ge3$, including at the uniform corner, and allow
the true parameters to change with $n$. They need no fit, information
matrix, endpoint classification or likelihood optimization. The guarantees
assume exact arithmetic and ideal independent simulation. The implementation
uses ordinary R doubles. Rounded data, ties, dependence and misspecification
are outside the guarantees.

~~~r
source("dev/research/fkml/inference.R")
set.seed(114)
x <- rlogis(500)
fkml_shape_test(x, 0, 0)           # logistic, unknown location and scale
band <- fkml_band(x, level=.95)
fkml_slice(band, 0, 0)            # profiled scale interval
fkml_slice(band, 0, 0, 1, 0)      # full parameter membership
region <- fkml_region(band)
region$bounds                     # simultaneous outer intervals
region$reject.symmetry            # excludes the whole diagonal?
~~~

Choose the test in advance. Using either rejection from two 5% tests
on the same null can exceed 5%.

## Testing a specified shape pair

For the null $(a,b)=(a_0,b_0)$ use `fkml_shape_test`. Select symmetric
ranks including the extremes using only $n$. For each sample take the
logarithms of consecutive selected spacings, then apply orthonormal
Helmert contrasts. Translation cancels in spacings and scale adds a
constant removed by the contrasts. Thus this vector has a fully known
null law even with both physical parameters unknown.

Generate $B$ independent null vectors at unit scale and zero location.
For ranks $i_1<\cdots<i_k$, the successive uniform gaps including both
ends have a Dirichlet law with parameters $i_1,i_2-i_1,\ldots,n+1-i_k$.
Independent gamma draws with these shapes give the required cumulative
fractions after normalization. Apply the FKML quantile. This costs
$O(Bk)$ random draws even for large $n$.

Compute the mean and covariance of **all** $B+1$ vectors including the
observation. Score each by its squared Mahalanobis distance from that
mean. The covariance describes log contrasts, not MLE uncertainty.
Positive continuous spacing densities give a full-dimensional contrast
law and an invertible pooled covariance almost surely for the allowed
$B\ge39$. Pooling is permutation equivariant. Exchangeability therefore
makes the proportion of scores at least the observed score a valid
p-value. The size at level $\alpha$ is at most
$\lfloor (B+1)\alpha\rfloor/(B+1)$, with equality without ties.
The guarantee averages over the simulation randomness. Use a fixed
simulation budget independent of the data.

Inverting over all pairs gives a confidence set. A finite grid tests
only its listed pairs. Common random numbers across the grid preserve
the individual tests. A grid with no retained diagonal point cannot
by itself reject symmetry.

## A continuous confidence region

For $m=\min(n,25)$ predetermined ranks including the extremes, form
equal-tailed beta intervals at tail probability $\alpha/(2m)$ with
parameters $(i,n+1-i)$. Under the true law the transformed order
statistics have exactly these beta marginals. The union bound gives
simultaneous coverage at least $1-\alpha$ without independence.
For any proposed shape pair let $L_i,U_i$ be the standardized FKML
quantiles of these two probabilities. Retain the four parameters if

$$
\max_i(x_i-\sigma U_i)\le\mu\le\min_i(x_i-\sigma L_i).
$$

Here $x_i$ denotes the selected ordered observation. Pairing every lower
location bound with every upper bound shows that feasible scales are
exactly the positive scales between

$$
s_- = \max_{j>i}\frac{x_j-x_i}{U_j-L_i},\qquad
s_+ = \min_{j>i:L_j>U_i}\frac{x_j-x_i}{L_j-U_i}.
$$

The empty minimum is infinite. A reversed interval means rejection.
This gives `fkml_slice` for arbitrary real shape pairs in the square.

Every positive quantile difference is an integral of
$p^{a-1}+(1-p)^{b-1}$ between fixed probabilities. It decreases in
each shape, so both scale bounds increase. For a closed rectangle with
lower and upper vertices $v,w$, discard it if $s_-(v)>s_+(w)$.
Otherwise keep it with scale interval $[s_-(v),s_+(w)]$. This covers
every feasible point between grid vertices. Increasing `divisions`
refines this outer approximation. Joint coverage carries over to all
projections simultaneously. If no retained cell touches the diagonal,
reject the composite null $a=b$ at level $\alpha$.
An empty region rejects the entire fitted family and returns missing bounds.

For location, the standardized quantile increases in $a$ and decreases
in $b$ by the integral formula for each power. Bound it at opposite
corners and combine with the cell scale interval in the location
inequalities. For the median replace each quantile by its increment
from the median, using monotonicity of signed increments. For IQR
multiply the positive interquartile increment interval by the scale
interval. Taking hulls across cells yields the reported intervals.
Small samples can leave scale unbounded. Finite precision can affect
decisions near equality. These are statistical bounds without directed
rounding certification.

## Reproduction and evidence

From the repository root with Rcpp installed, run

~~~sh
export OPENBLAS_NUM_THREADS=1 OMP_NUM_THREADS=1
Rscript dev/research/fkml/inference_test.R
Rscript dev/research/fkml/inference_stress.R
Rscript dev/research/fkml/inference_demo.R /tmp/fkml-inference.png
~~~

The [checks](inference_test.R) compare against the C++ CDF and quantile,
check affine invariance and reflection, and verify containment of feasible
off-grid parameters. The [simulation](inference_stress.R) uses 400 samples
of size 80 at each of 29 pairs, including all corners and points near the
critical and contact lines. At nominal 5% the rank test with 199 draws
rejected 581/11600 true pairs (5.01%, range 15–28 per 400). The full
band rejected 290/11600 true quadruples and its shape projection rejected
only 5/11600 true pairs. The projection can be very conservative.
The simulation checks calibration at selected truths. The uniform
coverage argument comes from the probability laws above.

In the [example](inference_demo.R) with 300 draws from $(-0.7,0.8)$,
the 95% outer projections are $[-1,-0.359375]$ and $[0.203125,1]$.
They exclude symmetry. With 999 simulations the generating pair gives
$p=0.295$ and the logistic and uniform pairs each give $p=0.001$.
The fitted candidate is uncertified and appears only as a reference.
