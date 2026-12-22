# Public shape and scale from an asymmetric logistic rectangle

[Lean proof](../../../lean/UnivariateML/Family/AsymmetricLogisticPublic.lean) ·
[Executable checks](../../../validation/rounding/AsymmetricPublicChecks.lean) ·
[Rectangle checker](../../../lean/UnivariateML/Family/AsymmetricLogisticCheck.lean)

The free coefficients are **shape2 and scale**, in that order.
Write them as $k,s>0$. The table gives the two fixed shapes of
the transformed loss and the fixed threshold $m$. Each row uses
the corresponding dossier's interior log density.

| Model | $A$ | $B$ | $m$ |
|---|---|---|---|
| [GB2](../../../../univariateML-cpp/include/cppunivariate/distributions/gb2/README.md) | shape1 | shape3 | 0 |
| [F-Pareto](../../../../univariateML-cpp/include/cppunivariate/distributions/fpareto/README.md) | shape1 | shape3 | min |
| [Burr](../../../../univariateML-cpp/include/cppunivariate/distributions/burr/README.md) | shape1 | 1 | 0 |
| [Pareto IV](../../../../univariateML-cpp/include/cppunivariate/distributions/pareto4/README.md) | shape1 | 1 | min |
| [Inverse Burr](../../../../univariateML-cpp/include/cppunivariate/distributions/invburr/README.md) | 1 | shape1 | 0 |

For $y=x-m>0$ put $t=k(\log y-\log s)$. Each log density equals

$$
\log k-[(A+B)\log(1+e^t)-Bt]+C-\log y.
$$

Here $C$ is the negative log beta function for GB2 and F-Pareto
and the log of shape1 for the other models. For inverse Burr,
$\log(1+e^{-t})=\log(1+e^t)-t$ gives the reversed shapes.
The last two terms are independent of $k,s$. Thus location and
spread on the log data are $\log s,1/k$. The inverse change of
coordinates recovers both free coefficients of the unique maximizer
when the observations are nonconstant and both held shapes are positive.

`Public.certified` starts with binary64 observations and rational holds.
It checks exact excesses and their logarithm boxes, verifies the four
faces and encloses the exponential of the log-scale interval. Acceptance
proves nearest-even rounding of both coordinates of the same unique
public maximum. The executable examples use observations 1/2 and 2, or
3/2 and 3 with minimum 1. Shape1 is 2 and shape3, where present, is 1.
They also test changed holds and one-ulp changes to both words.

The checker requires strictly positive excesses. Endpoint observations
and constant samples need separate classifications. The proof assumes
rational holds supplied directly. U1 decodes those from the fixed words.

## Producing a rectangle

The [C++ proposal](../../../validation/rounding/certificates/asymmetric.hpp)
uses the log excesses centered at their midrange and divided by their
half-range. With these normalized observations $w_i$, write
$t_i=a+bw_i$ for intercept $a$ and positive slope $b$.
Set $p_i=(A e^{t_i}-B)/(1+e^{t_i})$ and $d_i=(A+B)e^{t_i}/(1+e^{t_i})^2$.
The negative log likelihood has gradient
$(\sum p_i,\sum w_i p_i-n/b)$ and Hessian

$$
\sum_i d_i
\begin{pmatrix}1&w_i\\w_i&w_i^2\end{pmatrix}
+\begin{pmatrix}0&0\\0&n/b^2\end{pmatrix}.
$$

Damped Newton steps keep $b$ positive and limit each change in $t_i$.
The producer converts the result to location $c=\log s$ and precision
$k$. To choose half-widths $\delta_c,\delta_k$ it uses the first-order
interval constraints

$$
\frac{\sum |t_i|d_i}{\sum d_i} <
\frac{k^2\delta_c}{\delta_k} <
\frac{n+\sum t_i^2d_i}{\sum (|p_i|+|t_i|d_i)}.
$$

The left inequality reserves room for precision uncertainty on the
vertical faces. The right reserves room for location uncertainty in
both factors of the spread score on the horizontal faces. This width
rule guides the search only. The producer checks the four actual score
signs with rational interval arithmetic. Lean independently verifies
the logarithms, exponentials, score bounds and both rounding cells.

### Pairing log boxes

For $A=B$ and equal counts at two levels, the width inequalities above
meet at a single ratio. Independent interval evaluation loses the shared
precision on the two vertical faces. We can remove the lower bound on
the width ratio by proving both location signs for every $k>0$.

Sort log boxes by lower endpoint and pair the list with its reverse.
For each pair require the entire sum interval to lie in $[2c_L,2c_U]$.
Then $k(z_i-c_L)\ge -k(z_j-c_L)$ for the true log excesses.
Since $\psi_{A,A}$ is odd and increasing, the two responses sum to
a nonnegative value. The upper face gives the reverse inequality.
Summing counts the score twice because both lists are permutations.
This argument allows repeats and odd sample sizes. It needs no exact
log equality. Lean's `paired_signs` proves these bounds. The producer
uses half the upper width ratio and still checks both spread signs.

For equal counts at $s/2$ and $2s$, the scale is $s$ and the spread
equation reduces to $At\tanh(t/2)=1$ with $t=k\log 2$. The
[regression cases](../../../validation/rounding/certificates/check_six.py)
use 90-digit decimal bisection on $[0,4]$ for $A=1,2$ as an independent
word check. Lean verifies the actual certificates.

The producer can defer even with a unique maximum. Limits include 96 Newton iterations, the
fixed decimal grid and the bound of 16 on the magnitudes of log excesses,
standardized arguments and center endpoints. See the [wire format](../../../validation/rounding/certificates/FORMAT.md)
for encoding and the [replay instructions](../../../validation/rounding/certificates/README.md)
for verification. This research producer leaves installed fitters unchanged.
