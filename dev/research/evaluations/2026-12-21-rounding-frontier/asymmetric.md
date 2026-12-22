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
rational holds supplied directly. Connecting held input words, generating
witnesses and adding native or portable fit routes remain open.
