# GB2 near the lognormal law

Part of [Uniform Wilks sets](README.md).

**Status.** The algebra is proved. That the limit experiment in [(R)](criterion.md#setup) holds along drifting truths is assumed, not proved: GB2 is not concave in these coordinates, so localization needs its own argument.
The simulation supports the limits.

This is a second example of the uniform corner in the [truncated normal](truncated-normal.md). [Simulation](check_gb2.py).

**Coordinates.** Take logs and standardize at the mode. Write $\pi=p/(p+q)$ for the two shapes $p$ (`shape3`) and $q$ (`shape1`), $h=1/\{(p+q)\pi(1-\pi)\}$ and $s=(1-2\pi)\sqrt h$. The third and fourth derivatives of the log density at the mode are $-s$ and $h/2-3s^2/2$. The model is $h\ge s^2$:
the curve $h=s^2$ is the two gamma edges and $h=0$ is the lognormal. At the scale $n^{-1/2}$ this is the half-plane $h\ge0$ with $s$ free, so one flat face.
The efficient estimates of $s$ and $h$ are uncorrelated there, with variances $6/n$ and $96/n$.

**Scale.** Suppose $\log(\text{scale})$ is $\delta$ SDs above the mode. Then $s=\sqrt h\tanh(\delta\sqrt h/2)\approx\delta h/2$. All values of the scale are rays that meet at the lognormal, and the correlation with the face is
$$\rho=\frac{2\delta}{\sqrt{1+4\delta^2}}.$$
This gives $0,\ .89,\ .97,\ .99$ for $\delta=0,1,2,3$, and the one-face worst case $4.23$ is approached as $\delta\to\infty$.

**A shape.** For $q$ of order $n$ the null is, locally, the part of the face with $s\ge-1/\sqrt q$. At its end point the limit is
$\tfrac14\chi^2_0+\tfrac12\chi^2_1+\tfrac14\chi^2_2$, the same worst case: $3.84$ has size $6.2\%$.

**Simulation.** Every truth is a proper GB2 member. 8000 replications per cell, standard error about $0.25$ points.

| Null | Truth | $n=10^3$ | $n=10^5$ | $n=10^7$ | Limit |
|---|---|---:|---:|---:|---:|
| scale, $\delta=1$ | $\sqrt n\,h=.01$ | 4.5% | 4.9% | 5.4% | 5.2% |
| scale, $\delta=3$ | $\sqrt n\,h=.01$ | 4.9% | 5.2% | 5.9% | 5.7% |
| scale, $\delta=3$ | $\sqrt n\,h=.5$ | 3.4% | 4.2% | 4.0% | 4.2% |
| shape $q=n$ | $p=20q$ | 5.1% | 5.5% | 5.8% | 5.9% |

These are sizes of $3.84$. A separate run of the last cell with 60000 replications gave $5.9\%$.

**In practice this hardly matters.** The excess appears only very close to the lognormal. With $\sqrt n\,h=.5$, only $.05$ standard errors from the face and $.31$ from the lognormal, the size for $\delta=3$ is already below $5\%$.
Convergence is slow and from below, so at $n=1000$ no cell exceeded the nominal level by more than simulation error.
