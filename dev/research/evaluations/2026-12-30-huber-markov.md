# Why both Huber limits have a three-dimensional Markov state

[Issue #88](https://github.com/JonasMoss/univariateML/issues/88) ·
[Normal limit](2026-12-14-huber-normal.md#result) ·
[Laplace limit](2026-12-14-huber-laplace.md#coordinates-and-law) ·
[Reproducible checks](2026-12-30-huber-markov.py)

Huber joins a quadratic to a line with the same slope. At the join
the discrepancy in height and slope vanishes. The first surviving
term is the **square of the distance to the join**. Both limiting
likelihoods integrate this discrepancy against Gaussian noise.

This explains the order three. As the join moves, old observations
contribute a weighted sum of squares. Translating a square requires
three numbers, the sums of squares, first powers and constants. The
new noise first enters the second derivative. The two limits differ
in how old observations lose weight. Moving a cutoff through a normal
tail translates distances. Changing the width of the smoothed Laplace
peak dilates them. Translation gives one repeated decay rate. Dilation
gives three different rates.

## Which process is stationary?

Use the likelihood limits in the two linked proofs. The gain over the
fitted normal, in the local cutoff coordinate $t$, is
$$
 H(t)=G(t)-6e^{-t},\qquad
 G(t)=\frac{1}{\sqrt 2}\int_t^\infty (x-t)^2 e^{-x/2}\,dW(x).
$$
Here the exact change in the log density, before normalization, is
$(|z|-a)_+^2/2$ at cutoff $a$. In the tail coordinate the Gaussian
intensity contributes the exponential weight.

At Laplace truth put $u=n^{1/3}\epsilon^2$. Smoothing the peak subtracts
$(u-|x|)_+^2/(2u)$ in local units, up to normalization. The limiting
gain over the fitted Laplace is
$$
 Q(u)=L(u)-u^3/40,\qquad
 L(u)=-\frac1{2u}\int_0^u(u-x)^2\,dW(x),\quad u>0,\qquad Q(0)=0.
$$
The noises in the two experiments are separate. In both displays the
deterministic drift is minus half the pointwise variance, as one can
check by squaring and integrating the kernel. The stationary processes
are the **centered noises divided by their standard deviations**, with
a logarithmic clock in the Laplace case.

## Normal tail, running the clock backwards

The normalized noise at $t$ uses the white noise to the **right** of
$t$. Set $s=-t$ and reflect white noise by $B(A)=W(-A)$ for sets of
finite Lebesgue measure. Reflection preserves lengths and disjointness,
so this is again white noise. It turns the future into the past.
With $v=-x$ and $r=s-v$,
$$
 X_N(s)=\frac{G(-s)}{\sqrt{12}\,e^{s/2}}
       =\int_{-\infty}^s g_N(s-v)\,dB(v),\qquad
 g_N(r)=\frac{r^2 e^{-r/2}}{\sqrt{24}},\quad r\ge0.
$$
These identities are changes of variables in a white-noise integral.
There is no negative variance or signed time increment. A real scalar
stationary Gaussian process has the same law on reversing time, since
its covariance is even. Using the original noise in a causal filter
does require the reflection. A derivative with respect to $t$ also
changes sign relative to one with respect to $s$.

At lag $h\ge0$, the covariance is
$$
 \int_0^\infty g_N(r)g_N(r+h)\,dr
  =\frac{e^{-h/2}}{24}\int_0^\infty r^2(r+h)^2e^{-r}\,dr
  =e^{-h/2}(1+h/2+h^2/12).
$$
This is the unit-variance Matérn $5/2$ correlation with length
$2\sqrt5$ in the [GPML convention](https://gaussianprocess.org/gpml/chapters/RW4.pdf).
Multiplying by the two original standard deviations recovers
$e^{-\max(s,t)}(12+6|s-t|+|s-t|^2)$ in the original time coordinates.

## Laplace peak, running on log width

Take $s=\log u$. The isometry for $x=e^v$ transports $dW(x)$ to
$e^{v/2}dB(v)$, since the squared multiplier is the Jacobian $e^v$.
For instance define $B(A)=\int_{\log x\in A}x^{-1/2}\,dW(x)$.
Then
$$
 X_L(s)=\frac{L(e^s)}{e^{3s/2}/\sqrt{20}}
       =\int_{-\infty}^s g_L(s-v)\,dB(v),\qquad
 g_L(r)=-\sqrt5\,e^{-r/2}(1-e^{-r})^2,\quad r\ge0 .
$$
The polynomial now acts on $e^{-r}$. Its three powers pick up rates
$1/2,3/2,5/2$ after multiplication by the white-noise factor.
Putting $z=e^{-r}$ in the covariance integral gives
$$
 \int_0^\infty g_L(r)g_L(r+h)\,dr
 =5e^{-h/2}\int_0^1 (1-z)^2(1-e^{-h}z)^2\,dz
 =\frac{10e^{-h/2}-5e^{-3h/2}+e^{-5h/2}}6 .
$$
In particular the negative middle weight is forced by the shared
driver. Treating the three exponentials as independent noises would
give the wrong covariance.

## From the filters to the Markov state

Write $\mathcal Lg(z)=\int_0^\infty e^{-zr}g(r)\,dr$. The transforms
are
$$
 \mathcal Lg_N(z)=\frac{1/\sqrt6}{(z+1/2)^3},\qquad
 \mathcal Lg_L(z)=\frac{-2\sqrt5}{(z+1/2)(z+3/2)(z+5/2)} .
$$
Let the denominator be $p(z)=z^3+a_2z^2+a_1z+a_0$ and the numerator
be $\eta$. A continuous-time autoregression of order three, CAR(3),
means $p(D)X=\eta\,\dot B$ in the distributional sense. Equivalently,
put $Y=(X,X',X'')^\top$ and write
$$
 dY=A Y\,ds+b\,dB,\qquad
 A=\begin{pmatrix}0&1&0\\0&0&1\\-a_0&-a_1&-a_2\end{pmatrix},
 \qquad b=(0,0,\eta)^\top .
$$

| Truth | $a_0$ | $a_1$ | $a_2$ | $\eta$ | White-noise intensity $\eta^2$ |
| --- | ---: | ---: | ---: | ---: | ---: |
| Normal | $1/8$ | $3/4$ | $3/2$ | $1/\sqrt6$ | $1/6$ |
| Laplace | $15/8$ | $23/4$ | $9/2$ | $-2\sqrt5$ | $20$ |

Both kernels satisfy $p(D)g=0$ on $r>0$ and have
$g(0)=g'(0)=0$, $g''(0+)=\eta$. Thus $(g,g',g'')^\top=e^{Ar}b$.
All eigenvalues have negative real parts. The stationary solution
$\int_{-\infty}^s e^{A(s-v)}b\,dB(v)$ has the required first coordinate
and continuous paths. The first two state equations give the indicated
ordinary derivatives. The third contains the Brownian increment.
Conditionally on $Y(s)$, all new randomness comes from independent
increments after $s$. This proves the Markov property of the triple.

The scalar value alone loses information. A stationary scalar Gaussian
Markov correlation would obey $R(2h)=R(h)^2$, which fails in both
cases. Even a two-dimensional linear state would fall short. For
positive lags its covariance would solve a constant-coefficient ODE
of order at most two by Cayley–Hamilton. The quadratic times a single
exponential and the sum of three distinct exponentials each require
order three.

## Simulating the likelihood

At stationarity the state covariance is
$$
 P=\begin{pmatrix}1&0&-v\\0&v&0\\-v&0&w\end{pmatrix},
 \qquad v=a_0/a_2,\quad w=a_1v .
$$
Substitution gives $AP+PA^\top+bb^\top=0$ using
$\eta^2=2(a_2 w-a_0 v)$. Draw the first state from $N(0,P)$. For a
grid spacing $d>0$, use the transition
$$
 F=e^{dA},\qquad Y(s+d)=F Y(s)+\xi,\qquad
 \xi\sim N(0,P-FPF^\top)
$$
with independent innovations. The innovation covariance also equals
$\int_0^d e^{rA}bb^\top e^{rA^\top}\,dr$. For very fine grids that
integral avoids subtracting nearly equal matrices. See Särkkä and
Solin, [Applied Stochastic Differential Equations](https://doi.org/10.1017/9781108186735),
for linear SDEs and state-space Gaussian processes.

Each step uses only three state values. Recover the objective as
$\sigma(s)X(s)-\sigma(s)^2/2$, with $\sigma(s)=\sqrt{12}e^{s/2}$
and $t=-s$ at normal truth, or $\sigma(s)=e^{3s/2}/\sqrt{20}$
and $u=e^s$ at Laplace truth. Keep the zero-gain endpoint in the
comparison. Maximizing the stationary noise itself would discard both
the changing scale and the drift.

Run the [checks](2026-12-30-huber-markov.py) from the repository root.

```sh
python3 dev/research/evaluations/2026-12-30-huber-markov.py --simulate
```

The checks compare the analytic correlations with direct integration of
the original likelihood kernels, convolution of the normalized filters
and state propagation at nine lags. They also check the impulse response,
the stationary covariance equation and three innovation covariances.
The maximum absolute discrepancy in the lag checks was below $5\cdot10^{-16}$
in both cases with NumPy 2.3.5 and SciPy 1.17.0.

The optional simulation uses 4,096 paths per law, retaining the same paths
for both windows and both mesh widths. The table counts paths on which
the best grid gain failed to beat zero at mesh $1/32$. The final column
is the mean gain increase on the long window from refining $1/8$ to $1/32$.

| Clock | Short window | Misses | Long window | Misses | Mean increase |
| --- | --- | ---: | --- | ---: | ---: |
| Normal $t$ | $[-6,20]$ | 385 | $[-6,80]$ | 0 | 0.000158 |
| Laplace $\log u$ | $[-10,4]$ | 220 | $[-40,4]$ | 1 | 0.001107 |

A small mean gain change can coexist with many missed positive excursions.
The exact limiting maximum is positive almost surely in both linked
proofs. These diagnostics measure grid and truncation effects. The
transition is exact in law at the grid points in exact arithmetic.
A continuous maximizer and its gain still require control between points
and beyond the window.

## What extends to higher orders?

For an integer $k\ge0$, an exact tail kernel proportional to
$r^k e^{-\lambda r}$ with $\lambda>0$ has transform
$k!/(z+\lambda)^{k+1}$ up to its multiplier. An exact dilation kernel
$e^{-\lambda r}(1-e^{-r})^k$ has transform
$\mathrm B(z+\lambda,k+1)=k!/\prod_{j=0}^k(z+\lambda+j)$ by the
same substitution as above. These kernels give states of order $k+1$.
The extension to other likelihoods is conditional on deriving those
kernels. A local order of contact alone does not imply a rational
transform or a finite Markov state.
