# Joint discrete Weibull rounding

[Issue 90](https://github.com/JonasMoss/univariateML/issues/90) ·
[Arb verifier](dweibull_joint.py) · [Checks](check_dweibull_joint.py) ·
[Example records](dweibull_joint.jsonl)

The research verifier accepts nonempty sequences of nonnegative signed
64-bit Python integers. It checks the joint fit only. Constant observations
have a point mass limit. Two adjacent values have a Bernoulli limit when
the lower value is zero, otherwise a shifted two-point limit. In all
three cases the supremum is unattained. For range at least two, the
[real theorem](../../lean/UnivariateML/Family/DiscreteWeibull.lean)
`joint_existsUnique_iff` gives existence and uniqueness.

## Checking a stationary point

Set $\alpha=\log(-\log q)$ and use the shifted coordinate
$u=\alpha+\beta c$ with a fixed dyadic center c close to the average
of $\log(k+1/2)$. For each observation k set

$$
A=\exp(u+\beta(\log k-c)),\qquad
B=\exp(u+\beta(\log(k+1)-c)),\qquad D=B-A .
$$

For k = 0 take A and its derivatives to be zero. The log mass is
$-A+\log(1-\exp(-D))$. Writing $t=\exp(-D)/(1-\exp(-D))$, its gradient
is $-\nabla A+t\nabla D$ and its negative Hessian is

$$
\nabla^2 A-t\nabla^2 D + t(1+t)\nabla D\nabla D^T .
$$

The witness is a dyadic point $(u,b)$. Replay uses local coordinates
$(u+s,b(1+r))$. Let g be the score in these local coordinates and H
its negative Jacobian. Arb encloses $T(v)=v+Cg(v)$ on a square around
zero by $Cg(0)+(I-CH(\mathrm{square}))\mathrm{square}$, using the mean
value theorem. C is a dyadic approximate inverse checked for positive
determinant. Strict containment gives a fixed point by Brouwer and hence
a score zero. The positive shape and strict concavity in the original
chart give global optimality. Replay checks both public words against
the exact nearest-even cuts using the enclosing image. For a real q
rounding to 1, the result explicitly marks the rounded pair outside
the parameter domain.

The interval calculations trust python-flint. The real Lean proof covers
the statistical model. It does not verify this executable inclusion
test. Exact ties or exhausted precision may return `inconclusive`.

## Reproduction

From this directory run

```sh
python3 -m unittest check_dweibull_joint
python3 check_dweibull_joint.py
```

The five tests include ten recorded cases, independent 256-bit mpmath
comparisons using derivatives of the original mass for five samples,
and tampered words and proposal points. The seeded campaign replays
114 certified fits and six unattained samples from 120 requests.
