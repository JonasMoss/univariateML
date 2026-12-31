# Exact scale and slant comparisons for Azzalini skew Student

Hold location $m$ and degrees of freedom $v>0$. At zero slant the
likelihood is the ordinary Student likelihood. With residuals $d_i=x_i-m$,
the log-scale derivative at positive scale $s$ is

$$
S(s)=\sum_i\frac{(v+1)d_i^2}{vs^2+d_i^2}-n.
$$

With $k$ zero residuals its limit at zero is $v(n-k)-k$. A positive
limit implies at least one nonzero residual, so the derivative decreases
strictly to $-n$. Its unique zero maximizes the likelihood. At rational
inputs the score is rational at each binary64 rounding cut. A zero score
at a cut is an exact tie. For example, at $v=2$ the residuals
$(-d,0,0,d)$ give $s=|d|/2$ for nonzero $d$. Taking $d$ to be one or
three least subnormals tests both directions of ties-to-even.

With paired residuals, the slant factors at opposite residuals multiply
to $4F(t)(1-F(t))\le1$, with strict inequality for nonzero slant and
nonzero residual. Thus the same scale comparisons apply when freeing
slant. At zero collapse exponent the finite supremum along zero slant
bounds every joint fit strictly. A negative exponent gives divergence
along that path, regardless of pairing.

At fixed scale each nonzero residual contributes a slant factor strictly
below two, and a zero residual contributes one. If the nonzero residuals
share a sign, sending slant to infinity in that direction reaches the
product bound in the limit. No finite slant attains it.

See [StudentSkewCheck](../lean/UnivariateML/Family/StudentSkewCheck.lean)
and the [native validation](../validation/rounding/native/st64.md).
