# Joint Huber rounding with fixed cutoff

For finite binary64 data and a positive finite binary64 cutoff $e$,
[the Python verifier](../../../validation/rounding/huber.py) treats inputs
as exact dyadics. A constant nonempty sample has unbounded likelihood.
Otherwise let $s>0$, $z_i=(x_i-\mu)/s$, and $c_i$ be $z_i$ clipped to
$[-e,e]$. The joint score conditions are

$$\sum c_i=0,\qquad \sum c_i z_i=n.$$

[Huber.joint_of_scores](../../../lean/UnivariateML/Family/Huber.lean)
proves global sufficiency by the supporting line to the loss and
$\log(s/t)\le s/t-1$ for competing scale $t$. In that module,
`joint_exists`, `joint_eq_product`, `joint_interval` and `joint_unique_iff`
give existence, a common scale and the location geometry. [HuberActive](../../../lean/UnivariateML/Family/HuberActive.lean)
checks a proposed active set over the reals and proves a separate
rational binary64 search for the affine coefficients.

## Recovering the complete set

Sort with zero-based indexing. Check even $n=2h$ first. If all observations
are in the linear pieces, the scores require two equal halves and

$$s=e(\sum_{k\ge h}x_k-\sum_{k<h}x_k)/n.$$

The complete location interval is $[x_{h-1}+es,x_h-es]$ if nonempty.
Equality is a singleton. Any nontrivial maximizing interval has an interior
point in this configuration, by the eroded median characterization.
Testing it first prevents a knot from hiding an interval.

Otherwise enumerate a nonempty contiguous core $[i,j)$ of size $m$.
Let $a$ be its mean, $V$ its centered sum of squares, $T$ the sum of
absolute deviations from $a$ outside the core, and $d=n-j-i$.
The location score gives $\mu=a+bs$ with $b=ed/m$. Multiplying the scale
score by $s^2$ gives $V+m b^2s^2+es(T-dbs)=ns^2$, hence

$$s^2=L s+C,\qquad L=eT/n,\quad C=V/n.$$

Both coefficients are nonnegative and at least one is positive. The unique
positive root determines the singleton when the two core extremes and
adjacent tails agree with the split. Knots may belong to either piece.
An interior maximizer satisfies both scores by differentiability, so one
of the enumerated cases must succeed. Prefix sums give quadratic search
and a supplied split takes linear work after sorting.

## Lean witnesses

For the interval branch, `joint_all_tail` takes the scale as $e$ times the
mean absolute deviation from the lower median. For even samples this is the
half-sum difference above, since the two halves have the same size. The
theorem concludes equality of sets, including a singleton at equality.

For the core branch use $w_i=1$ on the core and zero outside. Set $d_i$
to $-1$ on the left, $0$ on the core and $1$ on the right. The predicate
`piece` checks membership including knots. The weighted centering identity,
$b\sum w_i=e\sum d_i$ and the scale quadratic suffice for `joint_active`.
The key identity is $s c_i=w_i(x_i-a-bs)+esd_i$. Multiply by $x_i-a$
and sum to eliminate the displacement term. With the additional median
gap bound $x_{h}-x_{h-1}\le 2es$ for even samples (zero gap for odd),
`joint_active_singleton` identifies the complete maximizing set.

`Active.word_correct` assumes rational $L,C,p,q$, $C\ge 0$, and a positive
root of $s^2=Ls+C$. It proves nearest-even rounding of $p+qs$ and an exact
overflow criterion. The [executable examples](../../../validation/rounding/HuberActiveChecks.lean)
exercise signs, exact zero, midpoint parity, underflow and overflow.
The [standalone producer](../../../validation/rounding/certificates/huber.hpp)
searches the splits with exact rational arithmetic. It sends one label
per observation in original order. [HuberCheck](../../../lean/UnivariateML/Family/HuberCheck.lean)
recomputes the median gap, quadratic and rounded words from the labels.
The checker certifies uniqueness on acceptance and a nontrivial
interval for `multiple`. It proves divergence for constant samples.
The split search itself has no formal completeness proof.

## Rounding and replay

For $p+qs$ with $q\ne0$, compare $s$ with $u=-p/q$. If $u>0$,
$\operatorname{sign}(s-u)=\operatorname{sign}(C+Lu-u^2)$, otherwise
$s>u$. This handles every split test and binary64 midpoint exactly.
The location lies in the sample hull. Since $\sum c_i^2\le n$,
$ns=\sum c_i(x_i-\bar x)$ bounds $s$ by the population standard deviation
and hence the largest absolute observation. All targets thus round to
finite words. A positive scale can still round to zero.

Run `cd dev/validation/rounding && python3 test_huber.py`. The 1,724
nonconstant grid fits include 129 intervals and 30 singleton all-tail
cases. Tests substitute both clipped scores independently at each endpoint,
check interval collapse under rounding, challenge adjacent words, and cover
signed zeros and extreme exponents. `verify(sample, epsilon)` returns exact
affine targets and rounded words. Passing `candidate=` checks proposed words
as floats. `replay(record)` rechecks the supplied split and cell signs,
including exclusions. Require `decision == "certified"` for acceptance,
and check `candidate_in_domain` before using a rounded scale in a density.
