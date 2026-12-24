# A unique interior global FKML maximum

For the 16,383 distinct dyadic observations in the symmetric
[shape cover example](shape_cover.py), the FKML maximum on the
full fitted square is **unique**. Its location is zero. Both shapes are
equal, within $10^{-12}$ of $0.5032504331104$, and the scale is within
$2\cdot10^{-12}$ of $1.0040144999766$. This is a computer-assisted
proof for that sample under the arithmetic assumptions below. No
symmetry restriction is imposed on the fit.

## Proof structure

1. [Strict sub-half attainment](subsets.md) gives existence. The
   [rank and endpoint calculation](interior.md) gives positive shapes
   strictly below one and upper bounds on both support gaps. Every
   maximizer has positive density at every observation, so both gaps
   are strictly positive. The four scores vanish at a maximum.
2. The gap estimate below bounds all possible maxima away from contact.
   The [exclusion program](exclude.cpp) covers the resulting rectangular
   region. It proves every simultaneous score zero there belongs to
   the box in the [local curvature check](interior.cpp).
3. That box has a unique stationary point. Hence this point is the
   unique global maximum. Reflection of a maximizer is also a maximizer,
   implying the stated equalities. The coefficient bounds follow from
   the local certificate.

This argument requires no global concavity. A stationary point outside
the initial region cannot be a maximizer by step 1.

## Lower bounds on endpoint gaps

Use the [endpoint coordinates and notation](interior.md#endpoint-coordinates).
In particular $A=1/a,B=1/b,C=A+B-l-r$ and
$z=l+Ct=A u^a+B(1-v^b)$, with $u=F(x),v=1-u$.
The preceding cover gives $1.889<A,B<2.123$ and $0<l,r<.036$,
so $C>3.7$. Write $X=u^a,Y=v^b$, $f=u^{a-1}/D,g=1-f$ and

$$
F_*=\frac{(\log D)_u}{D}=-(1-a)f^2/X+(1-b)g^2/Y.
$$

The left gap score per observation is $-1/C-(1-t)F_*$.
At all observations $C(1-t)\le A(1-X)+BY\le(A+B)Y$,
since $1-u^a\le v\le Y$. Thus $(1-t)F_*\le(1-b)(A+B)/C<.62$.

If $l\le10^{-5}$, at the minimum $X\le l/A<5.4\cdot10^{-6}$
and $u\le X$. Consequently $u^{a-1}>1000/3$ (use $u=X^A$),
$v^{b-1}<2$, $f>.99$ and $Y>.99$. There $-F_*>80000$.
Even after subtracting $1/C$ and allowing all other observations
the bound $.62$, the average left gap score is positive. This excludes
the proposed small gap. Reflection gives the same lower bound for $r$.

## Excluding stationary points

The initial box uses the gap interval $[10^{-5},.036]$ and reciprocal
shape interval $[1.889,2.123]$, rounded outwards. Symmetry of the exact
sample permits searching $A\le B$ only, retaining equality. The C++
program uses the following operations.

* At a parameter box center, enclose the average score $s_0$.
  Over the entire box enclose the average Hessian $H$.
  Every zero in the box then solves $s_0+H\Delta=0$ for some enclosed
  entries, with $\Delta$ measured from the center. This follows by
  integrating the Hessian along the segment.
* Keep the four original rows and four interval linear combinations.
  Floating point pivot choices only select multipliers. All row operations
  use intervals, and no invertibility claim for the combinations is needed.
  If a row excludes zero, discard the box. Otherwise isolate coordinates
  with sign-definite coefficients and intersect with their old intervals.
  Every intersection preserves all possible roots.
* Reprocess sufficiently contracted boxes, otherwise bisect with both
  children containing the split point. A box wholly inside the local
  certificate is accepted with a margin for rounding the center. A
  depth limit, invalid arithmetic or failed check stops the proof.
  The split policy only affects cost.

### Enclosing the inverse

Newton iteration proposes $u$ at the center for each group mean. The
residual in the quantile equation and $D\ge2$ give an initial inverse
interval. Improve the derivative bound first with the left power at
the upper endpoint and then with both powers over the bracket including
the proposal. These bounds use the mean value theorem. No accuracy of
the proposal's library powers is required.

For the full parameter box, change $t$ from the mean and then vary
the parameters at the fixed center probability. Bound the change in
the quantile equation by the corresponding interval derivatives.
Use $D\ge2$ again, followed by three lower derivative refinements.
A further lower probability bound follows from
$z\le u^a(A+B u^{1-a})$ using the current upper bound on $u$.

### Grouping and derivatives

The left half of the sorted sample is divided into contiguous groups.
The right half uses the reflected calculation with both coordinate
pairs permuted. The median is counted once. For each group, the Hessian
enclosure from [the local formulas](interior.md#local-curvature)
covers the whole interval of observation positions at once.

For the score, use the group's exact mean position $\bar t$ enclosed
by interval arithmetic. Write $h=\log D$, $P=G_\theta$,
$Z=(h_{u\theta}-h_u h_\theta)/D$, and $s=\nabla C$ as in the local proof.
Set $K=(h_{uu}-h_u^2)/D^2$. Since $u_t=C/D$, the derivative of
the score with respect to position is

$$
C(KP-Z)-sF_*.
$$

If one component of this derivative lies in $[m-r,m+r]$ throughout the
group, the term $m(t-\bar t)$ cancels on averaging. It suffices to add
$[-r,r]\,(t-\bar t)$ to that score at the mean, using the group's interval
of positions. The radius bounds half the exact interval width. This step
avoids an assumption about observations being evenly spaced.

For implementation, set $d=1/(uD),e=1/(vD),p=1-a,q=1-b$.
The code uses $K=fapd^2+gbqe^2+2fg(pd+qe)^2$ and stores
$F_*,K,Z_A,Z_B$ in the fields F, G, H, J respectively. This form keeps
the positive terms of $K$ separate near the endpoints.

## Arithmetic and reproduction

Run `bash dev/research/fkml/verify.sh` from the repository root. This
runs the exact rank tests, the long-double local certificate and the
binary64 global exclusion on the same generated data. The exclusion
executable alone checks a specified rectangle, so its output requires
the other two steps for a global result.

Assume IEEE binary64 round-to-nearest with gradual underflow, ordinary
evaluation order, no fast math and contraction disabled. For a rounded
basic result $x$, the outward endpoint adds or subtracts
$3\cdot10^{-16}|x|+10^{-280}$. The two rounding errors for the original
operation and final addition total at most $(2u+O(u^2))|x|$ for normal
results with $u=2^{-53}$. Even allowing for rounding the increment,
$3\cdot10^{-16}>2.6u$ suffices. The absolute term covers underflow.
All interval endpoints must be finite and ordered.

* For logarithms, binary reduction gives $x=m2^e$, $1/2\le m<1$,
  $|e|\le200$. Use $2\operatorname{atanh}((m-1)/(m+1))$ through degree
  31. The remainder is at most $2(1/3)^{33}/(33(1-1/9))<10^{-16}$.
* For exponentials use $x=k\log2+r$, $|k|\le87$, and Horner evaluation
  through degree 14. The reduction checks $|r|<.36$ and the Taylor
  remainder is below $e^{.36} .36^{15}/15!<10^{-17}$ for that interval.
  Binary rescaling is exact here.
* In the default build the log series is widened by $10^{-12}$ absolute
  and the exponential by $10^{-12}$ relative. For the log polynomial,
  the reduced argument has relative error at most $4u$ (zero is exact).
  Each monomial through degree 31, including its Horner path, has fewer
  than 250 elementary relative error factors bounded by $u$, counting
  the argument and squared argument with multiplicity. The sum of
  absolute monomials is below one. The log-two constant is within
  $2\cdot10^{-16}$, so the exponent term and final addition together
  contribute less than $10^{-13}$ absolute. For the exponential, the
  reduced argument has error below $4\cdot10^{-14}$ and the series
  evaluation uses at most 42 rounding factors per term. The absolute
  monomial sum is below 1.44 and the result before rescaling exceeds
  .69. These estimates leave room for rounding the final bounds.
* The alternate build evaluates both polynomials with interval operations
  including the reduction, using $[.6931471805599452,.6931471805599454]$
  for $\log2$ (also bounded by the series at $m=1/2$). It also changes
  the split weights and the group resolution. It shares the score and
  Hessian formulas with the default build.

To repeat the alternate exclusion after the full suite, run

```sh
cd dev/research/fkml
c++ -std=c++17 -O3 -ffp-contract=off -DFKML_REPLAY exclude.cpp -o /tmp/fkml-replay
python3 -B -c 'from shape_cover import example; print(*example())' | nice -n 10 /tmp/fkml-replay
```

## Recorded checks

Both builds completed on the same symmetric sample. Counts include
internal nodes, so terminal counts need not sum to the node count.

| Build | Nodes | Excluded | Omitted by reflection | Inside local box |
|---|---:|---:|---:|---:|
| Default | 8,306 | 3,689 | 309 | 1 |
| Alternate | 8,194 | 3,635 | 298 | 3 |

The three boxes in the last row are all contained in the same verified
neighborhood. They do not imply three stationary points.
