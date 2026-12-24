# Correctly rounded d/p/q: exp, weibull and logis

Scope: the opt-in headers in `univariateML-cpp/include/cppunivariate/correct_rounding/`. The package does not
include them and its [accuracy contract](../../design/accuracy-contract.md) is unchanged. Date: 2026-12-22. Issue 118.

**Result.** On 864,000 calls (720,000 random, 144,000 constructed) there were no wrong roundings and no undecided calls.
The first 128-bit pass settled 99.99% of the random calls. A call takes 0.6 to 2.6 microseconds against 0.01 to 0.11 for
the current functions, which already round correctly in 84% (`exp`), 69% (`weibull`) and 77% (`logis`) of the random
calls. Ties are excluded by Lindemann--Weierstrass or found in integer arithmetic. No step needs Schanuel.

## Contract

Let $f$ be the density, log density, lower or upper probability, its log, or a quantile (from either tail, $p$ natural or
log), in the parametrization of the family's `dpqr.hpp`: `exp(rate)`, `weibull(shape, scale)`, `logis(location, scale)`.
The arguments are the exact reals named by their binary64 words. The call returns one of

- `Rounded`: the binary64 word nearest to $f$, ties to even. Values of at least $2^{1024}-2^{970}$ in magnitude give an
  infinity. Subnormal results are rounded on the subnormal grid. A nonzero $f$ that rounds to zero keeps its sign; an
  exact zero is $+0$.
- `Undecided`: no enclosure up to 4096 bits settled the word. The value is `NaN`.
- `Invalid`: the package function returns `NaN` for this domain error.

**What is proved, and under which assumptions.** The arguments below are written proofs, not machine-checked ones. They
assume that the compiler implements 64-bit unsigned arithmetic and binary64 comparisons, and that subnormal *inputs* are
not flushed to zero. **No property of the math library is assumed.** `std::log`, `std::log1p`, `std::pow` and one
floating-point product only propose a point, which integer arithmetic then checks; a bad proposal can cost a decision
and never a wrong word. The rounding mode is irrelevant, and `long double` does not occur.

The [existing primitives](../../validation/rounding/native/certification64.hpp) use double-double centres without
error bounds of their own, and assume round-to-nearest arithmetic. They live in the research tree, which a library header
cannot include. The new code reuses only the 64-bit product of `core/fixed_uint.hpp`.

## Balls

A ball with $N$ words is $(\sigma,M,e,r)$ with $\sigma=\pm1$ and integers $0\le M<2^{64N}$, $0\le r\le2^{60}$. It asserts
$|v-\sigma M2^e|\le r2^e$ about a real $v$. An optional *side* $\tau=\pm1$ asserts further that
$\tau(v-\sigma M2^e)>0$. Write $B=2^{64N}$. *Normalized* means $M\ge B/2$. Exact balls ($r=0$, no side) are always
normalized or zero.

1. **Product.** Put $P=M_1M_2$ and $H=\lfloor P2^s/B\rfloor$, with $s\in\{0,1\}$ chosen so that $P2^s<B^2$. In units of
   $B2^{-s}2^{e_1+e_2}$ the error is at most
   $2^s(M_1r_2+M_2r_1+r_1r_2)/B+1\le2^s(r_1+r_2+1)+1$, since $M_i<B$ and $r_1r_2\le2^{120}<B$. The $1$ inside is dropped
   when an $r_i$ is zero, the last $1$ when no nonzero bit is lost.
2. **Sum.** Let $e_1\ge e_2$ and $d=e_1-e_2$. Replacing $M_2$ by $\lfloor M_2/2^d\rfloor$ moves the second term by less
   than one unit, so $r=r_1+\lceil r_2/2^d\rceil+[\text{a bit was lost}]$. If the magnitudes carry, halving gives
   $\lceil r/2\rceil+[\text{a bit was lost}]$.
3. **Side.** In a sum, let the first term be exact, the sign of the second be known, and $d\ge64N+2$. The second term is
   nonzero and smaller than $2^{64N+1-d}\le\tfrac12$ unit. The result is the first centre, $r=1$, with that side.
4. **Quotient.** For normalized operands with $r_i\le2^{57}$ put $q=M_1/M_2<2$. Then
   $$\left|\frac{M_1\pm r_1}{M_2\pm r_2}-q\right|B\le\frac{(r_1+qr_2)B}{M_2-r_2}\le3r_1+5r_2.$$
   Long division gives $\lfloor qB\rfloor$ and the exact remainder. An exact quotient stays exact.
5. **Quotient by $k<2^{32}$.** $r=\lceil r_1/k\rceil+[\text{remainder}\ne0]$.
6. **Widening.** To admit an extra error of at most $2^k$, add $\lceil2^{k-e}\rceil$ to $r$. If $k-e>16$, first shift the
   centre right as in rule 2, to $e'=k-16$.
7. **Rounding.** Nearest-even rounding $\rho$ is nondecreasing. If $\rho(M-r)=\rho(M+r)$ on the grid of $e$, then
   $\rho(v)$ is that word. The code computes both words from the integers. With a side, the end at $M$ becomes $M^\pm$: a value
   whose remainder is exactly half a unit goes to that side. Every other remainder decides as before.

A ball that contains zero without a side is never rounded, and a radius above $2^{60}$ makes the ball say nothing.

## Elementary functions

**$\log2$.** `log2_words` is $\lfloor2^{4096}\log2\rfloor$. The top $N$ words are $\lfloor B\log2\rfloor$, so $r=1$. The
test recomputes the table from $2\operatorname{artanh}(1/3)$ in 4224-bit balls.

**$E(x)=e^x-1$, centre $|c|<1$.** Let $t=c2^{-J}$ with $|t|<2^{-b}$, where $b\ge3$ for $N=2$ and $b\ge8$ above. With
$F=64N-1$, sum $\varphi(t)=\sum_{k<n}t^k/(k+1)!$ by Horner in units of $2^{-F}$.

- The number of terms satisfies $nb+\sum_{k\le n}\lfloor\log_2(k+1)\rfloor\ge F+1$. The tail is then at most
  $\frac{|t|^n}{(n+1)!}\cdot\frac1{1-|t|}\le\frac{8}{7}2^{-F-1}$, less than one unit.
- One Horner step has error $\varepsilon'\le|t|\varepsilon+3$: one unit each for truncating $t$, the product, and the
  coefficient or the division (all partial sums times $1/j$ are below one). So $\varepsilon\le3/(1-\frac18)<3.5$ for $N=2$. For
  larger $N$ the first unit carries $1/j\le\frac12$ and the product's error is divided by $j$, so
  $\varepsilon\le2/(1-2^{-8})<2.1$. The code uses radii 8 and 4.

Then $E(t)=t\varphi(t)$ and $J$ steps $E(2t)=E(t)(2+E(t))$, all in balls. The first factor $t$ is exact, so the relative
accuracy survives for tiny $t$. For a radius $\delta\le2^{-4}$ of $x$,
$|E(c+\delta')-E(c)|\le e^{|c|}|\delta'|e^{|\delta'|}<4\delta$.

**$e^x$, $|x|<2^{40}$.** Use $2^k(1+E(x-k\log2))$ for a proposed integer $k$. The code checks that the reduced centre is below one.

**$\log(1+d)$.** For any double $L$,
$$\log(1+d)=L+\log(1+u),\qquad u=(1+d)e^{-L}-1=d+E(-L)+dE(-L).$$
`std::log1p` proposes $L$. The ball for $u$ must lie in $|u|<2^{-b}$ with $b\ge20$, otherwise nothing is returned. After
$k$ terms of $\sum(-1)^{j+1}u^j/j$ the remainder is at most $\frac{|u|^{k+1}}{(k+1)(1-|u|)}<2^{-b(k+1)}$. For
$|d|<2^{-40}$ the series applies directly with $u=d$. Relative accuracy near $d=0$ is kept, as $E(-L)$ has it.

**$\log y$.** Write $y=2^km$ with $m\in[0.707,1.415)$ and use $k\log2+\log(1+(m-1))$. At $k\ne0$ the terms cancel at most one bit.

## The functions

Put $h$ for the cumulative hazard: $h=\lambda x$ or $h=(x/\beta)^k$. The balls follow these formulas.

| target | formula |
|---|---|
| $S$, $\log S$, $F$ | $e^{-h}$, $-h$, $-E(-h)$ |
| $\log F$ | $\log(-E(-h))$ for small $h$, $\log(1-e^{-h})$ for $h\ge0.49$ |
| `exp` density, log density | $\lambda+\lambda E(-h)$ or $\lambda e^{-h}$, $\log\lambda-h$ |
| `weibull` density, log density | $Ae^{-h}$, $\log A-h$ with $A=kh/x$; $\log h=k\log(x/\beta)$ |
| `logis` tails, $a=\lvert z\rvert$, $z=(x-\mu)/s$ | $\frac{e^{-a}}{1+e^{-a}}$, $\frac1{1+e^{-a}}$, logs $-a-\log(1+e^{-a})$, $-\log(1+e^{-a})$ |
| `logis` log density | $-a-\log s-2\log(1+e^{-a})$, or $-\log4s-\log(1+\frac{E(-a)^2}{4(1+E(-a))})$ for $a\le1$ |
| `exp`, `weibull` quantiles | $H/\lambda$, $\beta\exp(\log H/k)$, $H=-\log(1-F)$ |
| `logis` quantile | $\mu+s\operatorname{logit}p$; from $p=\log F<-1$: $(\mu+sp)-s\log(1-e^p)$ |

$F$ is strictly increasing on the support, so for a midpoint $m$ the sign of $F(m)-p$ is the sign of $m-Q(p)$. The rounding
test on the enclosure of $Q(p)$ therefore decides exactly that sign at both ends of the cell. No root is searched.

**Terms too small to compute.** Beyond $a,h\ge2^{20}$, or $\lvert\log h\rvert\ge2^{36}$, an exponential is replaced by its sign and
the bound $2^{-2^{20}}$. This is valid because $e^{-2^{20}}<2^{-1.5\cdot10^6}$, while the factors that multiply it are
at most $2^{2100}$. ($he^{-h}$ decreases for $h>1$, which covers large $h$ in the `weibull` density.) In
`qweibull`, $p<-2^{20}$ on the lower log scale uses
$\log H=p+\log\frac{-\log(1-y)}{y}$, $y=e^p$, whose last term lies in $(0,2y)$. For $\log h\ge2^{36}$ the log density
is below $1500+\log h-h<-2^{1024}$.

## Which answers are ties?

A tie is a value equal to a rounding midpoint, a dyadic rational. Refinement cannot end on one. **Lindemann--Weierstrass
(LW):** for distinct algebraic $\alpha_i$ the numbers $e^{\alpha_i}$ are linearly independent over the algebraic numbers.
In particular $e^\alpha$ and $\log\alpha'$ are transcendental for algebraic $\alpha\ne0$ and positive algebraic $\alpha'\ne1$.
All arguments are dyadic rationals, a binary64 shape $k$ included. So $h=(x/\beta)^k$ is **always algebraic**, and
Gelfond--Schneider is not needed. Let $h>0$, let $D$ be a dyadic number, and let $M$ be a nonzero one.

| target | equation | conclusion |
|---|---|---|
| $S,F$ | $e^{-h}=D$ | impossible |
| $\log F$ | $e^{-h}+e^M=e^0$ | impossible: three distinct exponents, or $-h=M$ and $2e^M=1$ |
| `exp`, `weibull` density | $Ae^{-h}=D$, $A>0$ algebraic | impossible |
| log density | $A=e^{h+D}$ | only $A=1$ and $D=-h$ |
| $\log S=-h$ | $h=-D$ | algebraic: see below |
| `exp`, `weibull` $Q$ from natural $p$, $q>0$ | $(q/\beta)^k=-\log(1-F)$ | impossible, a log of a rational other than one |
| the same from $p=\log F$ | $\alpha=(q/\beta)^k$: $e^p+e^{-\alpha}=1$ | impossible, as for $\log F$ |
| the same from $p=\log S$ | $q=\beta(-p)^{1/k}$ | algebraic: see below |
| `logis` $F$, $z\ne0$ | $e^{-z}=(1-D)/D$ | impossible |
| `logis` $\log F$, $z\ne0$ | $e^{-M}=1+e^{-z}$ | impossible: $-M\ne0$, and $M=z$ would leave $1=0$ |
| `logis` density, $z\ne0$ | $D\,s(1+w)^2=w$, $w=e^{-z}$ | impossible: $w$ would be algebraic |
| `logis` log density, $z\ne0$ | $se^z+2s+se^{-z}=e^{-D}$ | impossible: the right side cancels at most one of three terms |
| `logis` $Q$ from natural $p\ne\frac12$ | $\log\frac p{1-p}=(D-\mu)/s$ | impossible |
| `logis` $Q$ from $p=\log F$, $\gamma=(D-\mu)/s$ | $e^{p-\gamma}+e^p=1$ | impossible: $p\ne0$; $\gamma=0$ gives $2e^p=1$; $\gamma=p$ gives $e^p=0$ |

The remaining cases are algebraic and settled in exact arithmetic.

- **Logistic centre.** At $z=0$: $F=\frac12$. The density $1/(4s)$ is an exact division. The log density is $-\log4s$,
  which is $0$ for $s=\frac14$ and otherwise transcendental. At $p=\frac12$ the quantile is $\mu$.
- **`exp`.** $h=\lambda x$ is an exact 106-bit product, and $-p/\lambda$ an exact division. Here $A=\lambda$.
- **`weibull`, $h$.** Write $x/\beta=a/b$ in lowest terms and $k=K/2^j$ in lowest terms. If $h$ is dyadic, then
  $(a/b)^K=h^{2^j}$. As $\gcd(K,2^j)=1$, $a/b$ is a $2^j$-th power, $a=u^{2^j}$, $b=v^{2^j}$, and $h=(u/v)^K$. This is
  dyadic only if $v$ is a power of two. So $b$ is one as well, $\operatorname{odd}(\beta)\mid\operatorname{odd}(x)$, and
  the odd part of $h$ is $\operatorname{odd}(u)^K$. The code takes these roots in integers and keeps $h$ exact when its odd
  part is below $2^{64}$. A midpoint has odd part below $2^{54}$, so no tie is missed.
- **`weibull`, $A=1$.** Only an exact $h$ can give a tie. Then $A=kh/x$ is formed by an exact product (117 bits at most) and an exact
  division, and $\log1=0$ exactly.
- **`weibull`, $q=\beta(-p)^{1/k}$.** If $q$ is dyadic, $(-p)^{1/k}=q/\beta$ is rational. With $1/k=2^j/n$ in lowest
  terms, $-p$ is an $n$-th power of a rational, which must be dyadic. Again integer roots decide.

**Consequence.** Every tie is recognized as an exact ball and goes to even. Every other value has a positive distance to
the midpoints, and the enclosures converge, so refinement without a cap would always end. The floating-point guess in
the integer root is assumed to be within one for this *completeness* statement. A miss would give `Undecided`.

**The cap.** The precisions are 128, 256, ..., 4096 bits. LW gives no usable lower bound on the distance, so
`Undecided` cannot be excluded for every input. For independent random fraction bits, 128-bit enclosures with about 110 good bits fail once in
$2^{55}$ calls or so. What does need precision is structure: a midpoint plus a tiny second-order term.
For example $F=h-h^2/2+\cdots$ with $h$ a midpoint near $2^{-1000}$ needs 1100 bits. Exponents in binary64 bound such terms:
the longest exact sum, $\mu+sp$ at $p\le-2^{20}$, spans fewer than 2200 bits. A midpoint plus $e^{-a}$ with $a>2^{53}$
is out of reach at any practical precision, and is why balls carry a side: `plogis(-(2^53+2), 1, 1, log=TRUE)` has
$z=-(2^{53}+1)$, a midpoint, and the omitted $-\log(1+e^z)$ decides.

## Evidence

[check.py](2026-12-22-rounded-dpqr-data/check.py) compares each call with an independent
[mpmath reference](2026-12-22-rounded-dpqr-data/reference.py): 1300 bits (390 digits), and 6000 bits (1800 digits) when the value is too
close to a midpoint for the first. The [calls](2026-12-22-rounded-dpqr-data/calls.py) are 120,000 random ones per family in
five equal regimes (ordinary parameters, exponents within $\pm300$, raw random words, short and round numbers, results near underflow) and 1000
rounds of constructed cases. Seed 118 ran the normal build. Seed 119 ran the double-only one, with portable 64-bit products as well.

| | `exp` | `weibull` | `logis` |
|---|---|---|---|
| random calls, both seeds | 240,000 | 240,000 | 240,000 |
| wrong / undecided | 0 / 0 | 0 / 0 | 0 / 0 |
| needed more than 128 bits | 3 | 0 | 33 |
| constructed calls, both seeds | 34,000 | 54,000 | 56,000 |
| wrong / undecided | 0 / 0 | 0 / 0 | 0 / 0 |
| needed more than 128 bits | 3,028 | 3,552 | 669 |

No call needed more than 2048 bits. The constructions, with the closest approach to a midpoint in ulps (seed 118):

- `logis`, and `exp` or `weibull` log densities: a tiny second argument tunes the value to a midpoint, down to $2^{-168}$
  (`logis`) and $2^{-66}$ (`exp`).
- Products, quotients and squares of 53-bit integers with chosen residues modulo $2^{53}$: down to $2^{-55}$.
- An exact midpoint less a second-order term: down to $2^{-1370}$.
- Exact ties: 1,398 `weibull` powers and 224 `exp` quotients at the subnormal threshold.
- A midpoint plus $e^{-a}$, $a>2^{53}$: 10,000 `logis` calls, decided by the reference with the sign of the omitted term.
- Overflow and underflow thresholds, and sums that span up to 1000 bits.

The constructed `weibull` log densities that solve for $x$ do not come close ($2^{-12}$); the shape amplifies the
rounding of $x$. Its worst cases come from the products and powers.

The [ctest target](../../../univariateML-cpp/tests/test_correct_rounding.cpp) (`correct_rounding_tests`, and
`correct_rounding_portable_tests` without `__int128` and with double-only package functions) replays 2,664 reference rows in all four rounding modes,
checks the ball rules and elementary functions against 512-bit balls at random points of the enclosures, compares rounding with hardware products,
quotients and differences, and recomputes $\log2$. g++ 13 and clang++ 18 return identical words, and UBSan is clean on the full seed-118 campaign.

```bash
cd dev/research/evaluations/2026-12-22-rounded-dpqr-data
g++ -std=c++17 -O2 -DNDEBUG -I../../../../univariateML-cpp/include driver.cpp -o /tmp/driver
python3 check.py /tmp/driver /tmp/summary.csv 120000 1000 118 /tmp/calls.bin   # 3 minutes
/tmp/driver time < /tmp/calls.bin
```

[summary.csv](2026-12-22-rounded-dpqr-data/summary.csv) (seed 118) and
[summary-double-only.csv](2026-12-22-rounded-dpqr-data/summary-double-only.csv) (seed 119) hold all counts.

## Cost, and what the current functions do

Nanoseconds per call on the 72,000 ordinary-regime calls, g++ `-O2`, best of five passes on a shared machine
([timing.csv](2026-12-22-rounded-dpqr-data/timing.csv)), and the share of random calls (all regimes, seed 118) where the
current function already returns the correct word.

| | rounded, ns | current, ns | current correct, % |
|---|---|---|---|
| `exp` d / log d | 620 / 962 | 14 / 10 | 38 / 93 |
| `exp` p / log p | 599 / 795 | 30 / 34 | 95 / 94 |
| `exp` q / log q | 821 / 749 | 25 / 40 | 78 / 88 |
| `weibull` d / log d | 2228 / 2637 | 54 / 74 | 28 / 60 |
| `weibull` p / log p | 2091 / 2567 | 63 / 81 | 87 / 70 |
| `weibull` q / log q | 2304 / 2355 | 81 / 111 | 67 / 75 |
| `logis` d / log d | 1061 / 2560 | 38 / 28 | 34 / 76 |
| `logis` p / log p | 983 / 1980 | 63 / 78 | 85 / 83 |
| `logis` q / log q | 1106 / 1336 | 30 / 49 | 76 / 85 |

A call that ends at 256, 512, 1024 or 2048 bits costs about 3, 9, 33 or 140 microseconds in all. At 36 fallbacks in 720,000 random calls this
is invisible. The cost is the 128-bit pass.

These figures describe the functions before the two fixes below. The comparison also ranks the current errors. Natural densities are the weakest, since $\exp$ of a log density multiplies its rounding error by the
size of the log: up to about 1200 ulps ($3\cdot10^{-13}$ relative) when the density is near underflow. `dexp` could return
$\lambda e^{-h}$ with the residual that `pexp` already carries. `qlogis` loses up to $1.3\cdot10^7$ ulps
($2\cdot10^{-9}$ relative) for $10^{-8}<|p-\frac12|\ll1$, where it subtracts two nearly equal logs. Its
probability is still right to rounding, so the contract holds. Its own `log1p` form for $|p-\frac12|<10^{-8}$ is accurate on a much
wider interval.

Both were fixed the same day. On 60,000 random calls each, `dexp` went from 77% to 99.8% within one ulp, and `qlogis` near the median
from a worst error of $1.7\cdot10^7$ ulps to 1.

## Recommendation

**Keep it as an opt-in oracle, and extend it to families that need nothing but this kernel. Do not put it in the package's path.**

1. *As an oracle it is ready.* It gives the true word in microseconds, about a hundred times faster than the mpmath
   reference, with its own proof. The ulp measurements of the
   [d/p/q study](../../validation/dpqr-ulp/README.md) could use random inputs instead of tables.
2. *Extend to closed forms in exp, log, powers and rational operations*: `gumbel`, `frechet`, `laplace`, `pareto`,
   `lomax`, `llogis`, `power`, `kumar`, `gompertz`. The kernel is unchanged and each family needs formulas, a list of omitted terms, and a
   tie table. The tie table is the real work. LW suffices when a single exponential layer has algebraic arguments. Powers with
   algebraic base and exponent stay algebraic. `gumbel` and `gompertz` have $e^{-e^{-z}}$, which LW does not cover.
   There Schanuel's conjecture (proved, see [AGENTS.md](../../../AGENTS.md)) is the natural source: $e^{-z}=-\log D$ with
   rational $z\ne0$ and $D$ would give two linearly independent numbers $z,\log D$ and transcendence degree at most one.
3. *Stop before the normal, gamma and beta families.* They need new enclosures with proved remainders for `erf` and the incomplete
   functions, and the tie question for values such as $\Phi(x)$ at rational $x$ is not answered by the results used here.
4. *For everyday use the 15 to 100 times slowdown is too much* for a last bit that the data do not carry. A cheaper first pass
   in double-double with its own tables would need a second error analysis. It is worth it only if someone wants
   reproducible words across platforms, which is the one practical gain here.
