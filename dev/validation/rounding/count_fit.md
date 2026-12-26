# Joint count fits at binary64 rounding cuts

[Issue 96](https://github.com/JonasMoss/univariateML/issues/96) ·
[Paired measurements](count_fit.jsonl) · [Search and verifier](count_fit.py)

The pilot uses the same [16 integer samples](count_samples.py) for both
families. These Python checks rely on the profile arguments below, exact
integer and rational operations and correctly decoded IEEE binary64 words.
They do not require a transcendence hypothesis. The [native pilot](native/count64.md)
replays selected pairs in Lean. Both pilots leave the package fitters
unchanged and cover coefficients only.

## Decide existence before rounding

Let $S=\sum_i x_i$ and $D=n\sum_i x_i(x_i-1)-S^2$. Then $D/n^2$ is
variance with divisor $n$ minus the mean. The input is a nonempty tuple
of nonnegative Python integers. Invalid inputs raise an error.

* At $S=0$, the PIG maximum is attained for shape zero with arbitrary
  admissible mean. The negative binomial maximum is attained at size zero
  or probability one. Neither pair is identified.
* At $S>0$ and $D\le0$, both profiles escape to the Poisson law with
  mean $S/n$. There is no maximizing finite pair.
* At $D>0$, each family has a unique interior maximum. This classification
  remains available when the arithmetic budget for rounding runs out.

The two samples of lengths 4,095 and 4,097 have $D=-1$ and $D=1$.
A third sample of length 4,096 has $D=0$. These three decisions use
only integer arithmetic.

## Poisson–inverse Gaussian

The [PIG proof](../../../univariateML-cpp/include/cppunivariate/distributions/pig/README.md#shape-profile-certificate)
gives the fitted mean $\mu=S/n$ and strict profile concavity in $w$.
At a rational shape cut $\lambda>0$, put $t=\lambda/\mu$ and
$z^2=t^2+2\lambda$. Since $\mu w=\mu+t-z$ and $w$ decreases with
shape, the sign of the fitted shape minus the cut is the sign of

$$
n(\mu+t-z)-\sum_i E_{x_i}(z).
$$

[The checker](count_pig.py) uses $E_0=E_1=0$. For $m=k-1\ge1$,
put $B_m=z^m Q_m(1/z)$ in the dossier's notation. The coefficients give
$B_0=1$, $B_1=z+1$, $B_m=(2m-1)B_{m-1}+z^2 B_{m-2}$ for $m\ge2$,
and $B'_m=B_m-zB_{m-1}$. Thus
$E_k=m-z+z^2B_{m-1}/B_m$. With $z^2=N/D'$ in lowest terms, store
$D'^{\lceil m/2\rceil}B_m$ as two integers in the basis
$1,\sqrt{ND'}$. Clearing positive denominators reduces the score to
$a+b\sqrt{ND'}$. When the terms have opposite signs compare $a^2$
with $b^2ND'$, reversing the comparison for negative $a$. This detects
equality even for square radicands. Thirteen zeros and three twos give
the exact root $\lambda=3/32$.

## Negative binomial

The [negative binomial proof](../../../univariateML-cpp/include/cppunivariate/distributions/nbinom/README.md#existence-and-uniqueness-proof)
gives a single sign change of the profiled size score. At size cut $r>0$
[the checker](count_nb.py) compares

$$
\sum_{j=0}^{\max x_i-1}\frac{\#\{i:x_i>j\}}{r+j}
\quad\text{with}\quad n\log(1+\mu/r).
$$

The sum uses balanced exact rational addition. Reduce the logarithm by
powers of two to $1\le x\le2$, with $z=(x-1)/(x+1)\le1/3$.
For $2\operatorname{atanh}(z)$, keep each odd power as an integer
lower bound on the fixed-point grid. Its error stays below two units
since each update multiplies by at most $1/9$ before flooring. At the
first zero lower bound the remaining series before doubling is below
$2/(1-1/9)<3$ units. The same enclosure handles $\log 2$.
Try 96 fractional bits, doubling through 3,072. Only strict separation
decides a sign.

For a probability cut $0<p<1$, compare size with $\mu p/(1-p)$.
On $(0,4)$, transforming even the correctly rounded size by exact rational
arithmetic and rounding again gives the predecessor of the correct
probability, `0x1.e94d5399fbcaap-3`.

## Search and limits

Each coordinate uses positive-word bisection with ties to even. Given
a native estimate, the search first doubles the distance in words in the
direction indicated by the exact cut tests. Both paths recheck both
cells against the original counts. The seed is never evidence. The
search allows words from $2^{-64}$ through $2^{64}$, including their
owned outer midpoints. It limits the maximum count to 256 and the sum
of distinct counts to 1,024 to bound recurrence length and denominator
growth. Exhaustion returns `inconclusive`. The two maximum-257 cases
are deliberate tests of that outcome.

## Evidence and recommendation

The [paired run](count_fit.jsonl) gave 20 certified pairs, eight unattained
Poisson limits, two nonunique zero fits and two inconclusive fits. All
20 pairs agreed at both words with [numerical controls](count_control.py)
at 160 and 256 bits. These controls bisect in bounded coordinates using
direct Bessel term ratios or digamma differences. They also stabilized
on the two budget cases, which remain uncertified. Every adjacent change
to either coordinate in either direction was excluded (80 challenges).
[Seed 96 tests](test_count_fit.py) additionally exercise replication,
permutation and 96 adjacent changes.

Among the 20 certified cases, exactly two ordinary C++ proposals already
had both nearest-even words (negative binomial at maxima 16 and 32).
The other 18 were excluded. In the 4,097-count case, the ordinary PIG
shape was 3,007 words low and the negative binomial size was 29,709
words high. The ordinary fitters target tolerances. These selected
fixtures do not estimate a population error rate.

Times below are microseconds. All columns except the last are medians.
The seeded search includes final verification and excludes generating
the seed. The verify column checks the correctly rounded pair. Checking
an ordinary proposal can stop after one excluded coordinate.

| Model | Sample | Native | Verify | Full search | Seeded search | Seeded p95 |
|---|---|---:|---:|---:|---:|---:|
| pig | near_above | 45.1 | 1,008.4 | 35,436.1 | 14,404.8 | 17,024.6 |
| nbinom | near_above | 235.2 | 961.9 | 33,043.7 | 10,679.0 | 13,921.5 |
| pig | repeat_128 | 10.2 | 80.5 | 4,277.7 | 1,082.6 | 2,824.5 |
| nbinom | repeat_128 | 22.4 | 134.6 | 5,832.4 | 2,889.1 | 4,097.1 |
| pig | repeat_4096 | 46.4 | 1,249.8 | 33,736.3 | 19,252.1 | 23,962.7 |
| nbinom | repeat_4096 | 732.3 | 1,194.0 | 34,515.7 | 9,412.1 | 11,397.1 |
| pig | max_4 | 9.0 | 58.6 | 3,128.9 | 1,208.2 | 2,353.0 |
| nbinom | max_4 | 4.5 | 87.8 | 5,269.4 | 1,139.1 | 2,726.3 |
| pig | max_16 | 14.0 | 81.5 | 4,348.5 | 1,303.0 | 3,740.7 |
| nbinom | max_16 | 3.1 | 122.6 | 6,864.4 | 438.9 | 1,628.4 |
| pig | max_64 | 41.3 | 303.6 | 15,313.0 | 7,249.7 | 15,128.8 |
| nbinom | max_64 | 4.3 | 327.2 | 15,852.4 | 1,628.1 | 3,328.3 |
| pig | max_256 | 157.5 | 10,263.4 | 192,667.2 | 88,908.1 | 109,622.5 |
| nbinom | max_256 | 14.4 | 8,636.2 | 136,737.2 | 13,791.7 | 16,433.0 |

Use these bounded Python searches as **reference oracles**. Seeding cut
probes from the native word reduced profile evaluations from 63 to 21–29
for PIG and from 124 to 11–40 for negative binomial. Even with a seed the
cost grows sharply with the largest count. The hardest near-boundary
negative binomial search retried 45 logarithms without seeding. No case
required more than 192 fractional bits. Each evaluated score rebuilds its
histogram from the sample. Reuse a histogram before considering a native
implementation. There is no production performance claim here.

## Reproduction

From the repository root with Boost headers on the include path, use

```sh
g++ -std=c++17 -O2 -fno-fast-math -ffp-contract=off -IunivariateML-cpp/include \
    dev/validation/rounding/count_baseline.cpp -o /tmp/count_baseline
cd dev/validation/rounding
nice -n 10 python3 -m unittest discover -p 'test_count*.py'
nice -n 10 python3 check_count_fit.py /tmp/count_baseline --output /tmp/count_fit.jsonl
```

The run used the ordinary fitters at 33ad9a177, GCC 14.2.0, Linux x86-64,
Xeon Platinum 8573C, round-to-nearest, CPython 3.12.14 and mpmath 1.3.0.
The [driver](count_baseline.cpp) calls the package routines including
their likelihood work. Python measures only coefficient work. Timing
arrays give median and nearest-rank p95 in nanoseconds over 21 repetitions
after one warmup, excluding I/O. The numerical control time is a single
call at both precisions. Scheduling noise can affect short runs.
The [harness](check_count_fit.py) records the native call and Python
stages separately, without an end-to-end binding measurement.
Each input digest covers the ASCII family name, sample length and decimal
counts joined by single spaces, with no newline. Words are hexadecimal
IEEE binary64. Work counters come from a separate untimed run.
