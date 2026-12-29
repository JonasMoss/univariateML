# Global derivative bounds for slash uniqueness

[Issue #125](https://github.com/JonasMoss/univariateML/issues/125) concerns
the midpoint bounds in [`concave_box`](../../../univariateML-cpp/include/cppunivariate/distributions/slash/uniqueness.hpp).
For every real standardized residual $z$, the three entries returned by
`curvature` in exact form satisfy

$$
|A'(z)|\le \tfrac12,\qquad |B'(z)|\le 1,\qquad |C'(z)|\le \sqrt{10}.
$$

The proof compares power series coefficient by coefficient. Multiplying by
$z$ or dividing by $z$ removes odd powers. For each odd derivative we use
both comparisons, then multiply the bounds to eliminate $z$.

## The Hessian

Write $t=\log\sigma$, $z=(x-\mu)e^{-t}$ and $r=z^2/2$. Up to a constant
the log likelihood of one observation is $h(z)-t$, with

$$
h(z)=\log\frac{1-e^{-r}}{r},\qquad
A=h'',\quad B=h'+zh'',\quad C=-zB.
$$

The Hessian in $(\mu,t)$ is

$$
\begin{pmatrix}e^{-t}&0\\0&1\end{pmatrix}
\begin{pmatrix}A&B\\B&-C\end{pmatrix}
\begin{pmatrix}e^{-t}&0\\0&1\end{pmatrix}.
$$

At zero the logarithm's argument extends analytically as
$\int_0^1 e^{-rs}\,ds$. Thus $h=-z^2/4+z^4/96+O(z^8)$,
$A'(0)=C'(0)=0$ and $B'(0)=-1$.

For $z\ne 0$ put $q=1/(e^r-1)$. Then $h'=zq-2/z$ and

$$
A=2/z^2+q-z^2q(1+q),\qquad B=2zq-z^3q(1+q).
$$

Use $dq/dr=-q(1+q)$ and clear the common denominator with
$P=(e^r-1)^3$. Setting $U=e^{2r}-e^r$, $V=e^{2r}+e^r$ and
$W=(e^r-1)^2$ gives

$$
\begin{aligned}
a &= z^3 P A' = -4P-12r^2 U+8r^3 V,\\
b &= P B'     = 2W-10r U+4r^2 V,\\
c &= P C'/z   = -4W+12r U-4r^2 V.
\end{aligned}
$$

## Five comparisons

Use $F_n=n![r^n]F$ with negative indices set to zero. Write $p_n=P_n$.
All $p_n$ are nonnegative since $P$ is a cube of a series with nonnegative
coefficients. We will prove for all integers $n\ge 0$ that

$$
\begin{aligned}
|a_n|&\le n(n-1)p_{n-2}, & |a_n|&\le 2n p_{n-1},\\
|b_n|&\le p_n,\\
|c_n|&\le 2p_n, & 2(n+1)|c_n|&\le 5p_{n+1}.
\end{aligned}
$$

Multiply by $r^n/n!$ and sum. All the series converge absolutely, and
$r>0$. The last comparison bounds the coefficient of degree $n+1$ in
$2rc$ by that in $5P$, with both constant terms zero. We obtain

$$
|a|\le r^2P,\quad |a|\le 2rP,\quad |b|\le P,\quad
|c|\le 2P,\quad |2rc|\le 5P.
$$

Dividing by $P>0$ and using $z^2=2r$ gives

$$
|A'/z|\le 1/4,\quad |zA'|\le 1,\quad |B'|\le 1,\quad
|C'/z|\le 2,\quad |zC'|\le 5.
$$

In particular $|A'|^2\le 1/4$ and $|C'|^2\le 10$, as claimed.

### Degrees 0 through 31

For a polynomial $\sum_k d_k e^{kr}$ in $e^r$, the scaled coefficient is
$\sum_k d_k k^n$ with $0^0=1$. Multiplication by $r^j$ replaces $F_n$ by
$n(n-1)\cdots(n-j+1) F_{n-j}$ for $n\ge j$ and by zero otherwise.
The [integer check](2026-12-29-slash-curvature.py) applies these rules
directly to the displayed formulas for $a,b,c$. Every zero denominator
has zero numerator. The other ratios have the following exact maxima.

| Ratio | Maximum | Degrees $n$ |
|---|---|---|
| $\lvert a_n\rvert/(4n(n-1)p_{n-2})$ | $1/4$ | 5, 6 |
| $\lvert a_n\rvert/(2n p_{n-1})$ | $69/86$ | 8 |
| $\lvert b_n\rvert/p_n$ | $1$ | 3 |
| $\lvert c_n\rvert/p_n$ | $2$ | 3 |
| $2(n+1)\lvert c_n\rvert/p_{n+1}$ | $5992/1311$ | 11 |

Run from the repository root with Python 3 and its standard library.

```sh
python3 dev/research/evaluations/2026-12-29-slash-curvature.py
```

### All degrees from 32 onward

For $m\ge5$,

$$
\tfrac12 3^m\le p_m=3^m-3\cdot2^m+3\le 3^m
$$

since $3(2/3)^5<1/2$. For $n\ge32$ we have
$n^3(2/3)^n<1/10$. Indeed $10\cdot32^3\cdot2^{32}<3^{32}$ and the
ratio of successive terms is at most $(2/3)(33/32)^3<1$.

Now $0\le U_m,W_m\le2^m$ and $0\le V_m\le2^{m+1}$ for $m\ge0$.
Bounding the falling factorials by powers of $n$ gives

$$
\begin{aligned}
|a_n| &\le 4\cdot3^n+(3n^2+2n^3)2^n < 5\cdot3^n,\\
\max(|b_n|,|c_n|) &\le (4+6n+2n^2)2^n
 \le 3n^2 2^n < \frac{3}{10n}3^n.
\end{aligned}
$$

The two proposed upper bounds on $|a_n|$, divided by $3^n$, are at
least $n(n-1)/18$ and $n/3$ respectively. Both exceed 5. The second
line gives $|b_n|,|c_n|<p_n$ and $2(n+1)|c_n|<3^n<5p_{n+1}$.
This proves all five comparisons.

## Application to the fitter

At each observation the corner residuals enclose $z$ throughout the
rectangle of location and positive scale. For an interval with midpoint
$u$ and radius $\rho$, the mean value theorem gives
$|A(z)-A(u)|\le\rho/2$, and similarly for $B,C$ with factors $1,\sqrt{10}$.
The code retains the larger factors $0.75,2.9,9.2$.

For an interval with $m=\min |z|\ge 6$, the code uses a tail bound.
Since $e^{18}>1000$ by the first four terms of its series,

$$
q\le q(1+q)=\frac{e^{-r}}{(1-e^{-r})^2}\le 1.01e^{-r}.
$$

The functions $s^j e^{-s^2/2}$ decrease for $s\ge6$ and $j=0,1,3$.
The formulas for $A,B,C$ therefore give, with $d=1.01e^{-m^2/2}$,

$$
A\le 2/m^2+d,\qquad |B|\le(2m+m^3)d,\qquad
C=z^2q\big(z^2(1+q)-2\big)\ge0.
$$

Let $L$ bound $\sum A$ from above, $M$ bound $|\sum B|$ from above,
and $S$ bound $\sum C$ from below. At held scale, $L<0$ gives strict
concavity in location. With both parameters free, $L<0$, $S>0$ and
$-LS>M^2$ make the summed Hessian negative definite everywhere in the
rectangle. This rules out two maximizers there. Excluding the rest of
the parameter space requires the fitter's separate likelihood comparison.

### Evaluation near zero

The slope bounds refer to the exact functions. The midpoint calculation
uses $E=1/r-q$ and $D=-dE/dr$ (called `V` in the code), so
$A=-E+z^2D$, $B=z(-2E+z^2D)$ and $C=-zB$. For $0\le r<1/20$ the
code truncates the following series just before the last displayed term
on each line.

$$
\begin{aligned}
E&=\tfrac12-r/12+r^3/720-r^5/30240+r^7/1209600-\cdots,\\
D&=1/12-r^2/240+r^4/6048-r^6/172800+\cdots.
\end{aligned}
$$

The coefficients follow by series division. To bound the remainders, take
the logarithmic derivative of Euler's product for $\sinh(r/2)/(r/2)$ to get

$$
E=\tfrac12-2r\sum_{k\ge1}\frac1{r^2+4\pi^2 k^2}.
$$

Expand each denominator by a geometric series. The resulting terms
alternate and decrease in magnitude, including after differentiation
since even then each successive ratio in magnitude is at most
$3r^2/(4\pi^2 k^2)<1$. The series and their derivatives converge uniformly
here by comparison with a geometric series times $k^{-2}$. The first
omitted terms thus bound the truncation errors by $10^{-15}$ and
$10^{-13}$ respectively. Since $z^2\le 1/10$, each of the three
entries has truncation error below $2\cdot10^{-14}$.

These results cover the derivatives, the tail inequalities and the series
truncation in real arithmetic. Floating-point evaluation, summation and
the outer likelihood comparison still use numerical allowances. The proof
does not certify their rounding errors.
