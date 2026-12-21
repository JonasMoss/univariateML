# Size ties: all-free binomial and Conway–Maxwell–binomial

21 December 2026 · [issue 77](https://github.com/JonasMoss/univariateML/issues/77) · [audit, open count regimes](../2026-12-21-uniqueness-audit.md#open-count-regimes)

Neither regime is closed. Results:

- **Proved.** An integer sample with an integer mean has a unique all-free binomial fit.
- **Proved.** A binomial tie between sizes $N<N'$ is equivalent to a finite arithmetic condition and one exact linear program. Only the primes up to $N'$ enter. Unique factorization is enough, so Schanuel is not used anywhere in this note.
- **Computer-checked, exact.** No integer sample of any length has equal profiled binomial likelihoods at two sizes $N<N'\le120$. This holds whether or not the two sizes are global maxima.
- **Proved.** If both fitted `cmb` laws are rational, a `cmb` size tie is a coincidence between the two laws alone: they need equal means and equal entropies, prime by prime. The sample then enters only through linear equations.
- **Computer-checked.** No two of 12,584 rational `cmb` laws at different sizes have equal mean and entropy. The laws have sizes up to 12, integer $\nu\in[-3,4]$, and odds $r/s$ with $r,s\le15$. There are 2,514 cross-size pairs with equal means, and Arb balls separate their entropies.
- **Open.** Binomial ties with larger size at least 121, and `cmb` ties outside the rational grid.

## Binomial

Let a sample have relative frequencies $f_x$, mean $\mu$ and maximum $m\le N$. Write $t=N-\mu$ and $t'=N'-\mu=t+D$ with $D=N'-N$. The profiled per-observation log likelihood is
$$
\ell(N)=E\log\binom NX+\mu\log\mu+t\log t-N\log N .
$$

### Theorem 1 (prime expansion)

For a prime $q$ and a positive rational $r$, let $v_q(r)$ be the $q$-adic valuation. Then
$$
\ell(N')-\ell(N)=\sum_q c_q\log q,
$$
$$
c_q=E\bigl[v_q\tbinom{N'}X-v_q\tbinom NX\bigr]+Nv_q(N)-N'v_q(N')+t'v_q(t')-tv_q(t).
$$
Every $c_q$ is rational. The logarithms of the primes are linearly independent over $\mathbb Q$ by unique factorization. So $\ell(N)=\ell(N')$ holds exactly when $c_q=0$ for every prime $q$. `check.py` tests the expansion against floating-point values on 40 random histograms.

### Theorem 2 (reduction)

Put $K=N-X\in[0,N]$ and $P_D(k)=(k+1)\cdots(k+D)$. Then $\binom{N'}x/\binom Nx=P_D(N)/P_D(N-x)$. Write $t=A/b$ in lowest terms and $A'=A+bD$, so that $t'=A'/b$. Let $\alpha_q,\alpha'_q,\beta_q$ be the valuations of $A,A',b$. The tie is then equivalent to $EK=t$ together with
$$
E\,v_q(P_D(K))=\tau_q:=c_q^0+B_q-t\alpha_q+t'\alpha'_q-D\beta_q\qquad\text{for every prime }q,
$$
where $c^0_q=v_q(P_D(N))$ and $B_q=Nv_q(N)-N'v_q(N')$. Consequences:

1. $A$, $A'$ and $b$ have no prime factor above $N'$. For such $q$ the left side and $c^0_q+B_q$ vanish. Since $\gcd(A,b)=1$ and $\gcd(A,A')\mid D<q$, at most one of $\alpha_q,\alpha'_q,\beta_q$ is positive, which makes $\tau_q\ne0$.
2. $\tau_q$ lies in $[m_q,M_q]$, the range of $v_q(P_D(k))$ over $0\le k\le N$. This bounds $\beta_q\le(c^0_q+B_q-m_q)/D$, so $b$ ranges over a finite set, and $A<bN$.
3. Fix $(A,b)$. The tie is then a feasibility problem over $\mathbb Q$ for a law of $K$ under linear equations. A rational solution, scaled by a common denominator, gives an integer histogram.

So for each pair $N<N'$ the question is finite. Typically $b$ is astronomically large because $B_q$ is of order $N$, so `check.py` does not list $A<bN$. It runs a depth-first search over the valuations instead. The primes go in decreasing order of $|c^0_q+B_q|$. Each choice of valuation confines $t$ to an interval. A branch is cut when the largest reachable $A$ or $A'$ falls below $bt$ or $b(t+D)$. Floats are used only for pruning and are widened by a relative $10^{-9}$. Every leaf is rechecked in exact rationals, including the smoothness in item 1. On relaxed ranges $[m_q-s,M_q+s]$ with $s=1,2$, the search returns the same 32 candidates as direct enumeration of all $A<bN$.

**Computer-checked.** For every pair $2\le N<N'\le120$ (7,021 pairs), no $(A,b)$ satisfies the per-prime ranges, so no linear program is needed. No integer sample, of any length and with or without underdispersion, has equal profile heights at two sizes up to 120. A global tie therefore needs a larger size of at least 121.

### Theorem 3 (integer mean gives a unique fit)

Let the sample be integer-valued with $\mu\in\mathbb Z$. Then the all-free binomial maximizer is unique whenever it exists.

*Proof.* Constant samples are unique, and $v\ge\mu>0$ has no finite maximizer. So assume $0<v<\mu$. By [§4 of the peaks report](../2026-11-29-binom-peaks-theory-report.md#4-sufficient-conditions-and-small-samples), an integer mean leaves at most one zero of the forward difference. The maximizers are then one size or two adjacent sizes $N,N+1$. Suppose there is an adjacent tie. Here $D=1$ and $b=1$, so $t+1=A'$. Take a prime $q\mid N+1$. Then $c^0_q+B_q=-Nv_q(N+1)$, $m_q=0$ and $\beta_q=0$, so $\tau_q\ge0$ gives $(t+1)\alpha'_q\ge Nv_q(N+1)+t\alpha_q\ge Nv_q(N+1)$. Hence
$$
t+1=A'\ge\prod_{q\mid N+1}q^{\alpha'_q}\ge(N+1)^{N/(t+1)}\ge N+1,
$$
using $t+1=N+1-\mu\le N$. This contradicts $t+1\le N$. $\square$

### Adjacent ties in general (structure, not a proof)

Take $D=1$ and $s=t+1$, and run Theorem 2 prime by prime:

- Each prime of $N$ divides exactly one of $A,b$. It has $\beta_q\in[Nv_q(N)-L_q,\,Nv_q(N)]$ or $(s-1)\alpha_q\in[Nv_q(N)-L_q,\,Nv_q(N)]$, where $L_q=\lfloor\log_q(N+1)\rfloor$.
- No other prime divides $A$ or $b$.
- $A'=A+b$ contains every prime of $N+1$ with $s\alpha'_q\in[Nv_q(N+1),\,Nv_q(N+1)+L_q]$.
- Any other prime $q\le N+1$ divides $A'$ with $s\alpha'_q\le L_q$, and $K+1$ avoids multiples of any prime that divides none of these numbers.

An adjacent tie therefore needs a solution of the $S$-unit equation $A+b=A'$ in which $\operatorname{rad}(Ab)\mid N$. Here $A'$ is about $(N+1)^{N/s}$, while its radical is at most $(N+1)\prod_{q\le(N+1)^{1/s}}q$. The equation $b=1$ is the integer-mean case excluded above. The size relations alone are consistent, with $\log n_b/\log(N+1)\approx1/s$ for the part $n_b$ of $N$ placed in $b$. Under the abc conjecture, solutions with $N$ large are impossible. That is a heuristic. abc is not available here, and the effective linear-forms-in-logarithms bounds are far too weak to give a proof.

## Conway–Maxwell–binomial

At size $N\ge2$, $\pi_k\propto\binom Nk^{\nu}\theta^k$ on $0,\dots,N$ is a minimal two-parameter exponential family. If the empirical point $(EX,E\log\binom NX)$ is interior, the fit at $N$ is the unique moment-matching law $\pi^N$. Its height is
$$
E_f\log\pi^N_X=E_{\pi^N}\log\pi^N_K=-H(\pi^N).
$$

### Proposition 4 (rational fits)

Suppose the fits $\pi^N$ and $\pi^{N'}$ both have rational probabilities, for example with integer $\nu$ and rational odds. Then rational frequencies $f$ on $[0,N]$ give a tie between the two sizes if and only if all three of the following hold.

1. $E_{\pi^N}K=E_{\pi^{N'}}K=E_fX$.
2. $h_q(\pi^N)=h_q(\pi^{N'})$ for every prime $q$, where $h_q(\pi)=-\sum_k\pi_kv_q(\pi_k)$. Then $H=\sum_qh_q\log q$.
3. For every prime $q$, $E_fv_q\binom NX=E_{\pi^N}v_q\binom NK$ and $E_fv_q\binom{N'}X=E_{\pi^{N'}}v_q\binom{N'}K$.

Condition 3 is moment matching at each size, and condition 2 is equality of the two heights $-H$. Each is an equality between sums of $\mathbb Q$-multiples of $\log q$, so it holds prime by prime. So conditions 1 and 2 concern only the two laws, and the sample enters linearly through conditions 1 and 3. The `nu = 0` or `nu = 1` construction suggested for this search therefore reduces to finding two rational laws at different sizes with the same mean and the same entropy.

**Computer-checked.** `check.py` enumerates sizes $2\le N\le12$, $\nu\in\{-3,\dots,4\}$ and coprime odds $r/s$ with $r,s\le15$. That gives 12,584 laws and 2,514 cross-size pairs with exactly equal means. Arb balls at 200 bits separate the entropies of every one of these pairs. So no tie with rational fits occurs in this grid, before any linear program or global comparison. A float-only screen over the wider grid of sizes up to 16, $\nu\in[-3,5]$ and $r,s\le25$ (53,865 laws) also found no candidate. That screen is numerical only.

The rational route looks hard. Take a prime $q$ that divides the integer normalizer of $\pi^N$ but none of the weights. For such a prime, $h_q$ is the integer $v_q(Z)$. The two laws must therefore share those primes with matching valuations, or cancel them through the binomial coefficients at $N'$.

## Open

- **Binomial.** Ties whose larger size is at least 121, including adjacent ones. Those reduce to the $S$-unit equation above. No general nonexistence proof is known, and no tie has been found.
- **`cmb`.** Ties with rational fits outside the grid, and ties with irrational fits. The last class is a transcendence question. It is not settled here, with or without Schanuel.
- **Global optimality.** No equal-height pair was found, so it was never reached for either family.

## Reproduction

```sh
d=dev/research/evaluations/2026-12-21-size-ties
python3 $d/check.py            # N' <= 60 and the cmb grid, about 10 s
python3 $d/check.py 120 2 60   # README range in four chunks, about 4 minutes in total:
python3 $d/check.py 120 60 90  #   N in [2,60), [60,90), [90,105), [105,120)
python3 $d/check.py 120 90 105
python3 $d/check.py 120 105 120
```

The archived output of the four chunks is [run120.log](run120.log). `check.py` needs only the standard library, plus python-flint for the Arb entropy comparison. Without it the script falls back to mpmath and labels that part numerical.
