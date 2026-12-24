# What can fitted spacings protect?

[Empirical CDF fit](cdf-fit.md) · [Earlier stress tests](cdf-stress.md) · [Row and numerical checks](check_spacings.py) · [Pilot failures and exact attainment](pilot.md)

Written proofs for iid observations. Sections 1–3 concern continuous laws on the line with the usual density versions in the family examples. Section 4 also works with atoms. These are restrictions on the optimization problem. The [original ledger](coverage.csv) still describes unrestricted likelihood.

## 1. Sharp floors for the entire local experiment

For ordered data $x_1<\cdots<x_n$ write $D(Q)$ for the successive differences in
$$
 0,F_Q(x_1),\ldots,F_Q(x_n),1.
$$
Require both ends to be at least $b_n$ and all interior differences at least $e_n$, with nonnegative floors. Use the [intrinsic conventions](intrinsic.md), including common versions and measurable majorants.

**Theorem.** Under (U-S), for any fixed $M>0$, the probability that **every** $Q\in B_{M/\sqrt n}(P)$ passes tends to
$$
 \exp(-2\beta-\lambda),\qquad nb_n\to\beta,\quad n^2e_n\to\lambda
$$
with infinite limits allowed. Adding the KS band $K_n(Q)\le\tau_n=\sqrt{\log(n+1)/n}$ gives the same limit by $K(P,Q)\le H(P,Q)$ and DKW. Thus preservation with probability tending to one holds exactly for $b_n=o(n^{-1})$ and $e_n=o(n^{-2})$. For example take $n^{-2}$ and $n^{-3}$ respectively. Using $n^{-2}$ everywhere excludes truth with limiting probability $1-e^{-1}$.

**Interval lemma.** Under (U-H), uniformly over the ball and every closed interval $I$ containing at least one observation with $P(I)>0$ (rays included),
$$
 \left|\sqrt{Q(I)/P(I)}-1\right|=o_P(1).
$$
Under (U-S) the downward error alone is $o_P(1)$.

**Proof.** For an orthonormal tangent basis $u_j$ put $A=\sum_j u_j^2/p$ on $S=\{p>0\}$ and zero elsewhere. Then $PA=\dim T$. The projected doubled root has norm at most $2M/\sqrt n$. By Cauchy–Schwarz and the squared residual envelope, simultaneously on the ball
$$
 (\sqrt q-\sqrt p)^2d\mu\le (2M^2/n)A\,dP+dR_n,\qquad R_n(\mathbb R)=o(1/n).
$$
For (U-S) restrict the left side to $S$. For fixed $0<\eta<1$, split at $A=n\eta^2/(4M^2)$. Integrability bounds the display by $\eta^2dP/2+d\xi_n$ with $\xi_n(\mathbb R)=o(1/n)$. By the reverse triangle inequality on $I$, any violation by more than $\eta$ requires
$\xi_n(I)>\eta^2 P(I)/2$. For the downward error use $Q(I)\ge Q(I\cap S)$.

Enlarge each offending interval slightly to an open interval with rational or infinite endpoints retaining the strict inequality, by continuity from above. The union of all such open intervals has $P$-mass at most $4\xi_n(\mathbb R)/\eta^2$. Indeed in any finite collection discard redundant intervals preserving the union. Multiplicity is at most two since among three sharing a point the leftmost and rightmost together cover the third (or one contains the others). Sum the strict inequalities and take a countable increasing limit of finite unions. The probability any observation hits this deterministic set is $o(1)$ by a union bound. This proves the lemma even for intervals chosen after seeing the data.

**Proof of theorem.** At truth the probability integral transform gives uniform order statistics, including for flat portions of the CDF. The spacings are uniform on the simplex, so translating by the floors gives exact success probability
$$
 [1-2b_n-(n-1)e_n]_+^n .
$$
This bounds whole-ball success from above. By the lemma a lower bound is the same expression with both floors divided by $(1-\eta)^2$, minus $o(1)$. Take limits then send $\eta$ to zero. Necessity without assuming rate limits follows directly from the upper bound. The [CDF theorem](cdf-fit.md) therefore transfers under its remaining assumptions, including the comparison of high likelihood sets.

**Why the envelope matters.** On $[0,1]$ take uniform truth and $1+t(2x-1)$ for small positive $t$, also allowing deletion of any interval of length $t^3$ followed by renormalization. Taylor expansion of the undeleted root gives doubled tangent $2x-1$. Deletion costs $O(t^{3/2})$ in root norm and renormalization costs $O(t^3)$, uniformly. Hence $H\asymp t$ and individual normal errors are $o(H)$. With $t=c/\sqrt n$ for sufficiently small fixed $c$, all variants lie in the ball. The simplex formula gives probability tending to one of an interior gap shorter than $t^3$. Delete an interval covering it. Every positive interior floor fails for some local trial. Ordinary norm tangency alone cannot give the lemma.

## 2. A finite-sample bound for 31 of the 32 local-only settings

**Theorem.** Fix distinct data, $n\ge20$, and impose the KS band above and two positive end floors $b$. For the following rows the likelihood is bounded above whenever feasible. No interior floor is needed. Holds have their ordinary admissible values. The regularity conditions in the ledger describe truths. Trial shapes can enter the singular regimes.

| Family | Rows | Bounded | Main argument |
|---|---:|---:|---|
| fpareto, pareto3, pareto4 | 13 + 2 + 5 | 20 | Log distance from the lower edge |
| nsbeta | 7 | 7 | Log odds between both edges |
| genbeta | 4 | 3 | Fixed shape1 or shape3 |
| fatigue | 1 | 1 | Normal transform and a median cut |

**Common lemma.** Write $z_i=T(x_i)$ for a smooth increasing transformation with positive derivative taking the fitted law to a smooth log-concave density $g$ on an interval, CDF $G$, survival $\bar G$. The end floors place all data inside the support. Put $L=\log(1/b)$ and $\Delta=1-2/n-2\tau_n>0$. The inequalities
$i/n-\tau_n\le G(z_i)\le(i-1)/n+\tau_n$
give $G(z_{n-1})-G(z_2)\ge\Delta$. Then
$$
 g(z_i)\le\frac{2L}{z_n-z_1},\qquad
 z_n-z_1\le (1+2L/\Delta)(z_{n-1}-z_2).
$$
Indeed $\log G$ and $\log\bar G$ are concave. The ratio $G(z)/g(z)$ is increasing by integrating $g(z-v)/g(z)$ over $v>0$ using log concavity, and the survival ratio is decreasing by reflection. For $z_i$ in the right half, the tangent to $\log G$ at $z_i$ evaluated at $z_1$ gives $g(z_i)(z_i-z_1)/G(z_i)\le L$. Use survival in the left half. For the second bound, the central increment of $\log G$ is at least $\Delta$, so its secant slope on the left outer gap is at least $\Delta/(z_{n-1}-z_2)$. Its increment there is at most $L$. Reflect for the right gap.

Consequently bounded distortion $\sup T'/\inf T'$ on the data range bounds every $g(z_i)T'(x_i)$ by $2L$ times that distortion divided by the sample range. All bounds may depend on the data and $n$. For the first three groups positive floors on **all** spacings alone also suffice for $n\ge4$ in the covered masks, taking $\Delta=(n-3)e$ for interior floor $e$.

* **GB2 group.** For $T(x)=\log(x-l)$ the transformed law is affine logit beta, with log density before affine change $az-(a+c)\log(1+e^z)+\mathrm{const}$ for positive shapes. If $l\uparrow x_1$, the transformed span diverges while the central span stays bounded, impossible. Away from contact the distortion $(x_n-l)/(x_1-l)$ is bounded.
* **nsbeta.** Use $T(x)=\log((x-l)/(u-x))$, again logit beta. Both terms contribute nonnegative increments. The central span stays bounded and either edge contact makes the full span diverge. Away from both contacts the two summands of $T'=1/(x-l)+1/(u-x)$ each have bounded distortion, hence so does their sum.
* **genbeta.** Write $X=sV^{1/p}$ with $V\sim\mathrm{Beta}(a,c)$, in order $(a,c,p,s)$ for shape1, shape2, shape3, scale. If $c\ge1$, $\log X$ has concave log density $apz+(c-1)\log(1-\exp(p(z-\log s)))+\mathrm{const}$. For $c<1$ use $T(x)=\mathrm{logit}((x/s)^p)$, again logit beta. With $h=\log(s/x)$,
  $$
  \frac1{xh}\le T'(x)=\frac{p}{x(1-e^{-ph})}\le\frac{p+1/h}{x}.
  $$
  Away from $s=x_n$ distortion is at most $(x_n/x_1)\log(s/x_1)/\log(s/x_n)$ by concavity of $1-e^{-v}$. Along contact with bounded $p$, the upper derivative bound keeps the central span bounded while integrating the lower bound forces the full span to diverge. Thus any unbounded sequence needs a subsequence with $s\to x_n$ and $p\to\infty$. Fixed $a>0$ excludes this too. The increasing tilt $(1-v)^{c-1}$ relative to Beta$(a,1)$ gives $F(x_1)\le(x_1/s)^{pa}\to0$, contradicting the floor.
* **fatigue.** The standard normal transform is $T(x)=A\sqrt{x-l}-B/\sqrt{x-l}$ with $A,B>0$. Away from contact distortion is at most $((x_n-l)/(x_1-l))^{3/2}$. If $l\uparrow x_1$, all $z_i$ stay bounded by the end floors. The difference $z_n-z_2$ bounds $A$, then bounded $z_1$ forces $B\to0$. Thus $\liminf z_2\ge0$, impossible since $F(x_2)\le1/n+\tau_n<1/2$.

## 3. Almost perfect spacings and infinite supremum

**Counterexample inside the ledger.** For fully free genbeta take $x_i=i/n$, fix $n\ge20$ and let
$$
 p\to\infty,\qquad a=1/p,\qquad c=n/p,\qquad s=\exp(1/p^2).
$$
On $(0,s)$ the density is
$$
 f_p(x)=\frac{p}{s\,\mathrm B(1/p,n/p)}
 \left(1-(x/s)^p\right)^{n/p-1}.
$$
The prefactor tends to $n/(n+1)$ by $t\Gamma(t)\to1$. At every $x_i<1$ the remaining factor tends to one. At $1$ it is asymptotic to $p$ since $1-e^{-1/p}\sim1/p$ and $(\log p)/p\to0$. Hence the product diverges.

Yet $F_p(x_i)\to i/(n+1)$ **even at the maximum**. For $p>n$ the integrated excess of the factor over one up to $1$ is between zero and
$$
 \int_0^1\frac{(x/s)^p}{1-(x/s)^p}\,dx
 \le -\frac1p\log(1-s^{-p})=O((\log p)/p),
$$
using $dx=x\,d((x/s)^p)/(p(x/s)^p)$ and $x\le1$. Thus $K_n\to1/(n+1)<\tau_n$ and every spacing tends to $1/(n+1)$. **Any spacing acceptance set containing a neighborhood of the equal vector admits this escape.** This includes arbitrarily tight fixed tolerances at each sample size.

For nearby ordered data replace $s$ by $x_n\exp(1/p^2)$ and work in units of $x_n$. The limiting CDF values become $nx_i/((n+1)x_n)$ and likelihood acquires the fixed factor $x_n^{-n}$. Strict slack persists on an open set of samples of positive probability under a regular truth with scale above one and shape2 above two. The probability can vanish with $n$, consistent with pointwise localization. The limiting law has an atom at the maximum, approached by concentrating mass just beyond it.

The [numerical check](check_spacings.py) keeps the leading power in log coordinates when the incomplete beta argument underflows. For $n=20$ the target spacing is $1/21$.

| Power | Largest absolute spacing error | Density at maximum | Total log likelihood |
|---:|---:|---:|---:|
| 100 | 0.02859 | 38.17 | 2.772 |
| 10,000 | 0.0008691 | 9,350.45 | 8.216 |
| 10,000,000 | 0.000001535 | 9,523,502.99 | 15.142 |

**Small family-specific repair.** Add $p\le n$ to the KS and end constraints. Section 2 now bounds the last row as well. At ordinary regular truths the [chart recovery argument](recovery.md) places representatives of the whole shrinking ball in a fixed bounded power neighborhood eventually. This restriction therefore preserves the same local laws.

## 4. A general repair using the pilot twice

Assume (U-S) with common versions and a measurable fitted pilot $\widetilde Q_n$ with $\sqrt n H(P,\widetilde Q_n)=O_P(1)$. For example use the [minimum KS pilot](cdf-fit.md#1-a-pilot-without-knowing-the-cuts) under the finite-cut bound. Fix any $C>1$, say two. Optimize total likelihood subject to
$$
 K_n(Q)\le\max(\tau_n,K_n(\widetilde Q_n)),\qquad
 q(X_i)\le C\widetilde q_n(X_i)\quad(1\le i\le n).
$$

**Theorem.** The pilot is feasible and the product is bounded by $C^n\prod_i\widetilde q_n(X_i)$ on every sample with finite density versions. With probability tending to one the KS radius equals $\tau_n$, the pilot has positive sample likelihood, and every trial in any fixed root-$n$ ball passes. Under the remaining [CDF likelihood theorem](cdf-fit.md) assumptions this retains the same high likelihood sets with probability tending to one, hence the same local comparison and limit results. No spacing floors are needed.

**Proof.** For a fixed ball radius $M/\sqrt n$, the bound in Section 1 on $S$ gives pointwise
$$
 \sup_Q|\sqrt{q/p}-1|^2\le (2M^2/n) A + E_n,\qquad PE_n=o(1/n)
$$
with the supremum over that ball and a common measurable majorant. Now $nP(A>\epsilon n)\to0$ by integrability. A union bound and Markov's inequality give
$$
 \max_{i\le n}\sup_Q|\sqrt{q(X_i)/p(X_i)}-1|=o_P(1).
$$
Enlarge the fixed radius to capture the pilot with arbitrarily high probability using tightness. On the event of errors at most $\eta<1$, the pilot is positive on the sample and every ratio to it is bounded by $((1+\eta)/(1-\eta))^2$. Choose $\eta$ small enough for $C$. The KS conclusion follows by DKW and $K\le H$. Finally the original band localizes all trials within one log unit of truth to a tight root-$n$ ball under the stated likelihood assumptions. The cap retains that entire set with probability tending to one. This proof uses the same data twice and needs no independence between pilot and sample.

**Implementation boundary.** If pilot likelihood is zero the product bound forces all feasible products to be zero. Return the pilot in that case. For the countable construction in the CDF note take the pilot from the same list and use the first feasible entry within $1/n$ of the finite log supremum over the list when positive. The enlarged-ball approximation proof there applies unchanged. This gives a measurable asymptotic comparison with the full constrained problem. Existence of an exact optimizer, uniqueness, numerical conditioning and uniform guarantees over changing truths remain separate questions. The cap depends on common density versions and is invariant under a common change of dominating measure with positive finite conversion factors at the observations.

**Decision.** Use the two end floors for a simple CDF-only bound on the 31 rows. For a single rule across models with a root-$n$ pilot, use the pilot cap. Interior floors have a sharp local theory, but they add no rows to this boundedness result.
