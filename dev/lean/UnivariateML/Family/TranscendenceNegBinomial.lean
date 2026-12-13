module

public import UnivariateML.Family.NegBinomial
public import UnivariateML.Generic.Schanuel
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Positivity
import Mathlib.Tactic.Ring

set_option linter.style.header false

/-!
# Negative-binomial stationary heights

At a positive score root the logarithm s = log (1 + mean / a) is a rational
function of the shape a. If the ordinary likelihood were algebraic, then
s, n a s and both exponentials would be algebraic over ℚ(a). Real Schanuel
would make the ratio n a rational, contradicting transcendence of a.

## Deviations

The arithmetic conclusions assume real Schanuel explicitly. We treat
positive-total samples and finite positive stationary shapes. The optimized
face result covers the overdispersed branch of the growing-size beta-binomial
limit, where the negative-binomial maximum is attained.
-/

@[expose] public section

open Real Set IntermediateField

namespace UnivariateML.NegBinomial

variable {n : ℕ} {x : Fin n → ℕ} {a : ℝ}

/-- Ordinary profile likelihood with the only non-rational factor separated. -/
theorem exp_profile_eq (hn : 0 < n) (hm : 0 < mean x) (ha : 0 < a) :
    exp (profile x a) =
      (∏ i, ∏ j ∈ Finset.range (x i), (a + j)) *
      (1 - prob x a) ^ (∑ i, x i) / (∏ i, ((x i).factorial : ℝ)) *
      exp (-(n * a * log (1 + mean x / a))) := by
  have hp : 0 < 1 - prob x a := sub_pos.mpr (heldSize hn hm ha).1.2
  have hl : log (prob x a) = -log (1 + mean x / a) := by
    rw [← log_inv]
    congr 1
    unfold prob
    field_simp
  have ht : total x = ((∑ i, x i : ℕ) : ℝ) := by simp [total]
  unfold profile logLik constant
  rw [hl, ht, mul_neg, exp_sub, exp_add, exp_add, exp_nat_mul, exp_log hp,
    exp_sum, exp_sum]
  have hj (j : ℕ) : exp (log (a + j)) = a + j := exp_log (by positivity)
  have hf (k : ℕ) : exp (log (k.factorial : ℝ)) = k.factorial :=
    exp_log (by exact_mod_cast Nat.factorial_pos k)
  simp_rw [exp_sum, hj, hf]
  ring

/-- The score equation expresses the logarithm in the shape field. -/
theorem log_eq_reciprocalSum_div (hn : 0 < n) (hs : score x a = 0) :
    log (1 + mean x / a) = reciprocalSum x a / n := by
  rw [eq_div_iff (by positivity : (n : ℝ) ≠ 0), mul_comm]
  exact (sub_eq_zero.mp hs).symm

private theorem mean_mem (K : IntermediateField ℚ ℝ) (x : Fin n → ℕ) : mean x ∈ K :=
  K.div_mem (sum_mem fun i _ ↦ K.natCast_mem (x i)) (K.natCast_mem n)

private theorem log_mem (K : IntermediateField ℚ ℝ) (hn : 0 < n)
    (hs : score x a = 0) (haK : a ∈ K) : log (1 + mean x / a) ∈ K := by
  rw [log_eq_reciprocalSum_div hn hs]
  unfold reciprocalSum
  exact K.div_mem (sum_mem fun i _ ↦ sum_mem fun j _ ↦
    K.inv_mem (K.add_mem haK (K.natCast_mem j))) (K.natCast_mem n)

/-- An algebraic stationary shape would give a nonzero algebraic logarithm
with algebraic exponential. Only the rank-one consequence of Schanuel is used. -/
theorem transcendental_shape (hSC : RealSchanuel) (hn : 0 < n)
    (hm : 0 < mean x) (ha : 0 < a) (hs : score x a = 0) : Transcendental ℚ a := by
  intro halg
  let K := algebraicClosure ℚ ℝ
  have haK : a ∈ K := mem_algebraicClosure_iff.mpr halg
  have h1 : 1 < 1 + mean x / a := lt_add_of_pos_right _ (div_pos hm ha)
  apply hSC.transcendental_log (zero_lt_one.trans h1) h1.ne'
    (mem_algebraicClosure_iff.mp (K.add_mem K.one_mem (K.div_mem (mean_mem K x) haK)))
  exact mem_algebraicClosure_iff.mp (log_mem K hn hs haK)

private theorem exp_mul_log_mem (K : IntermediateField ℚ ℝ) (hn : 0 < n)
    (hm : 0 < mean x) (ha : 0 < a) (haK : a ∈ K) (hL : exp (profile x a) ∈ K) :
    exp (n * a * log (1 + mean x / a)) ∈ K := by
  have hp : prob x a ∈ K := K.div_mem haK (K.add_mem haK (mean_mem K x))
  have he := exp_profile_eq hn hm ha
  rw [exp_neg, ← div_eq_mul_inv, eq_div_iff (exp_pos _).ne', mul_comm,
    ← eq_div_iff (exp_pos _).ne'] at he
  rw [he]
  apply K.div_mem _ hL
  apply K.div_mem
  · apply K.mul_mem
    · exact prod_mem fun i _ ↦ prod_mem fun j _ ↦ K.add_mem haK (K.natCast_mem j)
    · exact pow_mem (K.sub_mem K.one_mem hp) (∑ i, x i)
  · exact prod_mem fun i _ ↦ K.natCast_mem (x i).factorial

/-- Conditional on real Schanuel, every positive stationary shape gives
a transcendental ordinary profile likelihood. -/
theorem transcendental_exp_profile (hSC : RealSchanuel) (hn : 0 < n)
    (hm : 0 < mean x) (ha : 0 < a) (hs : score x a = 0) :
    Transcendental ℚ (exp (profile x a)) := by
  intro hL
  let K := algebraicClosure ℚ⟮a⟯ ℝ
  let F := K.restrictScalars ℚ
  have haF : a ∈ F := mem_algebraicClosure_iff.mpr
    (isAlgebraic_algebraMap (A := ℝ) (⟨a, mem_adjoin_simple_self ℚ a⟩ : ℚ⟮a⟯))
  have hLF : exp (profile x a) ∈ F := mem_algebraicClosure_iff.mpr (hL.tower_top ℚ⟮a⟯)
  have h1 : 1 < 1 + mean x / a := lt_add_of_pos_right _ (div_pos hm ha)
  have hlog := log_mem F hn hs haF
  have hExp : exp (log (1 + mean x / a)) ∈ F := by
    rw [exp_log (zero_lt_one.trans h1)]
    exact F.add_mem F.one_mem (F.div_mem (mean_mem F x) haF)
  have alg {z : ℝ} (hz : z ∈ F) : IsAlgebraic ℚ⟮a⟯ z := mem_algebraicClosure_iff.mp hz
  obtain ⟨q, hq⟩ := hSC.exists_rat_mul_of_isAlgebraic_pair (log_pos h1).ne'
    (alg (F.mul_mem (F.mul_mem (F.natCast_mem n) haF) hlog)) (alg hlog)
    (alg (exp_mul_log_mem F hn hm ha haF hLF)) (alg hExp)
  have he : a = (q : ℝ) / n := by
    rw [eq_div_iff (by positivity : (n : ℝ) ≠ 0), mul_comm]
    exact (mul_right_cancel₀ (log_pos h1).ne' hq).symm
  apply transcendental_shape hSC hn hm ha hs
  rw [he]
  exact mem_algebraicClosure_iff.mp ((algebraicClosure ℚ ℝ).div_mem
    (mem_algebraicClosure_iff.mpr (isAlgebraic_ratCast ℚ q)) ((algebraicClosure ℚ ℝ).natCast_mem n))

/-- The ordinary height of any attained joint maximum is transcendental. -/
theorem transcendental_exp_joint_max (hSC : RealSchanuel) (hn : 0 < n)
    (hm : 0 < mean x) {q : ℝ × ℝ} (hq : q ∈ domain)
    (hmax : IsMaxOn (fun p : ℝ × ℝ ↦ logLik x p.1 p.2) domain q) :
    Transcendental ℚ (exp (logLik x q.1 q.2)) := by
  have bound (r : ℝ) (hr : 0 < r) : profile x r ≤ logLik x q.1 q.2 :=
    @hmax (r, prob x r) ⟨hr, (heldSize hn hm hr).1⟩
  have he : logLik x q.1 q.2 = profile x q.1 := by
    by_cases hp : q.2 = prob x q.1
    · rw [hp]; rfl
    · exact ((heldSize hn hm hq.1).2 q.2 hq.2 hp).le.antisymm (bound q.1 hq.1)
  have hprof : IsMaxOn (profile x) (Ioi 0) q.1 :=
    fun ⦃r⦄ hr ↦ (bound r hr).trans_eq he
  rw [he]
  exact transcendental_exp_profile hSC hn hm hq.1
    ((hprof.isLocalMax (Ioi_mem_nhds hq.1)).hasDerivAt_eq_zero (profile_hasDerivAt hn hm hq.1))

/-- The optimized ordinary negative-binomial height, in the notation
of the active growing-size beta-binomial face above equidispersion. -/
theorem transcendental_exp_sSup (hSC : RealSchanuel) (hn : 0 < n)
    (hx : ∃ i, 0 < x i) (hv : mean x < variance x) :
    Transcendental ℚ (exp (sSup ((fun q : ℝ × ℝ ↦ logLik x q.1 q.2) '' domain))) := by
  have hm := (mean_pos_iff hn x).mpr hx
  obtain ⟨q, ⟨hq, hmax⟩, _⟩ := (jointMLE_iff hn hm).mpr hv
  have hg : IsGreatest ((fun p : ℝ × ℝ ↦ logLik x p.1 p.2) '' domain) (logLik x q.1 q.2) :=
    ⟨⟨q, hq, rfl⟩, by rintro _ ⟨p, hp, rfl⟩; exact @hmax p hp⟩
  rw [hg.csSup_eq]
  exact transcendental_exp_joint_max hSC hn hm hq hmax

end UnivariateML.NegBinomial
