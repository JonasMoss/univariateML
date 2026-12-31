module

public import UnivariateML.Family.AllFreeGenGamma
public import UnivariateML.Generic.ArbReplay
public import UnivariateML.Family.LogisticInterval
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Generalized gamma scale at held location and shape

The negative derivative in inverse scale, multiplied by a positive factor,
is increasing. Its values at reciprocal cuts therefore bound the optimum.

## Deviations

Shape must be nonzero. The checker requires strict signs and a separated
log residual. Data and held parameters are converted to rationals externally.
-/

@[expose] public section
namespace UnivariateML.GenGammaScaleCheck

open Real Set Filter GenGammaTwoPoint Generic.ArbReplay Generic.Binary64 Generic.RationalExp
open scoped Topology

variable {n : ℕ}

noncomputable def score (x : Fin n → ℝ) (Q μ r : ℝ) :=
  ∑ i, let a := Q * (log (x i) - μ)
       a * (exp (a*r) - 1) - Q^2 / r

private theorem score_zero {x : Fin n → ℝ} {Q μ s : ℝ} (hQ : Q ≠ 0) (hs : 0 < s)
    (best : IsMaxOn (fun t ↦ sampleLogLik x (μ, t, Q)) (Ioi 0) s) :
    score x Q μ s⁻¹ = 0 := by
  let r := s⁻¹
  have hr : 0 < r := inv_pos.mpr hs
  let g (u : ℝ) := ∑ i, (logDensity μ u⁻¹ Q (log (x i)) - log (x i))
  by_cases hn : n = 0
  · subst n; simp [score]
  have hn' : (0:ℝ) < n := by exact_mod_cast Nat.pos_of_ne_zero hn
  have loc : IsLocalMax g r := by
    refine (show IsMaxOn g (Ioi 0) r from ?_).isLocalMax (Ioi_mem_nhds hr)
    intro u hu
    have h := best (show u⁻¹ ∈ Ioi (0 : ℝ) from inv_pos.mpr hu)
    change g u / n ≤ (∑ i, (logDensity μ s Q (log (x i)) - log (x i))) / n at h
    simpa [g,r] using (div_le_div_iff_of_pos_right hn').mp h
  let a i := Q * (log (x i) - μ)
  have der (i : Fin n) : HasDerivAt
      (fun u ↦ logDensity μ u⁻¹ Q (log (x i)) - log (x i))
      (-(1/Q^2) * (a i * (exp (a i*r) - 1) - Q^2/r)) r := by
    let k := 1/Q^2
    let C := k * log k - k - log (Real.Gamma k)
    have d := (hasDerivAt_id' r).const_mul (a i)
    have h := (((hasDerivAt_id' r).const_mul |Q|).log
      (mul_ne_zero (abs_ne_zero.mpr hQ) hr.ne')).add_const C
    convert (h.sub (((d.exp.sub_const 1).sub d).const_mul k)).sub_const (log (x i)) using 1
    · funext u
      simp only [logDensity,hQ,ite_false,div_inv_eq_mul,C,k,a,Pi.sub_apply]
      ring
    · dsimp [k]
      field_simp [hQ,hr.ne']
      ring
  have dg : HasDerivAt g (-(1/Q^2) * score x Q μ r) r := by
    convert HasDerivAt.sum (u := Finset.univ) (fun i _ ↦ der i) using 1
    · funext u; simp only [g,Finset.sum_apply]
    · simp only [score,a,Finset.mul_sum]
  exact (mul_eq_zero.mp (loc.hasDerivAt_eq_zero dg)).resolve_left
    (neg_ne_zero.mpr (div_ne_zero one_ne_zero (pow_ne_zero 2 hQ)))

private theorem score_mono (x : Fin n → ℝ) (Q μ : ℝ) :
    MonotoneOn (score x Q μ) (Ioi 0) := by
  intro r hr t _ le
  apply Finset.sum_le_sum
  intro i _
  refine sub_le_sub ?_ (div_le_div_of_nonneg_left (sq_nonneg _) hr le)
  rcases le_total 0 (Q * (log (x i) - μ)) with hp|hp
  · exact mul_le_mul_of_nonneg_left
      (sub_le_sub (exp_le_exp.mpr (mul_le_mul_of_nonneg_left le hp)) le_rfl) hp
  · exact mul_le_mul_of_nonpos_left
      (sub_le_sub (exp_le_exp.mpr (mul_le_mul_of_nonpos_left le hp)) le_rfl) hp

abbrev Probe (n : ℕ) := Fin n → ExpBall × ExpBall

def arg (Q μ : ℚ) (l : LogBall) : Box :=
  let a := Q*(l.value.lo-μ)
  let b := Q*(l.value.hi-μ)
  ⟨min a b,max a b⟩

def Valid (Q μ c : ℚ) (l : Fin n → LogBall) (p : Probe n) :=
  ∀ i, (p i).1.Valid ((arg Q μ (l i)).lo/c) ∧
       (p i).2.Valid ((arg Q μ (l i)).hi/c)

instance (Q μ c : ℚ) (l : Fin n → LogBall) (p : Probe n) :
    Decidable (Valid Q μ c l p) := by unfold Valid; infer_instance

def term (Q μ : ℚ) (l : LogBall) (p : ExpBall × ExpBall) :=
  Logistic.Bounds.product (arg Q μ l) ⟨p.1.value.lo-1,p.2.value.hi-1⟩

def boundsAt (Q μ c : ℚ) (l : Fin n → LogBall) (p : Probe n) : Box :=
  ⟨∑ i, ((term Q μ (l i) (p i)).lo - Q^2*c),
   ∑ i, ((term Q μ (l i) (p i)).hi - Q^2*c)⟩

def data (x : Fin n → ℚ) (i : Fin n) : ℝ := x i

variable {x : Fin n → ℚ} {Q μ c : ℚ} {l : Fin n → LogBall} {p lo hi : Probe n}
  {out : Option ℕ}

private theorem enclosure (logs : ∀ i, (l i).Valid (x i)) (valid : Valid Q μ c l p)
    (hc : 0 < c) : (boundsAt Q μ c l p).Has (score (data x) Q μ (c : ℝ)⁻¹) := by
  have hc' : (0 : ℝ) < c := Rat.cast_pos.mpr hc
  let a (i) : ℝ := Q * (log (data x i) - μ)
  have hb (i) : (arg Q μ (l i)).Has (a i) := by
    have h := LogBall.sound (logs i)
    simp only [Box.Has,mem_Icc,arg,a,data,Rat.cast_max,Rat.cast_min,Rat.cast_mul,Rat.cast_sub]
    rcases le_total (0 : ℝ) Q with hq|hq
    · exact ⟨min_le_of_left_le (mul_le_mul_of_nonneg_left (sub_le_sub h.1 le_rfl) hq),
        le_max_of_le_right (mul_le_mul_of_nonneg_left (sub_le_sub h.2 le_rfl) hq)⟩
    · exact ⟨min_le_of_right_le (mul_le_mul_of_nonpos_left (sub_le_sub h.2 le_rfl) hq),
        le_max_of_le_left (mul_le_mul_of_nonpos_left (sub_le_sub h.1 le_rfl) hq)⟩
  have h (i) : (term Q μ (l i) (p i)).Has (a i * (exp (a i * (c : ℝ)⁻¹)-1)) := by
    apply Logistic.Bounds.product_has (hb i)
    have lower := (ExpBall.sound (valid i).1).1
    have upper := (ExpBall.sound (valid i).2).2
    rw [Rat.cast_div] at lower upper
    simp only [Box.Has,mem_Icc,Rat.cast_sub,Rat.cast_one,← div_eq_mul_inv]
    exact ⟨sub_le_sub (lower.trans (exp_le_exp.mpr
      (div_le_div_of_nonneg_right (hb i).1 hc'.le))) le_rfl,
      sub_le_sub ((exp_le_exp.mpr (div_le_div_of_nonneg_right (hb i).2 hc'.le)).trans upper)
        le_rfl⟩
  simp only [Box.Has,mem_Icc,boundsAt,score,Rat.cast_sum,Rat.cast_sub,Rat.cast_pow,
    Rat.cast_mul,div_inv_eq_mul]
  exact ⟨Finset.sum_le_sum fun i _ ↦ sub_le_sub (h i).1 le_rfl,
    Finset.sum_le_sum fun i _ ↦ sub_le_sub (h i).2 le_rfl⟩

def Below (Q μ c : ℚ) (l : Fin n → LogBall) (p : Probe n) :=
  Valid Q μ c l p ∧ 0 < (boundsAt Q μ c l p).lo

def Above (Q μ c : ℚ) (l : Fin n → LogBall) (p : Probe n) :=
  Valid Q μ c l p ∧ (boundsAt Q μ c l p).hi < 0

def Accept (x : Fin n → ℚ) (Q μ : ℚ) (l : Fin n → LogBall) (lo hi : Probe n)
    (out : Option ℕ) :=
  0 < n ∧ Q ≠ 0 ∧ (∀ i, (l i).Valid (x i)) ∧
  (∃ i, (l i).value.hi < μ ∨ μ < (l i).value.lo) ∧
  match out with
  | some w => w < stop ∧ (w = 0 ∨ Below Q μ (edge (w-1)) l lo) ∧ Above Q μ (edge w) l hi
  | none => Below Q μ (edge (stop-1)) l lo

instance : Decidable (Accept x Q μ l lo hi out) := by
  cases out <;> simp only [Accept,Below,Above] <;> infer_instance

theorem Accept.correct (ok : Accept x Q μ l lo hi out) :
    ∃ t > (0 : ℝ), Result out t ∧
      IsMaxOn (fun s ↦ sampleLogLik (data x) (μ, s, Q)) (Ioi 0) t ∧
      ∀ u > 0, IsMaxOn (fun s ↦ sampleLogLik (data x) (μ, s, Q)) (Ioi 0) u → u = t := by
  obtain ⟨hn,hQ,logs,⟨i,h⟩,cuts⟩ := ok
  have ne : log (data x i) ≠ μ := by
    have b := LogBall.sound (logs i)
    rcases h with hl|hu
    · exact (b.2.trans_lt (Rat.cast_lt.mpr hl)).ne
    · exact ((Rat.cast_lt.mpr hu).trans_le b.1).ne'
  obtain ⟨t,⟨ht,best⟩,uniq⟩ := AllFreeGenGamma.held_location_fixed_shape_scale hn
    (μ : ℝ) Q ⟨i,ne⟩
  refine ⟨t,ht,?_,best,fun u hu hm ↦ uniq u ⟨hu,hm⟩⟩
  have ht' : 0 < t := ht
  have zero := score_zero (Rat.cast_ne_zero.mpr hQ) ht' best
  have mono := score_mono (data x) Q μ
  have ep (w) : 0 < edge w := by unfold edge cut; positivity
  have eq (w) : (edge w : ℝ) = (cut w : ℝ) * unit := by simp [edge,unit]
  have lowerBound (w) (h : Below Q μ (edge w) l lo) : (cut w : ℝ)*unit < t := by
    rw [← eq]
    have hp : (0:ℝ) < edge w := Rat.cast_pos.mpr (ep w)
    have sign := (Rat.cast_pos.mpr h.2).trans_le (enclosure logs h.1 (ep w)).1
    exact lt_of_not_ge fun le ↦ sign.not_ge ((mono (inv_pos.mpr hp) (inv_pos.mpr ht')
      (inv_anti₀ ht' le)).trans zero.le)
  cases out with
  | none =>
    apply Search.no_rounds_of_overflow
    rw [abs_of_nonneg ht'.le]
    exact (lowerBound _ cuts).le
  | some w =>
    obtain ⟨hw,hl,hu⟩ := cuts
    have bit : w < 2^63 := hw.trans (by decide)
    have em : mag w = w := Nat.mod_eq_of_lt bit
    refine ⟨⟨bit.trans (by decide),em.symm ▸ hw⟩,iff_of_true bit ht'.le,?_⟩
    rw [em,abs_of_nonneg ht'.le]
    apply cell_nearest unit_pos
    constructor
    · by_cases hz : w = 0
      · subst w; exact Or.inl (by simpa [lower] using ht')
      exact Or.inl (by rw [lower,ite_eq_right hz]; exact lowerBound _ (hl.resolve_left hz))
    · left
      rw [← eq]
      have hp : (0:ℝ) < edge w := Rat.cast_pos.mpr (ep w)
      have sign := (enclosure logs hu.1 (ep w)).2.trans_lt (Rat.cast_lt_zero.mpr hu.2)
      exact lt_of_not_ge fun le ↦ sign.not_ge (zero.ge.trans
        (mono (inv_pos.mpr ht') (inv_pos.mpr hp) (inv_anti₀ hp le)))

def Escape (x : Fin n → ℚ) (Q μ : ℚ) := 0 < n ∧ Q ≠ 0 ∧ μ = 0 ∧ ∀ i, x i = 1
instance : Decidable (Escape x Q μ) := by unfold Escape; infer_instance

theorem Escape.correct (ok : Escape x Q μ) :
    Tendsto (fun σ ↦ sampleLogLik (data x) (μ, σ, Q)) (𝓝[>] 0) atTop := by
  obtain ⟨hn,_,rfl,h⟩ := ok
  exact AllFreeGenGamma.constant_concentration hn _ _ fun i ↦ by simp [data,h]

end UnivariateML.GenGammaScaleCheck
