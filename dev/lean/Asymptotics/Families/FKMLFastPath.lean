module

public import Asymptotics.Families.FKMLMixedHeldFast
public import Asymptotics.Families.FKMLFastDerivative
import all Asymptotics.Families.FKMLRegularLikelihood
import all Asymptotics.Families.FKMLRegularShape
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Comparing fast shape scores along a fixed observation

## Deviations
Issue #114. Location, scale and the opposite shape are held fixed.
The score comparison uses a uniform derivative estimate.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology
open Asymptotics.FKMLRegular Asymptotics.FKMLFractional Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLMixed

variable {t a r p u x : ℝ}

private def std (a r : ℝ) : Chart := ((0, 1), a, r)

private theorem std_mem (ha : a ∈ Ioo (0 : ℝ) 1) (hr : r ∈ Icc (-1 : ℝ) 1) :
    std a r ∈ domain := ⟨one_pos, ⟨by change -1 ≤ a; linarith [ha.1], ha.2.le⟩, hr⟩

private theorem increase (r : ℝ) (hp : p ∈ Ioo (0 : ℝ) 1) (h : t ≤ a) :
    physical (std t r) p ≤ physical (std a r) p := by
  have hi : p ∈ Ioc (0 : ℝ) 1 := ⟨hp.1, hp.2.le⟩
  simp only [physical, std, one_mul, zero_add, sub_le_sub_iff_left]
  rw [← neg_le_neg_iff, ← tail_int hi, ← tail_int hi,
    intervalIntegral.integral_symm (b := (1 : ℝ)) (a := p),
    intervalIntegral.integral_symm (b := (1 : ℝ)) (a := p), neg_le_neg_iff]
  apply intervalIntegral.integral_mono_on hp.2.le (intPower hi _).symm (intPower hi _).symm
  exact fun z hz ↦ rpow_le_rpow_of_exponent_ge (hp.1.trans_le hz.1) hz.2 (by linarith)

private def prob (r x a : ℝ) := fittedProb (std a r) x

private theorem unique_prob (ha : a ∈ Ioo (0 : ℝ) 1) (hr : r ∈ Icc (-1 : ℝ) 1)
    (hp : p ∈ Ioo (0 : ℝ) 1) (he : physical (std a r) p = x) : prob r x a = p := by
  unfold prob fittedProb
  split
  · rename_i h
    exact (physical_strictMono (std_mem ha hr)).injOn h.choose_spec.1 hp
      (h.choose_spec.2.trans he.symm)
  · exact False.elim (by exact ‹¬ ∃ v ∈ Ioo (0 : ℝ) 1, physical (std a r) v = x› ⟨p,hp,he⟩)

private theorem between_prob {b : ℝ} (hb : b ∈ Ioo (0 : ℝ) 1)
    (hr : r ∈ Icc (-1 : ℝ) 1) (hp : p ∈ Ioo (0 : ℝ) 1) (hu : u ∈ Ioo (0 : ℝ) 1)
    (he : physical (std t r) p = x) (hf : physical (std a r) u = x)
    (h : b ∈ Icc t a) :
    prob r x b ∈ Ioo (0 : ℝ) 1 ∧ physical (std b r) (prob r x b) = x := by
  have hm := physical_strictMono (std_mem hb hr)
  have hx : x ∈ Icc (physical (std b r) u) (physical (std b r) p) :=
    ⟨(increase r hu h.2).trans_eq hf, he.symm.trans_le (increase r hp h.1)⟩
  have hup := (hm.le_iff_le hu hp).mp (hx.1.trans hx.2)
  have hsub : Icc u p ⊆ Ioo (0 : ℝ) 1 := fun _ hv ↦
    ⟨hu.1.trans_le hv.1, hv.2.trans_lt hp.2⟩
  have hc : ContinuousOn (physical (std b r)) (Icc u p) :=
    fun _ hv ↦ (physical_deriv _ (hsub hv)).continuousAt.continuousWithinAt
  obtain ⟨v,hv,heq⟩ := intermediate_value_Icc hup hc hx
  rw [unique_prob hb hr (hsub hv) heq]
  exact ⟨hsub hv, heq⟩

private theorem prob_derivative (ha : a ∈ Ioo (0 : ℝ) 1) (hr : r ∈ Icc (-1 : ℝ) 1)
    (hp : prob r x a ∈ Ioo (0 : ℝ) 1) (he : physical (std a r) (prob r x a) = x) :
    HasDerivAt (prob r x) (-velocity a (prob r x a) /
      ((prob r x a) ^ (a-1) + (1-prob r x a) ^ (r-1))) a := by
  let v : ScoreSpace := WithLp.toLp 2 ![0,0,1,0]
  obtain ⟨G,hg,hz,hG⟩ := local_inverse (std_mem ha hr).1 hp
  have hd := inverse_speed (std_mem ha hr).1 hp hg hz (hG.mono fun _ h ↦ h.2) v
  have hpath : HasDerivAt (fun b : ℝ ↦ b - a) 1 a := by
    simpa using (hasDerivAt_id' a).sub_const a
  have hl := hd.comp_of_eq a hpath (sub_self _).symm
  have hh : Tendsto (fun b : ℝ ↦ (b - a) • v) (𝓝 a) (𝓝 0) := by
    simpa using hpath.continuousAt.tendsto.smul_const v
  have hsame : prob r x =ᶠ[𝓝 a] fun b ↦ G ((b-a) • v) := by
    filter_upwards [hh.eventually hG, Ioo_mem_nhds ha.1 ha.2] with b hb hb'
    apply unique_prob hb' hr hb.1
    have hmov : move (std a r) ((b-a) • v) = std b r := by simp [move, std, v]
    rw [← hmov, hb.2, he]
  apply HasDerivAt.congr_of_eventuallyEq _ hsame
  simpa [speed, v, std, displacement, div_eq_mul_inv, Function.comp_def] using hl

private theorem gap_eq (ha : 0 < a) (he : physical (std a r) p = x) :
    gap a r p = 1 + a * x := by
  rw [← true_gap ha, ← he]
  simp [physical, trueParam, std]

def fastFactor (a : ℝ) := -(a ^ 3) / (1 - a)
def fastFactorD (a : ℝ) := (-(3 * a ^ 2) * (1 - a) - a ^ 3) / (1 - a)^2
def fastSlope (r : ℝ) (z : ℝ × ℝ) :=
  fastFactorD z.1 * leftScore z.1 r z.2 + fastFactor z.1 * fastH z.1 r z.2

private def pole (x a : ℝ) := a / (1 + a*x)
private def raw (r x a : ℝ) := fastFactor a * leftScore a r (prob r x a)

private theorem pole_derivative (ha : 0 < a) (hr : r ∈ Icc (-1 : ℝ) 1)
    (hp : prob r x a ∈ Ioo (0 : ℝ) 1) (he : physical (std a r) (prob r x a) = x) :
    HasDerivAt (pole x) (1 / gap a r (prob r x a)^2) a := by
  have hg := (rpow_pos_of_pos hp.1 a).trans_le (power_le_gap ha hr ⟨hp.1.le,hp.2⟩)
  rw [gap_eq ha he] at hg ⊢
  convert (hasDerivAt_id' a).div (((hasDerivAt_id' a).mul_const x).const_add 1) hg.ne' using 1
  · rfl
  ring

private theorem comparison {F G : ℝ → ℝ} {k C : ℝ} (h : t ≤ a)
    (hd : ∀ b ∈ Icc t a, ∃ f g : ℝ, HasDerivAt F f b ∧ HasDerivAt G g b ∧
      |f - g| ≤ k * g + C) :
    |(F a - G a) - (F t - G t)| ≤ k * (G a - G t) + C * (a-t) := by
  have hm (s : ℝ) (hs : s = 1 ∨ s = -1) :
      MonotoneOn (fun b ↦ k * G b + C * b + s * (F b - G b)) (Icc t a) := by
    have hpos (b) (hb : b ∈ Icc t a) : ∃ w : ℝ, 0 ≤ w ∧
        HasDerivAt (fun z ↦ k * G z + C * z + s * (F z - G z)) w b := by
      obtain ⟨f,g,hf,hg,he⟩ := hd b hb
      refine ⟨_, ?_, ((hg.const_mul k).add ((hasDerivAt_id' b).const_mul C)).add
        ((hf.sub hg).const_mul s)⟩
      rcases hs with rfl|rfl <;> linarith [abs_le.mp he]
    apply monotoneOn_of_deriv_nonneg (convex_Icc t a)
    · exact fun b hb ↦ (hpos b hb).choose_spec.2.continuousAt.continuousWithinAt
    · exact fun b hb ↦
        (hpos b (interior_subset hb)).choose_spec.2.differentiableAt.differentiableWithinAt
    intro b hb
    obtain ⟨w,hw,hh⟩ := hpos b (interior_subset hb)
    rwa [hh.deriv]
  have h₁ := hm 1 (.inl rfl) (left_mem_Icc.mpr h) (right_mem_Icc.mpr h) h
  have h₂ := hm (-1) (.inr rfl) (left_mem_Icc.mpr h) (right_mem_Icc.mpr h) h
  apply abs_le.mpr
  constructor <;> linarith

/-- The leading singular derivative is universal after normalization. -/
def FastSlopeBound (t r : ℝ) : Prop :=
  ∀ k > (0 : ℝ), ∃ C > (0 : ℝ), ∀ᶠ a in 𝓝 t, ∀ p ∈ Ioo (0 : ℝ) 1,
    |fastSlope r (a,p) - 1 / gap a r p ^ 2| ≤ k * (1 / gap a r p ^ 2) + C

variable {q y : Chart}

private theorem regular_eq (ha : 0 < y.2.1) (u : ℝ) :
    fastRegular y u = -y.2.1 * leftScore y.2.1 y.2.2 u -
      (1 / y.2.1 - 1) * (gap y.2.1 y.2.2 u)⁻¹ := by
  unfold fastRegular regularPart
  rw [shift_eq]
  change -locationScore _ _ _ / y.2.1 - _ -
    y.2.1 * (leftScore _ _ _ - locationScore _ _ _ / y.2.1 ^ 2) = _
  field_simp
  ring

private theorem normal_eq (hq : q ∈ domain) (ht : 0 < q.2.1)
    (ha : y.2.1 ∈ Ioo (0 : ℝ) 1) (hr : y.2.2 ∈ Icc (-1 : ℝ) 1)
    (hs : y.1 = q.1) (hu : u ∈ Ioo (0 : ℝ) 1)
    (he : physical (std y.2.1 y.2.2) u = x) :
    coefficient q y * fastRegular y u = (1 / q.2.1 - 1) / q.2.1 *
      (raw y.2.2 x y.2.1 - pole x y.2.1) := by
  have hp := hq.1
  have h₀ := ha.1
  have h₁ := sub_pos.mpr ha.2
  have hg := (rpow_pos_of_pos hu.1 y.2.1).trans_le (power_le_gap h₀ hr ⟨hu.1.le,hu.2⟩)
  have hb : 0 < 1 / y.2.1 - 1 := sub_pos.mpr ((lt_div_iff₀ h₀).mpr (by linarith [ha.2]))
  unfold raw pole
  rw [unique_prob ha hr hu he, ← gap_eq h₀ he, regular_eq h₀]
  unfold coefficient unit fastFactor
  rw [hs]
  field_simp

private theorem pole_eq (hq : q ∈ domain) (ht : 0 < q.2.1)
    (ha : 0 < y.2.1) (hs : y.1 = q.1) (he : physical y u = physical q p)
    (hx : physical (std y.2.1 y.2.2) u = x) :
    (gap q.2.1 q.2.2 p + shift q y)⁻¹ = pole x y.2.1 / q.2.1 := by
  rw [fit_gap hq ht ha he, pole, ← gap_eq ha hx]
  unfold unit
  rw [hs]
  have h := hq.1
  simp only [div_eq_mul_inv, mul_inv_rev, inv_inv]
  field_simp

private theorem ordered {k C : ℝ} (h : t ≤ a)
    (hr : r ∈ Icc (-1 : ℝ) 1) (hp : p ∈ Ioo (0 : ℝ) 1) (hu : u ∈ Ioo (0 : ℝ) 1)
    (he : physical (std t r) p = x) (hf : physical (std a r) u = x)
    (hd : ∀ b ∈ Icc t a, b ∈ Ioo (0 : ℝ) 1 ∧ ∀ v ∈ Ioo (0 : ℝ) 1,
      |fastSlope r (b, v) - 1 / gap b r v ^ 2| ≤ k * (1 / gap b r v ^ 2) + C) :
    |(raw r x a - pole x a) - (raw r x t - pole x t)| ≤
      k * (pole x a - pole x t) + C * (a-t) := by
  apply comparison h
  intro b hb
  obtain ⟨ha,hC⟩ := hd b hb
  obtain ⟨hv,hv'⟩ := between_prob ha hr hp hu he hf hb
  refine ⟨_,_,?_,pole_derivative ha.1 hr hv hv',hC _ hv⟩
  have hc : HasDerivAt fastFactor (fastFactorD b) b := by
    convert ((hasDerivAt_id' b).pow 3).neg.div
      ((hasDerivAt_id' b).const_sub 1) (sub_pos.mpr ha.2).ne' using 1
    · rfl
    simp [fastFactorD]
  exact hc.mul (fastH_deriv ha.1 hv (prob_derivative ha hr hv hv'))

private theorem uniform_path {k C : ℝ} (hk : 0 < k) (hC : 0 < C)
    (hr : r ∈ Icc (-1 : ℝ) 1) (hp : p ∈ Ioo (0 : ℝ) 1) (hu : u ∈ Ioo (0 : ℝ) 1)
    (he : physical (std t r) p = x) (hf : physical (std a r) u = x)
    (hd : ∀ b ∈ uIcc t a, b ∈ Ioo (0 : ℝ) 1 ∧ ∀ v ∈ Ioo (0 : ℝ) 1,
      |fastSlope r (b, v) - 1 / gap b r v ^ 2| ≤ k * (1 / gap b r v ^ 2) + C) :
    |(raw r x a - pole x a) - (raw r x t - pole x t)| ≤
      k * |pole x a - pole x t| + C * |a-t| := by
  rcases le_total t a with h|h
  · rw [uIcc_of_le h] at hd
    exact (ordered h hr hp hu he hf hd).trans
      (add_le_add (mul_le_mul_of_nonneg_left (le_abs_self _) hk.le)
        (mul_le_mul_of_nonneg_left (le_abs_self _) hC.le))
  rw [uIcc_of_ge h] at hd
  rw [abs_sub_comm, abs_sub_comm (pole x a), abs_sub_comm a]
  exact (ordered h hr hu hp hf he hd).trans
    (add_le_add (mul_le_mul_of_nonneg_left (le_abs_self _) hk.le)
      (mul_le_mul_of_nonneg_left (le_abs_self _) hC.le))

private theorem shift_diff (hq : q ∈ domain) (ht : 0 < q.2.1)
    (ha : y.2.1 ∈ Ioo (0 : ℝ) 1) (hs : y.1 = q.1) :
    |y.2.1 - q.2.1| ≤ |shift q y| := by
  have he : y.2.1 - q.2.1 = -shift q y * y.2.1 := by
    have h := hq.1
    have h₀ := ha.1
    unfold shift lower unit
    rw [hs]
    field_simp
    ring
  rw [he, abs_mul, abs_neg, abs_of_pos ha.1]
  exact mul_le_of_le_one_right (abs_nonneg _) ha.2.le

theorem envelope_of_slope (hq : q ∈ domain) (ht : q.2.1 ∈ Ico (1 / 2 : ℝ) 1)
    (hb : FastSlopeBound q.2.1 q.2.2) : FastEnvelope q := by
  intro k hk
  obtain ⟨C,hC,hb'⟩ := hb k hk.1
  have ht' : q.2.1 ∈ Ioo (0 : ℝ) 1 := ⟨by linarith [ht.1], ht.2⟩
  have ht0 := ht'.1
  let B := (1 / q.2.1 - 1) / q.2.1
  have hβ := sub_pos.mpr ((one_lt_div ht0).mpr ht.2)
  have hB : 0 < B := div_pos hβ ht0
  refine ⟨fun _ ↦ B * C, measurable_const, MeasureTheory.integrable_const _, ?_⟩
  obtain ⟨l,b,⟨hl,hb₁⟩,hsub⟩ := mem_nhds_iff_exists_Ioo_subset.mp
    (inter_mem (Ioo_mem_nhds ht0 ht.2) hb')
  have ha : Continuous (fun z : Chart ↦ z.2.1) := by fun_prop
  filter_upwards [(ha.tendsto q).eventually (Ioo_mem_nhds hl hb₁)] with y hy hy' hs hr p hp u hu he
  have hd := fun z hz ↦ hsub (show z ∈ Ioo l b from hz)
  have ha' := (hd _ hy).1
  let x := physical (std q.2.1 q.2.2) p
  have hf : physical (std y.2.1 y.2.2) u = x := by
    unfold physical at he
    rw [hs, add_right_inj, mul_right_inj' hq.1.ne'] at he
    simpa [x, physical, std] using he
  have hc : coefficient q q = 1 := by
    have hunit : 0 < unit q := div_pos hq.1 ht0
    rw [coefficient, div_self hunit.ne', one_mul, div_self hβ.ne']
  have htq := normal_eq hq ht0 ht' hq.2.2 rfl hp (x := x) rfl
  rw [hc, one_mul] at htq
  have hty := normal_eq hq ht0 ha' hy'.2.2 hs hu hf
  have hpy := pole_eq hq ht0 ha'.1 hs he hf
  have hpq := pole_eq hq ht0 ht0 rfl (p := p) (u := p) rfl (x := x) rfl
  rw [show shift q q = 0 by simp [shift], add_zero] at hpq
  rw [hr] at hf hty
  have hw := uniform_path hk.1 hC hq.2.2 hp hu (t := q.2.1) (x := x) rfl hf
    (fun z hz ↦ hd z (ordConnected_Ioo.uIcc_subset ⟨hl,hb₁⟩ hy hz))
  have hterm : poleTerm q.2.1 q.2.2 p (shift q y) - basePole q.2.1 q.2.2 p =
      B * (pole x y.2.1 - pole x q.2.1) := by
    unfold basePole poleTerm B
    rw [add_zero, hpy, hpq]
    ring
  rw [fastDrift, hty, htq, ← mul_sub, abs_mul, abs_of_pos hB, hterm, abs_mul, abs_of_pos hB]
  apply (mul_le_mul_of_nonneg_left hw hB.le).trans
  linarith only [mul_le_mul_of_nonneg_left (shift_diff hq ht0 ha' hs) (mul_pos hB hC).le]

end Asymptotics.FKMLMixed
