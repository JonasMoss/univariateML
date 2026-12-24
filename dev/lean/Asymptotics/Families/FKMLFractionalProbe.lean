module

public import Asymptotics.Families.FKMLFractionalMLE
import all Asymptotics.Families.FKMLWindows
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Interior quantiles detect every chart direction

The two singular log powers separate the shape directions. The endpoint
directions then follow from the ordinary powers.

## Deviations
Both shapes are strictly between zero and one. The probes use the true
gap CDF at fixed interior trial quantiles.
-/

@[expose] public section
noncomputable section
open Filter Topology Set Real
namespace Asymptotics.FKMLFractional

variable {t r : ℝ}

private theorem singular {B D : ℝ} {f : ℝ → ℝ} (ht : t ∈ Ioo (0 : ℝ) 1)
    (hf : DifferentiableAt ℝ f 0)
    (he : ∀ x ∈ Ioo (0 : ℝ) 1, f x = x ^ t * (B + D * log x)) :
    D = 0 ∧ B = 0 ∧ f 0 = 0 := by
  have hx : Tendsto (fun x : ℝ ↦ x) (𝓝[>] 0) (𝓝 0) := nhdsWithin_le_nhds
  have he' : ∀ᶠ x in 𝓝[>] (0 : ℝ), f x = x ^ t * (B + D * log x) := by
    filter_upwards [self_mem_nhdsWithin, hx.eventually (gt_mem_nhds zero_lt_one)]
      with x hx1 hx2 using he x ⟨hx1, hx2⟩
  have hp := (hx.rpow_const (Or.inr ht.1.le))
  rw [Real.zero_rpow ht.1.ne'] at hp
  have h0 : f 0 = 0 := by
    apply tendsto_nhds_unique (l := 𝓝[>] (0 : ℝ))
      (hf.continuousAt.tendsto.mono_left nhdsWithin_le_nhds)
    have h := (hp.mul_const B).add ((tendsto_log_mul_rpow_nhdsGT_zero ht.1).const_mul D)
    rw [zero_mul, mul_zero, add_zero] at h
    refine h.congr' ?_
    filter_upwards [he'] with x h using by rw [h]; ring
  have hs := hf.hasDerivAt.tendsto_slope_zero_right
  have hh := hs.mul (hx.rpow_const (Or.inr (sub_pos.mpr ht.2).le))
  rw [Real.zero_rpow (sub_pos.mpr ht.2).ne', mul_zero] at hh
  have hm : Tendsto (fun x : ℝ ↦ B + D * log x) (𝓝[>] 0) (𝓝 0) := by
    refine hh.congr' ?_
    filter_upwards [he', self_mem_nhdsWithin] with x h hx0
    have hx' : 0 < x := hx0
    rw [zero_add, h0, sub_zero, smul_eq_mul, h, Real.rpow_sub hx', Real.rpow_one]
    field_simp
  have hd := (hm.sub_const B).mul tendsto_log_nhdsGT_zero.inv_tendsto_atBot
  rw [mul_zero] at hd
  have hz : D = 0 := by
    refine tendsto_nhds_unique tendsto_const_nhds (hd.congr' ?_)
    filter_upwards [tendsto_log_nhdsGT_zero.eventually (eventually_lt_atBot 0)]
      with x h
    simp [h.ne]
  refine ⟨hz, ?_, h0⟩
  simpa only [hz, zero_mul, add_zero, tendsto_const_nhds_iff] using hm

def portion (t r : ℝ) (q : Chart) :=
  spanUnits t r q * q.2.2 / (q.2.1 + q.2.2)

def ordinate (t r u : ℝ) (q : Chart) :=
  portion t r q * u ^ q.2.1 +
  (spanUnits t r q - portion t r q) * (1 - (1 - u) ^ q.2.2) - q.1.1

theorem ordinate_eq {q : Chart} (ha : 0 < q.2.1) (hb : 0 < q.2.2) (u : ℝ) :
    ordinate t r u q + q.1.1 =
      spanUnits t r q * gap q.2.1 q.2.2 u / (1 + q.2.1 / q.2.2) := by
  unfold ordinate portion gap FKMLWindows.opposite
  rw [ite_eq_right hb.ne']
  field_simp
  ring

theorem ordinate_truth (ht : 0 < t) (hr : 0 < r) (u : ℝ) :
    ordinate t r u (truth t r) = gap t r u := by
  have h := ordinate_eq (t := t) (r := r) (q := truth t r) ht hr u
  simp only [spanUnits, truth, add_zero, mul_zero] at h
  unfold truth
  rw [h]
  field_simp

theorem ordinate_diff (ht : 0 < t) (hr : 0 < r) {u : ℝ} (hu : u ∈ Ioo (0 : ℝ) 1) :
    DifferentiableAt ℝ (ordinate t r u) (truth t r) := by
  unfold ordinate portion spanUnits truth
  have hu' := sub_pos.mpr hu.2
  have := hu.1
  fun_prop (disch := simp only [ne_eq] <;> positivity)

theorem detect (ht : t ∈ Ioo (0 : ℝ) 1) (hr : r ∈ Ioo (0 : ℝ) 1)
    (v : Chart) (h : ∀ u ∈ Ioo (0 : ℝ) 1,
      fderiv ℝ (ordinate t r u) (truth t r) v = 0) : v = 0 := by
  let a := fun z : ℝ ↦ truth t r + z • v
  have h0 : a 0 = truth t r := by simp [a]
  have ha : HasDerivAt a v 0 := by
    simpa only [one_smul] using (((hasDerivAt_id' (0 : ℝ)).smul_const v).const_add (truth t r))
  have ht' := ht.1
  have hr' := hr.1
  let B := fun z ↦ portion t r (a z)
  have hd : DifferentiableAt ℝ B 0 := by
    unfold B portion spanUnits
    fun_prop (disch := simp only [h0, truth, ne_eq]; positivity)
  let b := deriv B 0
  let c := v.1.1 + t / r * v.1.2 - b
  have hB : HasDerivAt B b 0 := hd.hasDerivAt
  have d1 : HasDerivAt (fun z ↦ (a z).1.1) v.1.1 0 := by
    simpa [a, truth] using (hasDerivAt_id' (0 : ℝ)).mul_const v.1.1
  have d2 : HasDerivAt (fun z ↦ (a z).1.2) v.1.2 0 := by
    simpa [a, truth] using (hasDerivAt_id' (0 : ℝ)).mul_const v.1.2
  have d3 : HasDerivAt (fun z ↦ (a z).2.1) v.2.1 0 := by
    simpa [a, truth] using ((hasDerivAt_id' (0 : ℝ)).mul_const v.2.1).const_add t
  have d4 : HasDerivAt (fun z ↦ (a z).2.2) v.2.2 0 := by
    simpa [a, truth] using ((hasDerivAt_id' (0 : ℝ)).mul_const v.2.2).const_add r
  have hC : HasDerivAt (fun z ↦ spanUnits t r (a z) - B z) c 0 :=
    (((d1.const_add (1 + t / r)).add (d2.const_mul (t / r))).sub hB)
  have hb : B 0 = 1 := by
    simp [B, portion, h0, truth, spanUnits]
    field_simp
    ring
  have hc : spanUnits t r (a 0) - B 0 = t / r := by simp [hb, h0, spanUnits, truth]
  have he (x : ℝ) (hx : x ∈ Ioo (0 : ℝ) 1) :
      x ^ t * (b + v.2.1 * log x) + c - (1 - x) ^ r * (c + t / r * v.2.2 * log (1 - x))
        - v.1.1 = 0 := by
    have hh := (ordinate_diff ht' hr' hx).hasFDerivAt
    rw [← h0] at hh
    have hx' := sub_pos.mpr hx.2
    have hg := ((hB.mul (d3.const_rpow hx.1)).add
      (hC.mul ((d4.const_rpow hx').const_sub 1))).sub d1
    have e := hg.unique (hh.comp_hasDerivAt 0 ha)
    rw [hc, hb, h0, h x hx] at e
    simp only [truth] at e
    linear_combination e
  have hl := singular (B := b) (D := v.2.1)
    (f := fun x ↦ v.1.1 - c + (1 - x) ^ r * (c + t / r * v.2.2 * log (1 - x)))
    ht (by fun_prop (disch := norm_num)) (fun x hx ↦ by linarith [he x hx])
  have hu := singular (B := c) (D := t / r * v.2.2)
    (f := fun x ↦ (1 - x) ^ t * (b + v.2.1 * log (1 - x)) + c - v.1.1)
    hr (by fun_prop (disch := norm_num)) (fun x hx ↦ by
      have hx' := he (1 - x) ⟨sub_pos.mpr hx.2, sub_lt_self _ hx.1⟩
      rw [sub_sub_cancel] at hx'
      linarith)
  have h₁ : v.1.1 = 0 := by simpa using hl.2.2
  have h₂ : v.1.2 = 0 := by
    have eq := hu.2.1
    unfold c at eq
    exact (mul_eq_zero.mp (show t / r * v.1.2 = 0 by linarith [hl.2.1])).resolve_left
      (by positivity)
  exact Prod.ext (Prod.ext h₁ h₂) (Prod.ext hl.1
    ((mul_eq_zero.mp hu.1).resolve_left (by positivity)))

def probe (t r u : ℝ) (q : Chart) := cdfGap t r (ordinate t r u q)

theorem probe_deriv (ht : 0 < t) (hr : 0 < r) {u : ℝ} (hu : u ∈ Ioo (0 : ℝ) 1) :
    HasFDerivAt (probe t r u)
      ((jac t r u)⁻¹ • fderiv ℝ (ordinate t r u) (truth t r)) (truth t r) := by
  have h := cdfGap_deriv ht r hu
  rw [← ordinate_truth ht hr] at h
  exact h.comp_hasFDerivAt _ (ordinate_diff ht hr hu).hasFDerivAt

theorem probe_truth (ht : 0 < t) (hr : 0 < r) {u : ℝ} (hu : u ∈ Ioo (0 : ℝ) 1) :
    probe t r u (truth t r) = u := by
  rw [probe, ordinate_truth ht hr, cdfGap, gap_cdf_eq ht r hu]

end Asymptotics.FKMLFractional
