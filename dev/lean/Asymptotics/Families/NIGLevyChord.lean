module

public import Asymptotics.Families.NIGLevyBase
public import Asymptotics.Families.NIGLevyWindow
import all Asymptotics.Families.NIGIGChord
import Mathlib.Tactic

set_option linter.style.header false

/-! # Noise chords of the zero-rate Lévy likelihood

Fix the tempering rate at one in the positive-rate chord estimate.
The change in log density comprises a concave exponent in noise and
a noise-independent linear tilt. Removing this change preserves the
same upper bound on the chord defect.

## Deviations

The observations are positive oriented distances at zero rate. The
comparison holds on bounded root-n windows, without a localization
claim for the maximizing parameters.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.NIGLevyExpansion
open NIGContinuationIGLaw NIGContinuationSampleWindow NIGLevyProfile
open NIGIGExpansion (weight logModel)

variable {h R : ℝ} {Ω : Type*} [MeasurableSpace Ω]
  {P : Measure Ω}

private theorem exponent_chord {H w a d : ℝ} (hH : 0 < H) (hw : 0 < w)
    (hw' : w ≤ 1) (ha : 0 < a) (had : a ≤ d) (hd : d ≤ 1) :
    a * (eta H (w*d) 1 - eta H 0 1) ≤ d * (eta H (w*a) 1 - eta H 0 1) := by
  have hp : 0 < eta H 0 1 := by
    simp only [eta,mul_one,one_pow,sub_zero]; positivity
  have hg (u : ℝ) (hu : u ≤ 1) :
      eta H (w*u) 1 - eta H 0 1 = -(u*(H*w)/(eta H (w*u) 1 + eta H 0 1)) := by
    have hu' : w*u ≤ 1 := (mul_le_of_le_one_right hw.le hu).trans hw'
    have hp' : 0 < eta H (w*u) 1 + eta H 0 1 :=
      add_pos_of_nonneg_of_pos (sqrt_nonneg _) hp
    rw [← neg_div, eq_div_iff hp'.ne', mul_comm, ← sq_sub_sq]
    simp only [eta,mul_one,one_pow,sub_zero]
    rw [sq_sqrt (mul_nonneg hH.le (by linarith)),sq_sqrt (by positivity)]
    ring
  have he : eta H (w*d) 1 ≤ eta H (w*a) 1 := by
    simp only [eta,one_pow,mul_one]
    gcongr
  rw [hg d hd,hg a (had.trans hd),mul_neg,mul_neg,neg_le_neg_iff,← mul_div_assoc,
    ← mul_div_assoc,mul_left_comm a d]
  exact div_le_div_of_nonneg_left (by have := ha.trans_le had; positivity)
    (add_pos_of_nonneg_of_pos (sqrt_nonneg _) hp) (by gcongr)

private theorem one_chord (hh : 0 < h) :
    ∃ δ > 0, ∃ ε > 0, ∃ C > 0, ∀ H m x w a d : ℝ,
      |H-h| ≤ δ → 0 < w → w ≤ 1 → 2*m ≤ x →
      4*w ≤ x → weight x ^ 2*w ≤ ε → 0 < a → a ≤ d → d ≤ 1 →
      let L := fun u ↦ logModel H 0 m (w*u) x
      d*(L a - L 0) ≤ a*(L d - L 0 + C*weight x^7*w^2*d^2) := by
  obtain ⟨δ,hδ,ε,hε,C,hC,hu⟩ := NIGIGExpansion.one_chord hh one_pos
  refine ⟨min δ (h/2),by positivity,ε,hε,C,hC,?_⟩
  intro H m x w a d hH hw hw' hm hx he ha had hd
  have hy : 0 < x-m := by linarith
  have hHp : 0 < H := by linarith [(abs_le.mp (le_min_iff.mp hH).2).1]
  have hc := hu H 1 m x w a d (le_min_iff.mp hH).1 (by simpa using hδ.le) hw hw' hm
    hx he ha had hd
  have ht (u : ℝ) (hu : 0 ≤ u) (hu' : u ≤ 1) :
      logModel H 1 m (w*u) x =
        logModel H 0 m (w*u) x + eta H (w*u) 1 - (x-m) := by
    have ht : (1:ℝ) ∈ domain (w*u) := ⟨one_pos.le,by
      rw [mul_one]; exact (mul_le_of_le_one_right hw.le hu').trans hw'⟩
    have hlog := logOne_diff hHp (mul_nonneg hw.le hu) ht (fun _ ↦ hy)
    change logModel H 1 m (w*u) x - logModel H 0 m (w*u) x =
      eta H (w*u) 1 - (x-m)*1 at hlog
    linarith
  dsimp only at hc ⊢
  rw [ht a ha.le (had.trans hd),ht 0 le_rfl zero_le_one,ht d (ha.le.trans had) hd,mul_zero] at hc
  rw [mul_zero]
  linarith only [hc,exponent_chord hHp hw hw' ha had hd]

/-- Uniform upper comparison with chords attached to the zero-noise face.
The error in the interpolated likelihood vanishes linearly in the
trial's distance to the face. -/
theorem chord (hh : 0 < h) (hR : 0 < R) (s : IIDSample P (law h 0)) :
    ∃ C > 0, ∀ᵐ ω ∂P, ∀ᶠ n : ℕ in atTop, ∀ (v : V) (d : ℝ),
      ‖v‖ ≤ R → 0 < v 2 → v 2 ≤ d → d ≤ 1 →
      let L := fun u ↦ ll s n ω ((√(n:ℝ))⁻¹ • u)
      d*(L v - L (setNoise v 0)) ≤ v 2*(L (setNoise v d) - L (setNoise v 0) + C*d^2) := by
  obtain ⟨δ,hδ,ε,hε,C,hC,hu⟩ := one_chord hh
  let M := 1+|∫ x, weight x^7 ∂law h 0|
  have hM : 0 < M := by unfold M; positivity
  refine ⟨C*M,by positivity,?_⟩
  have hm : Measurable weight := by unfold weight; fun_prop
  have hi : Integrable (fun x ↦ (weight x^2)^4) (law h 0) := by
    simpa only [←pow_mul] using weight_integrable hh (2*4)
  have hs : Tendsto (fun n : ℕ ↦ (sqrt (n:ℝ))⁻¹) atTop (𝓝 0) :=
    (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop).inv_tendsto_atTop
  have hr := hs.const_mul R
  rw [mul_zero] at hr
  filter_upwards [maximum_rootN_small s (hm.pow_const 2) hi hε,
    safe_window hh (show 0 < R+2 by positivity) s,
    s.empiricalMean_tendsto_ae (hm.pow_const 7) (weight_integrable hh 7)]
    with ω hmax hsafe hmean
  have hsum := hmean.eventually_lt_const (show (∫ x,weight x^7 ∂law h 0) < M by
    unfold M; linarith [le_abs_self (∫ x,weight x^7 ∂law h 0)])
  filter_upwards [hmax,hsafe,hsum,eventually_gt_atTop (0:ℕ),
    hr.eventually (gt_mem_nhds hδ),hs.eventually (gt_mem_nhds zero_lt_one)]
    with n hmax hsafe hsum hn hδ' hw' v d hv ha had hd
  let w := (sqrt (n:ℝ))⁻¹
  have hn' : 0 < (n:ℝ) := by exact_mod_cast hn
  have hw : 0 < w := by positivity
  have hsum' : (∑ i ∈ Finset.range n,weight (s.obs i ω)^7) ≤ (n:ℝ)*M := by
    change (n:ℝ)⁻¹ • (∑ i ∈ Finset.range n,weight (s.obs i ω)^7) < M at hsum
    rw [smul_eq_mul,←div_eq_inv_mul,div_lt_iff₀ hn'] at hsum
    linarith
  have hcoord (i : Fin 3) : |w * v i| ≤ R*w := by
    rw [abs_mul,abs_of_pos hw,mul_comm]
    exact mul_le_mul_of_nonneg_right ((PiLp.norm_apply_le v i).trans hv) hw.le
  let F := fun i u ↦ logModel (h+w*v 0) 0 (w*v 1) (w*u) (s.obs i ω)
  have hpoint (i : ℕ) (hi' : i ∈ Finset.range n) :
      d*(F i (v 2) - F i 0) ≤ v 2*(F i d - F i 0 + C*weight (s.obs i ω)^7*w^2*d^2) := by
    have hi := Finset.mem_range.mp hi'
    have hx : 2*(R+2)*w ≤ s.obs i ω := by
      simpa only [w,div_eq_mul_inv] using hsafe i hi
    have hcap : R*w < δ := hδ'
    refine hu _ _ _ _ _ _ ?_ hw hw'.le ?_ ?_ ?_ ha had hd
    · rw [add_sub_cancel_left]; exact (hcoord 0).trans hcap.le
    · linarith only [hx,(abs_le.mp (hcoord 1)).2,hw]
    · linarith only [hx,mul_pos hR hw]
    · unfold w
      rw [←div_eq_mul_inv]
      exact (div_le_iff₀ (by positivity)).mpr ((le_abs_self _).trans (hmax i hi))
  have hs' := Finset.sum_le_sum hpoint
  simp only [← Finset.mul_sum,Finset.sum_add_distrib,Finset.sum_sub_distrib,
    ← Finset.sum_mul] at hs'
  have hbound : C*(∑ i ∈ Finset.range n,weight (s.obs i ω)^7)*w^2 ≤ C*M := by
    calc
      _ ≤ C*((n:ℝ)*M)*w^2 := by gcongr
      _ = C*M := by unfold w; rw [inv_pow,sq_sqrt hn'.le]; field_simp
  exact hs'.trans (mul_le_mul_of_nonneg_left
    (add_le_add le_rfl (mul_le_mul_of_nonneg_right hbound (sq_nonneg d))) ha.le)

end Asymptotics.NIGLevyExpansion
