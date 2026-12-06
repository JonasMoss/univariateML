module

public import Asymptotics.Families.GenBetaFreeFractionalJoint

set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal

namespace Asymptotics.GenBetaFreeMixedClip

open GenBetaPowerLocal GenBetaMoving GenBetaFreeNuisance GenBetaHeldPowerMixed
open GenBetaFreeMixedUniform GenBetaFreeMixedJoint GenBetaConditionalTransfer
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {k : ℕ}
local notation "F" => EuclideanSpace ℝ (Fin k)

abbrev Data (n : ℕ) := (Fin n→ℝ)×ℝ

noncomputable def floorGap (r : ℕ→ℝ) (n : ℕ) := (1+|r n|)⁻¹^2

noncomputable def clippedThreshold (p : V) (r : ℕ→ℝ) (n : ℕ) (x : ℝ) :=
  -log (max (floorGap r n) (1+x/r n))/p 0

noncomputable def clipped (p : V) (e : Fin k ↪ Fin 3) (r : ℕ→ℝ)
    (n : ℕ) (d : Data n) (z : ℝ×F) :=
  (∑ i : Fin n, let g := max (floorGap r n) (d.1 i-clippedThreshold p r n z.1)
    logDensity (log g) (GenBetaConditionalFreeFit.clip p e n z.2)-log g)-d.2

theorem floor_pos (r : ℕ→ℝ) (n : ℕ) : 0<floorGap r n := by unfold floorGap; positivity

theorem clipped_continuous {p : V} (hp : p∈positiveDomain) (e : Fin k ↪ Fin 3)
    (r : ℕ→ℝ) (n : ℕ) :
    Continuous (fun x : Data n×(ℝ×F) ↦ clipped p e r n x.1 x.2) := by
  let T := Data n×(ℝ×F)
  let q (x : T) := GenBetaConditionalFreeFit.clip p e n x.2.2
  have hq : Continuous q := (GenBetaConditionalFreeFit.clip_continuous p e n).comp
    (continuous_snd.comp continuous_snd)
  have hpos : ∀ x,q x∈positiveDomain := by
    intro x
    have hi (i : Fin 3) (h : 0<p i) : 0<q x i :=
      (half_pos h).trans_le (le_max_left _ _)
    exact ⟨hi 0 hp.1,hi 1 hp.2.1,hi 2 hp.2.2⟩
  let u (x : T) := 1+x.2.1/r n
  have hu : Continuous u := by unfold u; fun_prop
  have ht : Continuous (fun x : T ↦ clippedThreshold p r n x.2.1) := by
    unfold clippedThreshold
    exact ((continuous_const.max hu).log (fun x ↦
      ((floor_pos r n).trans_le (le_max_left _ _)).ne')).neg.div_const _
  unfold clipped
  apply Continuous.sub _ (continuous_snd.comp continuous_fst)
  apply continuous_finsetSum
  intro i _
  let g (x : T) := max (floorGap r n) (x.1.1 i-clippedThreshold p r n x.2.1)
  have hg : Continuous g := continuous_const.max
    (((continuous_apply i).comp (continuous_fst.comp continuous_fst)).sub ht)
  have hl : Continuous (fun x : T ↦ log (g x)) := hg.log
    (fun x ↦ ((floor_pos r n).trans_le (le_max_left _ _)).ne')
  exact (GenBetaConditionalFreeFit.logDensity_continuous_comp hl hq hpos).sub hl

noncomputable def data (p : V) (s : IIDSample P (physicalLaw 0 p)) (n : ℕ) (w : Ω) : Data n :=
  ((fun i ↦ s.obs i w),∑ i : Fin n,log (density 0 p (s.obs i w)))

theorem data_measurable {p : V} (hp : p∈positiveDomain) (s : IIDSample P (physicalLaw 0 p)) (n : ℕ) :
    AEMeasurable (data p s n) P := by
  unfold data
  exact (AEMeasurable.of_eval fun i : Fin n ↦ (s.law i).aemeasurable).prodMk
    (Finset.aemeasurable_fun_sum (Finset.univ : Finset (Fin n)) fun i _ ↦
      ((density_measurable hp 0).comp_aemeasurable (s.law (i:Fin n)).aemeasurable).log)

def feasible (p : V) (e : Fin k ↪ Fin 3) (r : ℕ→ℝ)
    (s : IIDSample P (physicalLaw 0 p)) (n : ℕ) (w : Ω) (z : ℝ×F) :=
  scaledNuisance p e n z.2∈positiveDomain ∧ 0<1+z.1/r n ∧
    ∀ i : Fin n,threshold (p 0) (z.1/r n)<s.obs i w

theorem floor_le {r : ℕ→ℝ} {n : ℕ} (hr : 0<r n) :
    floorGap r n≤(r n)⁻¹^2 := by
  unfold floorGap
  rw [abs_of_pos hr]
  exact pow_le_pow_left₀ (inv_nonneg.mpr (by linarith : 0≤1+r n))
    (inv_anti₀ hr (by linarith : r n≤1+r n)) _

/-- Clipping is inactive on any bounded window with a fixed positive
scaled powered-gap clearance. This applies to both mixed regimes. -/
theorem clip_eq_on_clearance {p : V} (hp : p∈positiveDomain) (e : Fin k ↪ Fin 3)
    (r : ℕ→ℝ) (s : IIDSample P (physicalLaw 0 p)) {n : ℕ} {w : Ω} {z : ℝ×F}
    {δ : ℝ} (hδ : 0<δ) (hr : 0<r n) (hr1 : 2≤r n)
    (hr2 : 2*p 0/δ≤r n) (hu : |z.1/r n|≤1/2)
    (hg : ∀ i : Fin n,δ≤r n*transform (p 0) (s.obs i w)+z.1)
    (hq : GenBetaConditionalFreeFit.clip p e n z.2=scaledNuisance p e n z.2) :
    clipped p e r n (data p s n w) z=jointContrast p e r s n w z ∧ feasible p e r s n w z := by
  let u := z.1/r n
  have hw : 0<1+u := by linarith [neg_abs_le u]
  have hw2 : 1+u≤2 := by linarith [le_abs_self u]
  have hf := floor_le hr
  have hI : (r n)⁻¹≤1/2 := by rw [inv_eq_one_div]; exact (div_le_iff₀ hr).mpr (by linarith)
  have hf1 : floorGap r n≤1+u := by
    have H := pow_le_pow_left₀ (inv_nonneg.mpr hr.le) hI 2
    linarith [hf.trans H,neg_abs_le u]
  have hphysical (i : Fin n) : δ/(2*p 0*r n)≤s.obs i w-threshold (p 0) u := by
    have h := hg i
    have h' : δ/r n≤transform (p 0) (s.obs i w)+u := by
      apply (div_le_iff₀ hr).mpr
      dsimp [u]
      rw [add_mul,div_mul_cancel₀ _ hr.ne']
      linarith
    have H := physical_clearance hp.1 hw ((div_pos hδ hr).trans_le h')
    apply le_trans _ H
    have HH := div_le_div_of_nonneg_right h' (mul_nonneg hp.1.le hw.le)
    apply le_trans _ HH
    rw [div_div]
    apply div_le_div_of_nonneg_left hδ.le (mul_pos hr (mul_pos hp.1 hw))
    nlinarith [mul_le_mul_of_nonneg_left hw2 (mul_nonneg hr.le hp.1.le)]
  have hfloor : floorGap r n≤δ/(2*p 0*r n) := by
    have H : (r n)⁻¹≤δ/(2*p 0) := by
      rw [inv_eq_one_div]
      apply (div_le_div_iff₀ hr (mul_pos two_pos hp.1)).mpr
      have h := (div_le_iff₀ hδ).mp hr2
      linarith
    apply hf.trans
    rw [pow_two,show δ/(2*p 0*r n)=δ/(2*p 0)*(r n)⁻¹ by ring]
    exact mul_le_mul_of_nonneg_right H (inv_nonneg.mpr hr.le)
  have ht (i : Fin n) : threshold (p 0) u<s.obs i w :=
    sub_pos.mp ((floor_pos r n).trans_le (hfloor.trans (hphysical i)))
  have hpos : scaledNuisance p e n z.2∈positiveDomain := by
    rw [← hq]
    have hi (i : Fin 3) (h : 0<p i) : 0<GenBetaConditionalFreeFit.clip p e n z.2 i :=
      (half_pos h).trans_le (le_max_left _ _)
    exact ⟨hi 0 hp.1,hi 1 hp.2.1,hi 2 hp.2.2⟩
  refine ⟨?_,hpos,hw,ht⟩
  unfold clipped data jointContrast clippedThreshold
  dsimp only
  rw [max_eq_right (show floorGap r n≤1+z.1/r n from hf1),hq]
  change (∑ i : Fin n,(logDensity (log (max (floorGap r n) (s.obs i w-threshold (p 0) u)))
    (scaledNuisance p e n z.2)-log (max (floorGap r n) (s.obs i w-threshold (p 0) u))))-
    (∑ i : Fin n,log (density 0 p (s.obs i w)))=_
  congr 1
  apply Finset.sum_congr rfl
  intro i _
  rw [max_eq_right (hfloor.trans (hphysical i)),density,ite_eq_left (ht i),log_exp]

end Asymptotics.GenBetaFreeMixedClip
