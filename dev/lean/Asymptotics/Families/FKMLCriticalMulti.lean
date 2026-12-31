module

public import Asymptotics.Families.FKMLCriticalCharge
public import Asymptotics.Families.FKMLCriticalCompare
public import Asymptotics.Families.FKMLMultiLimit
import all Asymptotics.Families.FKMLMultiLimit
import all Asymptotics.Families.FKMLMultiOptimizer
import all Asymptotics.Families.FKMLShiftCompare
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Joint critical limit under a likelihood bound

## Deviations
Issue #142. The local likelihood estimate MultiBound is an explicit
hypothesis. The endpoint reference is the global location-only MLE.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory ProbabilityTheory Filter Topology
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLMixed
open Asymptotics.Face Asymptotics.Endpoint
namespace Asymptotics.FKMLCritical

private theorem reference_rates {R K ε δ : ℝ} (hK : 0 < K)
    (hε : 0 < ε) (hδ : 0 < δ) :
    ∀ᶠ n : ℕ in atTop, ∀ b : ℝ, |criticalRate n * b| ≤ R →
      |(n:ℝ)^((1:ℝ)/2) * b| ≤ R ∧ |b| ≤ δ ∧ R / √(n:ℝ) ≤ δ ∧
      K * n * b ^ 2 ≤ ε / 2 := by
  have hs : Tendsto (fun n : ℕ ↦ R / √(n:ℝ)) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop (tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
  let a := √(ε / 2 / K)
  have ha : 0 < a := by unfold a; positivity
  filter_upwards [eventually_gt_atTop 0, hs.eventually (ge_mem_nhds hδ),
    factor_limit.eventually (eventually_ge_atTop 1),
    factor_limit.eventually (eventually_ge_atTop (R / a))] with n hn hs hf hf' b hb
  have hn' : (0:ℝ) < n := by exact_mod_cast hn
  have hF : 0 < factor n := by linarith
  rw [show criticalRate n = factor n * √(n:ℝ) by
    rw [factor, rate, ← sqrt_eq_rpow, div_mul_cancel₀ _ (by positivity)],
    mul_assoc, abs_mul, abs_of_pos hF] at hb
  have hx := (le_mul_of_one_le_left (abs_nonneg _) hf).trans hb
  rw [← sqrt_eq_rpow]
  refine ⟨hx, ?_, hs, ?_⟩
  · rw [abs_mul, abs_of_pos (by positivity : 0 < √(n:ℝ)), mul_comm] at hx
    exact ((le_div_iff₀ (by positivity)).mpr hx).trans hs
  have hu := le_of_mul_le_mul_left (hb.trans ((div_le_iff₀ ha).mp hf')) hF
  have hv := pow_le_pow_left₀ (abs_nonneg _) hu 2
  rw [sq_abs, mul_pow, sq_sqrt hn'.le, show a^2 = ε/2/K by unfold a; rw [sq_sqrt (by positivity)]] at hv
  rw [mul_assoc, mul_comm K]
  exact (le_div_iff₀ hK).mp hv

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {q : Chart} {Q B : ℕ → Ω → Chart}

omit [IsProbabilityMeasure P] in
/-- Replace a location-only optimum by the critical score in a joint approximation. -/
theorem replace_location {A D : ℕ → Ω → ℝ} {X Y : ℕ → Ω → V}
    {B Z : ℕ → Ω → ℝ}
    (hb : TendstoInMeasure P (fun n w ↦ B n w - Z n w) atTop (fun _ ↦ 0))
    (hx : TendstoInMeasure P (fun n w ↦ (A n w, X n w) - (D n w, Y n w))
      atTop (fun _ ↦ 0))
    {E : ℕ → Ω → ℝ} (he : ∀ n w, |D n w - E n w| ≤ |B n w - Z n w|) :
    TendstoInMeasure P (fun n w ↦ (A n w, X n w) - (E n w, Y n w)) atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_norm] at hx hb ⊢
  intro ε hε
  have hu : ∀ᶠ i in highProbability P,
      ‖(A i.1 i.2, X i.1 i.2) - (D i.1 i.2, Y i.1 i.2)‖ < ε/2 := by
    simpa only [highProbability_iff, not_lt, sub_zero] using hx (ε/2) (by positivity)
  have hv : ∀ᶠ i in highProbability P, |B i.1 i.2 - Z i.1 i.2| < ε/2 := by
    simpa only [highProbability_iff, not_lt, sub_zero, norm_eq_abs] using hb (ε/2) (by positivity)
  suffices ∀ᶠ i in highProbability P,
      ‖(A i.1 i.2, X i.1 i.2) - (E i.1 i.2, Y i.1 i.2)‖ < ε by
    simpa only [not_lt, sub_zero] using highProbability_iff.mp this
  filter_upwards [hu, hv] with i h₁ h₂
  simp only [Prod.mk_sub_mk, Prod.norm_def, max_lt_iff, norm_eq_abs] at h₁ ⊢
  have hh := (he i.1 i.2).trans_lt h₂
  exact ⟨by linarith [h₁.1, abs_sub_le (A i.1 i.2) (D i.1 i.2) (E i.1 i.2)],
    by linarith [h₁.2]⟩

set_option maxHeartbeats 1000000 in
theorem joint_of_bound_and_score (s : IIDSample P unitLaw) (d : Bool) (f : Free) (hq : q ∈ domain)
    (ht : (orient d q).2.1 = 1/2)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1/2))
    (hl : f.loc = true) (hm : ∀ n, AEMeasurable (Q n) P)
    (hfit : MultiFit s hq d f Q)
    (hbound : MultiBound false (fromSide s d) (orient d q)) :
    TendstoInDistribution (fun n w ↦ (displacement d q Q n w, multiError d (!f.loc) q Q n w))
      atTop (fun z : ℝ × V ↦ (z.1, project hr f z.2)) (fun _ ↦ P)
      ((gaussianReal 0 1).prod (multivariateGaussian 0 (info (1/2) (orient d q).2.2))) ∧
    TendstoInMeasure P (fun n w ↦
        (displacement d q Q n w, multiError d (!f.loc) q Q n w) -
          (reference (leftGaps (fromSide s d) (1/2) (orient d q).2.2) n w,
            project hr f (central s d q n w)))
      atTop (fun _ ↦ 0) := by
  let S := holds none (some q.1.2) (some q.2.1) (some q.2.2)
  have hk : q ∈ S := by simp [S, holds, FKMLGlobal.allowed]
  obtain ⟨M,hM⟩ := Strong.selection hq (FKMLRegular.observed s hq) (holds_closed _ _ _ _) hk
  let B := M.estimate
  have hB : GlobalFit s hq (some q.1.2) (some q.2.1) (some q.2.2) B := by
    filter_upwards [hM] with w hw
    filter_upwards [eventually_ge_atTop 3] with n hn using hw.1 n hn
  have hj := (location_joint s d hq ht hr (fun n ↦ (M.measurable_estimate n).aemeasurable)
    hB).continuous_comp (continuous_fst.prodMk ((project_continuous hr f).comp continuous_snd))
  have hQ (n : ℕ) : AEMeasurable
      (fun w ↦ (displacement d q Q n w, multiError d (!f.loc) q Q n w)) P := by
    refine AEMeasurable.prodMk ?_ (multiError_measurable d (!f.loc) q hm n)
    unfold displacement shift lower unit
    cases d <;> simp only [orient, Bool.false_eq_true, ↓reduceIte] <;> fun_prop
  suffices he : TendstoInMeasure P (fun n w ↦
        (displacement d q Q n w, multiError d (!f.loc) q Q n w) -
          (displacement d q B n w, project hr f (central s d q n w)))
      atTop (fun _ ↦ 0) by
    refine ⟨limit_of_sub_tendstoInMeasure hj hQ he, ?_⟩
    have herr := location_error s d hq ht hr (fun n ↦ (M.measurable_estimate n).aemeasurable) hB
    exact replace_location herr he (by intro n w; exact le_rfl)
  rw [tendstoInMeasure_iff_norm]
  intro α hα
  let F (n : ℕ) (w : Ω) := (displacement d q Q n w, multiError d (!f.loc) q Q n w) -
    (displacement d q B n w, project hr f (central s d q n w))
  suffices ∀ᶠ i in highProbability P, ‖F i.1 i.2‖ < α by
    simpa only [F, Function.comp_apply, sub_zero, not_lt] using highProbability_iff.mp this
  apply highProbability_of_bounded (boundedInProbability_of_limit hj)
  intro R hR
  let z := orient d q
  have hr' : z.2.2 ∈ Icc (-1 : ℝ) 1 := ⟨hr.1, by unfold z; linarith [hr.2]⟩
  refine highProbability_of_ae_imp (separation (fromSide s d) hr' hR hα) ?_ ?_
  · intro n
    have hb := hj.forall_aemeasurable n
    simp only [imp_iff_not_or, ofPred_or]
    exact (nullMeasurableSet_le hb.norm aemeasurable_const).compl.union
      (nullMeasurableSet_lt ((hQ n).sub hb).norm aemeasurable_const)
  have hf : f.loc = false → f.scale = true ∧ f.fast = true := by simp [hl]
  have hfB : PivotBase s hq (!f.loc) B := by rw [hl]; exact hB
  have h : MultiBound (!f.loc) (fromSide s d) z := by rw [hl]; exact hbound
  have ht' : z.2.1 ∈ Ico (1/2:ℝ) 1 := by unfold z; rw [ht]; constructor <;> norm_num
  obtain ⟨c,hc,hbound'⟩ := h (R+1) (by positivity)
  obtain ⟨D,hD,hgrowth⟩ := project_growth_bound hr f
  obtain ⟨ε,hε,habs⟩ := absorb_multi (R := R) (lt_min hc hD) (show 0 < α/4 by positivity)
  let η := min ε (ε / 2 / R ^ 2)
  have hη : 0 < η := by unfold η; positivity
  have h₁ : η ≤ ε := min_le_left _ _
  have h₂ : η * R ^ 2 ≤ ε / 2 :=
    (le_div_iff₀ (by positivity)).mp (min_le_right _ _)
  obtain ⟨δ, hδ, K, hK, hcost⟩ := hbound' η hη
  have ht0 : 0 < z.2.1 := by linarith [ht'.1]
  filter_upwards [multi_coordinates s d f hq ht0 hfit, hcost, hfit,
    multi_trial_data_closed s d f hq ht' hr hf hfit hfB R] with w hconv hcw hwFit hw
  filter_upwards [hcw, hw, hwFit, hconv.2.1.eventually (ge_mem_nhds hδ),
    hconv.2.2.eventually (ge_mem_nhds hδ), reference_rates (R := R) hK hε hδ,
    eventually_gt_atTop 0] with n hn hn' hF hm' hx' hrate hn0 hsep hboth
  simp only [Function.comp_apply, Prod.norm_def, Real.norm_eq_abs, max_le_iff] at hboth
  obtain ⟨hb,hY⟩ := hboth
  let b := shift z (orient d (B n w))
  obtain ⟨hclear,hfar⟩ := hsep b hb
  obtain ⟨hbR,hbδ,hyR,hbk⟩ := hrate b hb
  have htZ : z.2.1 = 1/2 := ht
  rw [← htZ] at hbR hclear hfar
  let x := multiCoord (!f.loc) z (orient d (Q n w))
  let X := √(n : ℝ) • x
  let Z := central s d q n w
  let Y := project hr f Z
  let y := (√(n : ℝ))⁻¹ • Y
  have hX : X ∈ cone z.2.1 z.2.2 f :=
    multiCoord_mem (orient_domain d hq) ht0 ⟨orient_domain d hF.1.1,hF.1.2⟩ hf n
  have hY' : Y ∈ cone z.2.1 z.2.2 f := by
    rw [htZ]
    exact (argmax_spec (cone_closed _ _ f) (cone_zero _ _ f)
      (matrixInformation (moments_closed (by constructor <;> norm_num :
        (1/2:ℝ) ∈ Ico (1/2) 1) hr).posDef) Z).1
  obtain ⟨hkx,hky,hdx,hdy,hd,hg,⟨u,hu,hsum⟩,hcmp⟩ := hn' hbR Y hY' hY
  have hYn : |‖Y‖| ≤ R := by rw [abs_of_nonneg (norm_nonneg _)]; exact hY
  have hs := sqrt_pos.mpr (Nat.cast_pos.mpr hn0 : (0 : ℝ) < n)
  have heq : √(n : ℝ) • y = Y := smul_inv_smul₀ hs.ne' _
  have hyn : ‖y‖ = ‖Y‖ / √(n : ℝ) := by
    simp [y,norm_smul,abs_of_pos hs,div_eq_inv_mul]
  have hyδ : ‖y‖ ≤ δ := by
    rw [hyn]
    exact (div_le_div_of_nonneg_right hY hs.le).trans hyR
  have hfit' := hn _ b x y hm' hbδ hx' hyδ (hbR.trans (by linarith))
    (by rw [heq]; exact le_trans hY (by linarith)) hclear hkx hky hdx hdy hd hg u hu hsum
  dsimp only at hfit'
  rw [heq, add_assoc (_ - _)] at hfit'
  rw [htZ] at hX
  have hgrowth' := hgrowth Z X hX
  have hZ : Z = normalizedScore (fromSide s d) (score (1/2) z.2.2) n w := by
    unfold Z central; rw [ht]
  unfold cost at hgrowth'
  rw [hZ, ← htZ] at hgrowth'
  have hcost' := charge_cost (x := ‖x‖) hn0 hη h₁ h₂ hbk hYn
  have hxn : ‖X‖ = √(n : ℝ) * ‖x‖ := by simp [X, norm_smul, abs_of_pos hs]
  rw [← hyn, ← hxn] at hcost'
  have hcombined := (multi_cost hc hD (Finset.sum_nonneg fun _ _ ↦ sq_nonneg _) (sq_nonneg _)
    hcmp hgrowth' hfit').trans hcost'
  obtain ⟨hnear,hsmall⟩ := habs X Y _ hY (Finset.sum_nonneg fun _ _ ↦ sq_nonneg _) hcombined
  unfold F
  rw [Prod.mk_sub_mk, Prod.norm_def, max_lt_iff, Real.norm_eq_abs]
  refine ⟨?_, hnear.trans (by linarith)⟩
  unfold displacement
  rw [← mul_sub]
  by_contra! hfar'
  have hu' := hfar _ hfar'
  nlinarith only [hu'.trans_lt hsmall, sq_nonneg α]

theorem joint_of_bound (s : IIDSample P unitLaw) (d : Bool) (f : Free) (hq : q ∈ domain)
    (ht : (orient d q).2.1 = 1/2)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1/2))
    (hl : f.loc = true) (hm : ∀ n, AEMeasurable (Q n) P)
    (hfit : MultiFit s hq d f Q)
    (hbound : MultiBound false (fromSide s d) (orient d q)) :
    TendstoInDistribution (fun n w ↦ (displacement d q Q n w, multiError d (!f.loc) q Q n w))
      atTop (fun z : ℝ × V ↦ (z.1, project hr f z.2)) (fun _ ↦ P)
      ((gaussianReal 0 1).prod (multivariateGaussian 0 (info (1/2) (orient d q).2.2))) :=
  (joint_of_bound_and_score s d f hq ht hr hl hm hfit hbound).1

end Asymptotics.FKMLCritical
