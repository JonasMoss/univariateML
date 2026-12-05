module

public import Asymptotics.Families.GEVSeamExpansion
public import Asymptotics.Families.GEVSeamClearance
public import Asymptotics.Families.FrechetMajorantComparison
public import Asymptotics.Basic.Gaussian
public import Asymptotics.Families.MovingSupportSlack

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal Matrix InnerProductSpace

namespace Asymptotics.GEVRegular.Seam

local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)

local notation "p" => (!₂[0,1,0] : V)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

private theorem good_inter {G H : ℕ → Set Ω}
    (hG : Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0))
    (hH : Tendsto (fun n ↦ P (H n)ᶜ) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P (G n ∩ H n)ᶜ) atTop (𝓝 0) := by
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa using hG.add hH) (Eventually.of_forall fun _ ↦ bot_le)
  exact Eventually.of_forall fun n ↦ by rw [compl_inter]; exact measure_union_le _ _


theorem box_mem_domain {q : V} (hq : q∈localBox) : q∈seamFitDomain := by
  have h := abs_le.mp hq.2.2.2
  change 0<q 1 ∧ -1≤q 2 ∧ q 2≤1
  exact ⟨by linarith [hq.2.1],by linarith [h.1],by linarith [h.2]⟩

theorem upper_majorizes {q : V} (hq : q∈localBox) (x : ℝ) :
    seamVectorLog x q≤(VUpper x q:EReal) := by
  exact seamUpper_majorizes (box_mem_domain hq)
    (by change -1/2<q 2; linarith [(abs_le.mp hq.2.2.2).1])
    (by change q 2≤1/2; linarith [(abs_le.mp hq.2.2.2).2])

theorem upper_eq_when_clear {q : V} (hq : q∈localBox) {x r B : ℝ}
    (hr : 0≤r) (hnear : ‖q-p‖≤r) (hx : |x|≤B)
    (hsmall : 2*r*(B+1)≤1/2) :
    seamVectorLog x q=(VUpper x q:EReal) := by
  have hξ : |q 2|≤r := by
    have h := (PiLp.norm_apply_le (q-p) (2:Fin 3)).trans hnear
    simpa using h
  have hs : 0<q 1 := by linarith [hq.2.1]
  have hz : |standardized (-x) (Frechet.physicalV q)|≤2*(B+1) := by
    unfold standardized Frechet.physicalV
    simp only [neg_neg,abs_div,abs_of_pos hs]
    apply (div_le_iff₀ hs).mpr
    have h := (abs_sub x (q 0)).trans (add_le_add hx hq.1)
    have hB : 0≤B+1 := by linarith [abs_nonneg x]
    nlinarith [mul_le_mul_of_nonneg_right hq.2.1 (show 0≤2*(B+1) by positivity)]
  have hw : |q 2*standardized (-x) (Frechet.physicalV q)|≤1/2 := by
    rw [abs_mul]
    exact (mul_le_mul hξ hz (abs_nonneg _) hr).trans (by linarith)
  have ha : 0<supportArg (-x) (Frechet.physicalV q) := by
    change 0<1+q 2*standardized (-x) (Frechet.physicalV q)
    linarith [(abs_le.mp hw).1]
  unfold seamVectorLog VUpper
  have hArg : -1/2≤(Frechet.physicalV q).2.2*standardized (-x) (Frechet.physicalV q) := by change -1/2≤q 2*standardized (-x) (Frechet.physicalV q); linarith [(abs_le.mp hw).1]
  rw [seamLog_eq (box_mem_domain hq) ha,seamUpper_eq hArg]

variable {d : ℕ}
local notation "F" => EuclideanSpace ℝ (Fin d)

theorem slice_consistent_near
    (s : IIDSample P Frechet.standardLaw) (A : F →L[ℝ] V) (ha : Isometry A)
    (t : F) (m : EstimatorSequence Ω F)
    (slack : ℕ → Ω → ℝ) (hs0 : ∀ n w, 0≤slack n w)
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : Frechet.ExtendedNearMaximizes s (fun x z ↦ seamVectorLog x (Held.chart A p t z))
      (Held.chart A p t ⁻¹' seamFitDomain) m slack) :
    Consistent P m.estimate t := by
  let f := Held.chart A p t
  let D := f ⁻¹' seamFitDomain
  let C := extendedMeanGap s (fun x ↦ -x-Real.exp (-x)) (fun x z ↦ seamVectorLog x (f z))
  have hf : Isometry f := Held.chart_isometry A ha p t
  have hft : f t=p := by simp [f,Held.chart]
  apply consistent_of_positive_excludes m (K:=D) (C:=C) (domain:=D)
    (slack:=slack) ?_ ?_ hs ?_
  · refine ⟨1,one_pos,fun _ ↦ univ,by simp,?_⟩
    intro n w hw q hq
    exact False.elim (hq.2 hq.1)
  · intro ε hε
    obtain ⟨δ,hδ,G,hG,h⟩ := seam_full_domain_excludes s hε
    refine ⟨δ,hδ,G,hG,?_⟩
    intro n w hw z hz
    exact h n w hw (f z) ⟨hz.1,by change ε≤dist (f z) p; rw [← hft,hf.dist_eq]; exact hz.2⟩
  · apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le)
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    apply measure_mono
    intro w hw hfit
    apply hw
    have ht : t∈D := by change f t∈seamFitDomain; rw [hft]; exact seam_truth_mem
    have hcomp := hfit.2 t ht
    change (∑ i∈Finset.range n,seamVectorLog (s.obs i w) (f t))≤_ at hcomp
    rw [hft] at hcomp
    have he : (∑ i∈Finset.range n,seamVectorLog (s.obs i w) p)=
        ((∑ i∈Finset.range n,(-s.obs i w-Real.exp (-s.obs i w))):ℝ) := by
      rw [Frechet.coe_sum_ereal]
      apply Finset.sum_congr rfl
      intro i hi
      exact seam_truth_logE _
    rw [he] at hcomp
    refine ⟨hfit.1,?_⟩
    apply extendedMeanGap_le_of_competitive s hn (hs0 n w)
    apply hcomp.trans
    apply add_le_add_right
    apply EReal.coe_le_coe_iff.mpr
    have hnR : (1:ℝ)≤n := by exact_mod_cast hn
    nlinarith [mul_nonneg (sub_nonneg.mpr hnR) (hs0 n w)]

/-- Full extended likelihood on any affine isometric slice through an
interior physical truth. The majorant bounds every fitted competitor,
whereas the tight quadratic oracle agrees with the true likelihood. -/
theorem slice_mle_limit_near_of_consistent
    (s : IIDSample P Frechet.standardLaw) (A : F →L[ℝ] V) (ha : Isometry A)
    (t : F) (m : EstimatorSequence Ω F)
    (slack : ℕ → Ω → ℝ) (hs0 : ∀ n w, 0≤slack n w)
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hcons : Consistent P m.estimate t)
    (hm : Frechet.ExtendedNearMaximizes s (fun x z ↦ seamVectorLog x (Held.chart A p t z))
      (Held.chart A p t ⁻¹' seamFitDomain) m slack) :
    Consistent P m.estimate t ∧ Efficient P m.estimate t
      (Held.information A seamInformation) := by
  let f := Held.chart A p t
  let D := f ⁻¹' seamFitDomain
  have hf := Held.chart_isometry A ha p t
  have hft : f t=p := by simp [f,Held.chart]
  let I := Held.information A seamInformation
  have M := Held.scoreMoments_restrict
    seam_scoreMoments A ha.injective
  let u := normalizedScore s (fun x ↦ A.adjoint (seamScore x))
  let a := rootNError m.estimate t
  let b (n : ℕ) (w : Ω) := op I⁻¹ (u n w)
  have hCLT : TendstoInDistribution b atTop id (fun _ ↦ P) (multivariateGaussian 0 I⁻¹) :=
    M.inverse_information_clt s
  have hsym (x y : F) : ⟪op I x,y⟫_ℝ=⟪op I y,x⟫_ℝ :=
    (information_inner_comm M.posDef.isHermitian x y).trans (real_inner_comm _ _)
  have hpos (x : F) (hx : x≠0) : 0<⟪op I x,x⟫_ℝ := by
    rw [real_inner_comm,Matrix.inner_toEuclideanCLM]
    simpa using M.posDef.dotProduct_mulVec_pos
      (show WithLp.ofLp x≠0 from fun h ↦ hx (WithLp.ofLp_injective 2 h))
  obtain ⟨k,hk,hbound⟩ := exists_quadratic_lower_bound (op I) hpos
  have hunit := (Matrix.isUnit_iff_isUnit_det I).mp M.posDef.isUnit
  have hmid (n : ℕ) (w : Ω) : op I (b n w)=u n w := by
    unfold b
    rw [← mul_apply_eq_comp,← map_mul,Matrix.mul_nonsing_inv I hunit,map_one]
    rfl
  let θb (n : ℕ) (w : Ω) := t+(Real.sqrt (n:ℝ))⁻¹ • b n w
  let C (n : ℕ) (w : Ω) (z : F) :=
    sampleLogLikelihood s (VUpper) n w p-sampleLogLikelihood s (VUpper) n w (f z)
  let q (n : ℕ) (w : Ω) (v : F) := ⟪op I v,v⟫_ℝ/2-⟪u n w,v⟫_ℝ
  have he := MovingSupport.limit_of_local_comparison_slack
    (a:=a) (b:=b) (fun n ↦ (((m.measurable_estimate n).sub_const t).const_smul
      (Real.sqrt (n:ℝ))).aemeasurable) hCLT hk
    (qa:=fun n w ↦ q n w (a n w)) (qb:=fun n w ↦ q n w (b n w))
    (Aa:=fun n w ↦ C n w (m.estimate n w)) (Ab:=fun n w ↦ C n w (θb n w)) ?_
  · exact ⟨hcons,M.posDef,he.2⟩
  intro ε hε
  let window := Frechet.window
  obtain ⟨r,hr,hrsub,hscale,G,hG,hcurv⟩ := seam_curvature_lln s hε
  let H (n : ℕ) : Set Ω := {w | dist (m.estimate n w) t<r}
  let J (n : ℕ) : Set Ω := {w | ‖b n w‖<Real.sqrt (n:ℝ)*window n}
  let K (n : ℕ) : Set Ω := {w | m.estimate n w∈D ∧
    (∀ z∈D, (∑ i∈Finset.range n,seamVectorLog (s.obs i w) (f z))≤
      (∑ i∈Finset.range n,seamVectorLog (s.obs i w) (f (m.estimate n w)))+(slack n w:EReal))}
  let L (n : ℕ) : Set Ω := {w | ¬∃ i : Fin n, tailWindow n≤|s.obs i w|}
  let W (n : ℕ) : Set Ω := {w | window n≤r ∧ 2*window n*(tailWindow n+1)≤1/2}
  have hH : Tendsto (fun n ↦ P (H n)ᶜ) atTop (𝓝 0) := by
    simpa only [H,compl_ofPred,not_lt] using (tendstoInMeasure_iff_dist.mp hcons) r hr
  have hJ : Tendsto (fun n ↦ P (J n)ᶜ) atTop (𝓝 0) := by
    simpa only [J,compl_ofPred,not_lt] using MovingSupport.tight_shrinking_window
      (boundedInProbability_of_limit hCLT) Frechet.rootN_window_tendsto
  have hK : Tendsto (fun n ↦ P (K n)ᶜ) atTop (𝓝 0) := hm
  have hL : Tendsto (fun n ↦ P (L n)ᶜ) atTop (𝓝 0) := by
    simpa only [L,compl_ofPred,not_not] using tailWindow_failure s
  have hW : Tendsto (fun n ↦ P (W n)ᶜ) atTop (𝓝 0) := by
    apply tendsto_const_nhds.congr'
    filter_upwards [Frechet.window_tendsto_zero.eventually (eventually_lt_nhds hr),
      window_tail_tendsto.eventually (eventually_lt_nhds (by norm_num : (0:ℝ)<1/4))] with n hn hn'
    have hw : W n=univ := by
      ext w
      simp only [W,mem_setOf_eq,mem_univ,iff_true]
      exact ⟨hn.le,by dsimp [window]; linarith⟩
    simp [hw]
  let S (n : ℕ) : Set Ω := {w | slack n w≤ε}
  have hS : Tendsto (fun n ↦ P (S n)ᶜ) atTop (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      ((tendstoInMeasure_iff_norm.mp hs) ε hε) (Eventually.of_forall fun _ ↦ bot_le)
    exact Eventually.of_forall fun n ↦ measure_mono (fun w hw ↦ by
      have hh : ε<slack n w := lt_of_not_ge hw
      simpa [Real.norm_eq_abs,abs_of_nonneg (hs0 n w)] using hh.le)
  refine ⟨fun n ↦ (((((G n∩H n)∩J n)∩K n)∩L n)∩W n)∩S n,
    good_inter (good_inter (good_inter (good_inter (good_inter (good_inter hG hH) hJ) hK) hL) hW) hS,?_⟩
  intro n w hw
  obtain ⟨⟨⟨⟨⟨⟨hwG,hwH⟩,hwJ⟩,hwK⟩,hwL⟩,hwW⟩,hwS⟩ := hw
  obtain ⟨hn,hcurv'⟩ := hcurv n w hwG
  have hs : 0<Real.sqrt (n:ℝ) := Real.sqrt_pos.mpr (by exact_mod_cast hn)
  have hnear : dist (θb n w) t<window n := by
    rw [dist_eq_norm,show θb n w-t=(Real.sqrt (n:ℝ))⁻¹ • b n w by
      unfold θb; abel,norm_smul,Real.norm_of_nonneg (inv_nonneg.mpr hs.le),← div_eq_inv_mul]
    exact (div_lt_iff₀ hs).mpr (by rw [mul_comm]; exact hwJ)
  have hθb : f (θb n w)∈Metric.closedBall p r := by
    rw [Metric.mem_closedBall,← hft,hf.dist_eq]
    exact hnear.le.trans hwW.1
  have hθa : f (m.estimate n w)∈Metric.closedBall p r := by
    rw [Metric.mem_closedBall,← hft,hf.dist_eq]
    exact hwH.le
  have hbscale : Real.sqrt (n:ℝ) • (θb n w-t)=b n w := by
    unfold θb
    rw [add_sub_cancel_left,smul_smul,mul_inv_cancel₀ hs.ne',one_smul]
  have hproj (z : F) :
      Real.sqrt (n:ℝ) • (f z-p)=A (Real.sqrt (n:ℝ) • (z-t)) := by
    simp [f,Held.chart,map_smul]
  have hu : u n w=A.adjoint (normalizedScore s seamScore n w) := by
    simp [u,normalizedScore,map_smul,map_sum]
  have hexp (z : F) (hz : f z∈Metric.closedBall p r) :
      |C n w z-q n w (Real.sqrt (n:ℝ) • (z-t))|≤ε*‖Real.sqrt (n:ℝ) • (z-t)‖^2 := by
    have H := vector_relative_expansion s hr hε.le hrsub hn w hcurv' _ hz
    dsimp only at H
    rw [hproj,← Held.information_quadratic,← ContinuousLinearMap.adjoint_inner_left,← hu,
      ha.norm_map_of_map_zero (map_zero A)] at H
    exact H
  have haexp := hexp _ hθa
  have hbexp := hexp _ hθb
  rw [hbscale] at hbexp
  refine ⟨quadratic_growth (op I) hsym hbound (hmid n w) (a n w),?_,?_,?_⟩
  · exact haexp.trans (mul_le_mul_of_nonneg_left (le_add_of_nonneg_left (norm_nonneg _)) hε.le)
  · exact hbexp.trans (mul_le_mul_of_nonneg_left (le_add_of_nonneg_left (norm_nonneg _)) hε.le)
  · have hba : ∑ i∈Finset.range n,seamVectorLog (s.obs i w) (f (θb n w)) ≤
        (∑ i∈Finset.range n,seamVectorLog (s.obs i w) (f (m.estimate n w)))+(slack n w:EReal) :=
      hwK.2 (θb n w) (box_mem_domain (hscale _ hθb))
    have hB : (∑ i∈Finset.range n,seamVectorLog (s.obs i w) (f (θb n w))) =
        ((sampleLogLikelihood s (VUpper) n w (f (θb n w)) : ℝ):EReal) := by
      unfold sampleLogLikelihood
      rw [Frechet.coe_sum_ereal]
      apply Finset.sum_congr rfl
      intro i hi
      apply upper_eq_when_clear (r:=window n) (B:=tailWindow n) (hscale _ hθb) (by exact (Real.rpow_pos_of_pos (by positivity) _).le)
      · rw [← dist_eq_norm,← hft,hf.dist_eq]
        exact hnear.le
      · exact (lt_of_not_ge (fun h ↦ hwL ⟨⟨i,Finset.mem_range.mp hi⟩,h⟩)).le
      · exact hwW.2
    have hA : (∑ i∈Finset.range n,seamVectorLog (s.obs i w) (f (m.estimate n w))) ≤
        ((sampleLogLikelihood s (VUpper) n w (f (m.estimate n w)) : ℝ):EReal) := by
      unfold sampleLogLikelihood
      rw [Frechet.coe_sum_ereal]
      exact Finset.sum_le_sum fun i hi ↦ upper_majorizes (hscale _ hθa) _
    have hh := hba.trans (add_le_add_left hA (slack n w:EReal))
    rw [hB,← EReal.coe_add] at hh
    have hh' := EReal.coe_le_coe_iff.mp hh
    unfold C
    change slack n w≤ε at hwS
    linarith

theorem held_mle_limit_near (s : IIDSample P Frechet.standardLaw) (e : Fin d ↪ Fin 3)
    (m : EstimatorSequence Ω F) (slack : ℕ → Ω → ℝ) (hs0 : ∀ n w,0≤slack n w)
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : Frechet.ExtendedNearMaximizes s
      (fun x z ↦ seamVectorLog x (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z))
      (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) ⁻¹' seamFitDomain) m slack) :
    Consistent P m.estimate (Held.freeTruth e p) ∧ Efficient P m.estimate (Held.freeTruth e p)
      (seamInformation.submatrix e e) := by
  have hc := slice_consistent_near s (Held.includeCoordinates e) (Held.includeCoordinates_isometry e)
    (Held.freeTruth e p) m slack hs0 hs hm
  have H := slice_mle_limit_near_of_consistent s (Held.includeCoordinates e)
    (Held.includeCoordinates_isometry e) (Held.freeTruth e p) m slack hs0 hs hc hm
  rwa [Held.includeCoordinates_information] at H

theorem mle_limit_near (s : IIDSample P Frechet.standardLaw) (m : EstimatorSequence Ω V)
    (slack : ℕ → Ω → ℝ) (hs0 : ∀ n w,0≤slack n w)
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : Frechet.ExtendedNearMaximizes s seamVectorLog seamFitDomain m slack) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p seamInformation := by
  let e := Function.Embedding.refl (Fin 3)
  have ht : Held.freeTruth e p=p := rfl
  have hc : Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p)=id := by
    funext z; ext i; exact Held.chart_free e p z i
  have hm' : Frechet.ExtendedNearMaximizes s
      (fun x z ↦ seamVectorLog x (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z))
      (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) ⁻¹' seamFitDomain) m slack := by
    simpa only [hc,id_eq,preimage_id] using hm
  have H := held_mle_limit_near s e m slack hs0 hs hm'
  simpa only [ht,show seamInformation.submatrix e e=seamInformation from rfl] using H

end Asymptotics.GEVRegular.Seam
end
