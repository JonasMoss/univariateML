module

public import Asymptotics.Families.GEVNegativeExpansion
public import Asymptotics.Families.GEVNegativeClearance
public import Asymptotics.Families.FrechetMajorantComparison
public import Asymptotics.Basic.Gaussian
public import Asymptotics.Families.MovingSupportSlack

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal Matrix InnerProductSpace

namespace Asymptotics.GEVRegular.Negative

local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

private theorem good_inter {G H : ℕ → Set Ω}
    (hG : Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0))
    (hH : Tendsto (fun n ↦ P (H n)ᶜ) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P (G n ∩ H n)ᶜ) atTop (𝓝 0) := by
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa using hG.add hH) (Eventually.of_forall fun _ ↦ bot_le)
  exact Eventually.of_forall fun n ↦ by rw [compl_inter]; exact measure_union_le _ _


@[expose] noncomputable def VLogE (x : ℝ) (q : V) : EReal :=
  if q 1<x then (UnivariateML.Weibull.logDensity (-q 0) (q 2) (x-q 1):EReal) else ⊥

theorem upper_majorizes {p q : V} (hp : p∈vectorDomain) (hq : q∈vectorDomain)
    {x : ℝ} (hx : p 1<x) (hs : p 2/2≤q 2) :
    VLogE x q≤(VUpper p x q:EReal) := by
  by_cases h : q 1<x
  · rw [VLogE,ite_eq_left h]
    exact EReal.coe_le_coe_iff.mpr (feasible_log_le_upperLog
      (physicalV_mem.mpr hp) (physicalV_mem.mpr hq) hx h hs)
  · rw [VLogE,ite_eq_right h]
    exact bot_le

theorem upper_eq_when_close {p q : V} (hp : p∈vectorDomain) (hq : q∈vectorDomain)
    {x : ℝ} (hx : p 1<x) (hclose : q 1-p 1≤(x-p 1)/2) :
    VLogE x q=(VUpper p x q:EReal) := by
  have hq' : q 1<x := by linarith
  have hcut : cutoff (physicalV p) x≤(x-p 1)/2 := min_le_left _ _
  have h : cutoff (physicalV p) x≤x-q 1 := by linarith
  change cutoff (physicalV p) x≤x-(physicalV q).2.1 at h
  rw [VLogE,ite_eq_left hq',VUpper,
    upperLog_eq_weibull (physicalV_mem.mpr hp) (physicalV_mem.mpr hq) hx,
    majorantGap,boundedGap_eq (cutoff_pos (physicalV_mem.mpr hp) hx) h]
  rfl

theorem all_above_truth_ae {p : V} (hp : p∈vectorDomain) (hzero : p 1=0)
    (s : IIDSample P (law (physicalV p))) : ∀ᵐ w ∂P, ∀ i : ℕ, p 1<s.obs i w := by
  apply ae_all_iff.mpr
  intro i
  have h := ae_above_threshold (physicalV_mem.mpr hp) hzero
  rw [← (s.law i).map_eq] at h
  exact ae_of_ae_map (s.law i).aemeasurable h

variable {d : ℕ}
local notation "F" => EuclideanSpace ℝ (Fin d)

/-- Full extended likelihood on any affine isometric slice through an
interior physical truth. The majorant bounds every fitted competitor,
whereas the tight quadratic oracle agrees with the true likelihood. -/
theorem slice_mle_limit_near_of_consistent {p : V} (hp : p∈vectorInterior) (hzero : p 1=0)
    (s : IIDSample P (law (physicalV p))) (A : F →L[ℝ] V) (ha : Isometry A)
    (t : F) (m : EstimatorSequence Ω F)
    (slack : ℕ → Ω → ℝ) (hs0 : ∀ n w, 0≤slack n w)
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hcons : Consistent P m.estimate t)
    (hm : Frechet.ExtendedNearMaximizes s (fun x z ↦ VLogE x (Held.chart A p t z))
      (Held.chart A p t ⁻¹' vectorDomain) m slack) :
    Consistent P m.estimate t ∧ Efficient P m.estimate t
      (Held.information A (Frechet.information (p 0) (p 2))) := by
  let f := Held.chart A p t
  let D := f ⁻¹' vectorDomain
  have hf := Held.chart_isometry A ha p t
  have hft : f t=p := by simp [f,Held.chart]
  let I := Held.information A (Frechet.information (p 0) (p 2))
  have M := Held.scoreMoments_restrict
    (distance_scoreMoments hp.1 hp.2) A ha.injective
  let u := normalizedScore s (fun x ↦ A.adjoint (distanceScore (p 0) (p 2) x))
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
    sampleLogLikelihood s (VUpper p) n w p-sampleLogLikelihood s (VUpper p) n w (f z)
  let q (n : ℕ) (w : Ω) (v : F) := ⟪op I v,v⟫_ℝ/2-⟪u n w,v⟫_ℝ
  have he := MovingSupport.limit_of_local_comparison_slack
    (a:=a) (b:=b) (fun n ↦ (((m.measurable_estimate n).sub_const t).const_smul
      (Real.sqrt (n:ℝ))).aemeasurable) hCLT hk
    (qa:=fun n w ↦ q n w (a n w)) (qb:=fun n w ↦ q n w (b n w))
    (Aa:=fun n w ↦ C n w (m.estimate n w)) (Ab:=fun n w ↦ C n w (θb n w)) ?_
  · exact ⟨hcons,M.posDef,he.2⟩
  intro ε hε
  have hβ0 : 1/(-p 0)< (1/2:ℝ) := (div_lt_iff₀ (by linarith [hp.1] : 0< -p 0)).mpr (by linarith [hp.1])
  obtain ⟨β,hβ,hβ'⟩ := exists_between hβ0
  have hβpos : 0<β := (div_pos one_pos (by linarith [hp.1])).trans hβ
  let window (n : ℕ) := clearance (p 2) β n/2
  obtain ⟨r,hr,hrsub,hscale,G,hG,hcurv⟩ := vector_curvature_lln hp hzero s hε
  let H (n : ℕ) : Set Ω := {w | dist (m.estimate n w) t<r}
  let J (n : ℕ) : Set Ω := {w | ‖b n w‖<Real.sqrt (n:ℝ)*window n}
  let K (n : ℕ) : Set Ω := {w | m.estimate n w∈D ∧
    (∀ z∈D, (∑ i∈Finset.range n,VLogE (s.obs i w) (f z))≤
      (∑ i∈Finset.range n,VLogE (s.obs i w) (f (m.estimate n w)))+(slack n w:EReal))}
  let T : Set Ω := {w | ∀ i : ℕ, p 1<s.obs i w}
  let L (n : ℕ) : Set Ω := {w | ¬∃ i : Fin n, s.obs i w≤clearance (p 2) β n}
  let W (n : ℕ) : Set Ω := {w | window n≤r}
  have hH : Tendsto (fun n ↦ P (H n)ᶜ) atTop (𝓝 0) := by
    simpa only [H,compl_ofPred,not_lt] using (tendstoInMeasure_iff_dist.mp hcons) r hr
  have hJ : Tendsto (fun n ↦ P (J n)ᶜ) atTop (𝓝 0) := by
    simpa only [J,compl_ofPred,not_lt] using MovingSupport.tight_shrinking_window
      (boundedInProbability_of_limit hCLT) (rootN_clearance_tendsto hp.2 hβ')
  have hK : Tendsto (fun n ↦ P (K n)ᶜ) atTop (𝓝 0) := hm
  have hT : Tendsto (fun _ : ℕ ↦ P Tᶜ) atTop (𝓝 0) := by
    rw [show P Tᶜ=0 from mem_ae_iff.mp (all_above_truth_ae hp hzero s)]
    exact tendsto_const_nhds
  have hpD := physicalV_mem.mpr (vectorInterior_subset hp)
  have hL : Tendsto (fun n ↦ P (L n)ᶜ) atTop (𝓝 0) := by
    simpa only [L,compl_ofPred,not_not] using clearance_failure hp.2 hp.1 hβ s
  have hW : Tendsto (fun n ↦ P (W n)ᶜ) atTop (𝓝 0) := by
    apply tendsto_const_nhds.congr'
    have hl : Tendsto window atTop (𝓝 0) := by
      have H := (clearance_tendsto_zero (a:=p 2) hβpos).div_const 2
      simpa [window] using H
    filter_upwards [hl.eventually (eventually_lt_nhds hr)] with n hn
    have hw : W n=univ := by ext w; simp [W,hn.le]
    simp [hw]
  let S (n : ℕ) : Set Ω := {w | slack n w≤ε}
  have hS : Tendsto (fun n ↦ P (S n)ᶜ) atTop (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      ((tendstoInMeasure_iff_norm.mp hs) ε hε) (Eventually.of_forall fun _ ↦ bot_le)
    exact Eventually.of_forall fun n ↦ measure_mono (fun w hw ↦ by
      have hh : ε<slack n w := lt_of_not_ge hw
      simpa [Real.norm_eq_abs,abs_of_nonneg (hs0 n w)] using hh.le)
  refine ⟨fun n ↦ ((((((G n∩H n)∩J n)∩K n)∩T)∩L n)∩W n)∩S n,
    good_inter (good_inter (good_inter (good_inter (good_inter (good_inter (good_inter hG hH) hJ) hK) hT) hL) hW) hS,?_⟩
  intro n w hw
  obtain ⟨⟨⟨⟨⟨⟨⟨hwG,hwH⟩,hwJ⟩,hwK⟩,hwT⟩,hwL⟩,hwW⟩,hwS⟩ := hw
  obtain ⟨hn,hcurv'⟩ := hcurv n w hwG
  have hs : 0<Real.sqrt (n:ℝ) := Real.sqrt_pos.mpr (by exact_mod_cast hn)
  have hnear : dist (θb n w) t<window n := by
    rw [dist_eq_norm,show θb n w-t=(Real.sqrt (n:ℝ))⁻¹ • b n w by
      unfold θb; abel,norm_smul,Real.norm_of_nonneg (inv_nonneg.mpr hs.le),← div_eq_inv_mul]
    exact (div_lt_iff₀ hs).mpr (by rw [mul_comm]; exact hwJ)
  have hθb : f (θb n w)∈Metric.closedBall p r := by
    rw [Metric.mem_closedBall,← hft,hf.dist_eq]
    exact hnear.le.trans hwW
  have hθa : f (m.estimate n w)∈Metric.closedBall p r := by
    rw [Metric.mem_closedBall,← hft,hf.dist_eq]
    exact hwH.le
  have hbscale : Real.sqrt (n:ℝ) • (θb n w-t)=b n w := by
    unfold θb
    rw [add_sub_cancel_left,smul_smul,mul_inv_cancel₀ hs.ne',one_smul]
  have hobs : ∀ i∈Finset.range n, p 1<s.obs i w := fun i _ ↦ hwT i
  have hproj (z : F) :
      Real.sqrt (n:ℝ) • (f z-p)=A (Real.sqrt (n:ℝ) • (z-t)) := by
    simp [f,Held.chart,map_smul]
  have hu : u n w=A.adjoint (normalizedScore s (distanceScore (p 0) (p 2)) n w) := by
    simp [u,normalizedScore,map_smul,map_sum]
  have hexp (z : F) (hz : f z∈Metric.closedBall p r) :
      |C n w z-q n w (Real.sqrt (n:ℝ) • (z-t))|≤ε*‖Real.sqrt (n:ℝ) • (z-t)‖^2 := by
    have H := vector_relative_expansion hp hzero s hr hε.le hrsub hn w hobs hcurv' _ hz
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
  · have hba : ∑ i∈Finset.range n,VLogE (s.obs i w) (f (θb n w)) ≤
        (∑ i∈Finset.range n,VLogE (s.obs i w) (f (m.estimate n w)))+(slack n w:EReal) :=
      hwK.2 (θb n w) (vectorInterior_subset (hrsub hθb))
    have hB : (∑ i∈Finset.range n,VLogE (s.obs i w) (f (θb n w))) =
        ((sampleLogLikelihood s (VUpper p) n w (f (θb n w)) : ℝ):EReal) := by
      unfold sampleLogLikelihood
      rw [Frechet.coe_sum_ereal]
      apply Finset.sum_congr rfl
      intro i hi
      apply upper_eq_when_close (vectorInterior_subset hp) (hrsub hθb) (hobs i hi)
      have hci : clearance (p 2) β n<s.obs i w :=
        lt_of_not_ge (fun h ↦ hwL ⟨⟨i,Finset.mem_range.mp hi⟩,h⟩)
      have hdist : ‖f (θb n w)-p‖≤window n := by
        rw [← dist_eq_norm,← hft,hf.dist_eq]
        exact hnear.le
      have hcoord : (f (θb n w)) 1-p 1≤‖f (θb n w)-p‖ := by
        exact (le_abs_self _).trans (by simpa [Real.norm_eq_abs] using
          (PiLp.norm_apply_le (f (θb n w)-p) 1))
      dsimp [window] at hdist
      linarith [hzero]
    have hA : (∑ i∈Finset.range n,VLogE (s.obs i w) (f (m.estimate n w))) ≤
        ((sampleLogLikelihood s (VUpper p) n w (f (m.estimate n w)) : ℝ):EReal) := by
      unfold sampleLogLikelihood
      rw [Frechet.coe_sum_ereal]
      exact Finset.sum_le_sum fun i hi ↦ upper_majorizes (vectorInterior_subset hp)
        (vectorInterior_subset (hrsub hθa)) (hobs i hi) (hscale _ hθa)
    have hh := hba.trans (add_le_add_left hA (slack n w:EReal))
    rw [hB,← EReal.coe_add] at hh
    have hh' := EReal.coe_le_coe_iff.mp hh
    unfold C
    change slack n w≤ε at hwS
    linarith

theorem signed_mle_limit_near_of_consistent {p : V} (hp : p∈vectorInterior) (hzero : p 1=0)
    (s : IIDSample P (law (physicalV p))) (m : EstimatorSequence Ω V)
    (slack : ℕ → Ω → ℝ) (hs0 : ∀ n w, 0≤slack n w)
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hcons : Consistent P m.estimate p)
    (hm : Frechet.ExtendedNearMaximizes s VLogE vectorDomain m slack) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (Frechet.information (p 0) (p 2)) := by
  let e := Function.Embedding.refl (Fin 3)
  have ht : Held.freeTruth e p=p := rfl
  have hc : Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p)=id := by
    funext z
    ext i
    exact Held.chart_free e p z i
  have hm' : Frechet.ExtendedNearMaximizes s
      (fun x z ↦ VLogE x (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z))
      (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) ⁻¹' vectorDomain) m slack := by
    simpa only [hc,id_eq,preimage_id] using hm
  have H := slice_mle_limit_near_of_consistent hp hzero s (Held.includeCoordinates e)
    (Held.includeCoordinates_isometry e) (Held.freeTruth e p) m slack hs0 hs hcons hm'
  rw [Held.includeCoordinates_information] at H
  simpa only [ht,show (Frechet.information (p 0) (p 2)).submatrix e e=Frechet.information (p 0) (p 2) from rfl] using H

end Asymptotics.GEVRegular.Negative
end
