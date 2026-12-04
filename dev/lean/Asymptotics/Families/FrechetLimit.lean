module

public import Asymptotics.Families.FrechetMajorantComparison
public import Asymptotics.Basic.Gaussian
public import Asymptotics.Families.MovingSupportSlack

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal Matrix InnerProductSpace

namespace Asymptotics.Frechet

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


variable {d : ℕ}
local notation "F" => EuclideanSpace ℝ (Fin d)

/-- Full extended likelihood on any affine isometric slice through an
interior physical truth. The majorant bounds every fitted competitor,
whereas the tight quadratic oracle agrees with the true likelihood. -/
theorem slice_mle_limit_near {p : V} (hp : p∈vectorInterior)
    (s : IIDSample P (law (physicalV p))) (A : F →L[ℝ] V) (ha : Isometry A)
    (t : F) (m : EstimatorSequence Ω F)
    (slack : ℕ → Ω → ℝ) (hs0 : ∀ n w, 0≤slack n w)
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : ExtendedNearMaximizes s (fun x z ↦ VLogE x (Held.chart A p t z))
      (Held.chart A p t ⁻¹' vectorDomain) m slack) :
    Consistent P m.estimate t ∧ Efficient P m.estimate t
      (Held.information A (information (p 0) (p 2))) := by
  let f := Held.chart A p t
  let D := f ⁻¹' vectorDomain
  have hf := Held.chart_isometry A ha p t
  have hft : f t=p := by simp [f,Held.chart]
  have hcons := slice_consistent_near (vectorInterior_subset hp) s A ha t m slack hs0 hs hm
  let I := Held.information A (information (p 0) (p 2))
  have M := Held.scoreMoments_restrict
    (reportedScoreMoments (μ:=p 1) (zero_lt_one.trans hp.1) hp.2) A ha.injective
  let u := normalizedScore s (fun x ↦ A.adjoint (reportedScore (p 0) (p 1) (p 2) x))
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
  obtain ⟨r,hr,hrsub,hscale,G,hG,hcurv⟩ := vector_curvature_lln hp s hε
  let H (n : ℕ) : Set Ω := {w | dist (m.estimate n w) t<r}
  let J (n : ℕ) : Set Ω := {w | ‖b n w‖<Real.sqrt (n:ℝ)*window n}
  let K (n : ℕ) : Set Ω := {w | m.estimate n w∈D ∧
    (∀ z∈D, (∑ i∈Finset.range n,VLogE (s.obs i w) (f z))≤
      (∑ i∈Finset.range n,VLogE (s.obs i w) (f (m.estimate n w)))+(slack n w:EReal))}
  let T : Set Ω := {w | ∀ i : ℕ, p 1<s.obs i w}
  let L (n : ℕ) : Set Ω := {w | ¬∃ i : Fin n, s.obs i w<p 1+clearance (physicalV p) n}
  let W (n : ℕ) : Set Ω := {w | window n≤r ∧ window n≤clearance (physicalV p) n/2}
  have hH : Tendsto (fun n ↦ P (H n)ᶜ) atTop (𝓝 0) := by
    simpa only [H,compl_ofPred,not_lt] using (tendstoInMeasure_iff_dist.mp hcons) r hr
  have hJ : Tendsto (fun n ↦ P (J n)ᶜ) atTop (𝓝 0) := by
    simpa only [J,compl_ofPred,not_lt] using MovingSupport.tight_shrinking_window
      (boundedInProbability_of_limit hCLT) rootN_window_tendsto
  have hK : Tendsto (fun n ↦ P (K n)ᶜ) atTop (𝓝 0) := hm
  have hT : Tendsto (fun _ : ℕ ↦ P Tᶜ) atTop (𝓝 0) := by
    rw [show P Tᶜ=0 from mem_ae_iff.mp (all_above_truth_ae p s)]
    exact tendsto_const_nhds
  have hpD := physicalV_mem.mpr (vectorInterior_subset hp)
  have hL : Tendsto (fun n ↦ P (L n)ᶜ) atTop (𝓝 0) := by
    simpa only [L,compl_ofPred,not_not,physicalV] using clearance_failure_tendsto hpD s
  have hW : Tendsto (fun n ↦ P (W n)ᶜ) atTop (𝓝 0) := by
    apply tendsto_const_nhds.congr'
    filter_upwards [window_tendsto_zero.eventually (eventually_lt_nhds hr),
      (window_div_clearance hpD).eventually (eventually_lt_nhds (by norm_num : (0:ℝ)<1/2)),
      eventually_gt_atTop (0:ℕ)] with n hn1 hn2 hn
    have hc : 0<clearance (physicalV p) n := by
      unfold clearance
      exact mul_pos hp.2 (Real.rpow_pos_of_pos (mul_pos two_pos
        (Real.log_pos (by exact_mod_cast Nat.lt_add_of_pos_left hn))) _)
    have h2 := (div_lt_iff₀ hc).mp hn2
    have hw : W n=univ := by ext w; simp [W,hn1.le,show window n≤clearance (physicalV p) n/2 by linarith]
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
    exact hnear.le.trans hwW.1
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
  have hu : u n w=A.adjoint (normalizedScore s (reportedScore (p 0) (p 1) (p 2)) n w) := by
    simp [u,normalizedScore,map_smul,map_sum]
  have hexp (z : F) (hz : f z∈Metric.closedBall p r) :
      |C n w z-q n w (Real.sqrt (n:ℝ) • (z-t))|≤ε*‖Real.sqrt (n:ℝ) • (z-t)‖^2 := by
    have H := vector_relative_expansion hp s hr hε.le hrsub hn w hobs hcurv' _ hz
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
      rw [coe_sum_ereal]
      apply Finset.sum_congr rfl
      intro i hi
      apply upper_eq_when_close (vectorInterior_subset hp) (hobs i hi)
      have hci : p 1+clearance (physicalV p) n≤s.obs i w :=
        le_of_not_gt (fun h ↦ hwL ⟨⟨i,Finset.mem_range.mp hi⟩,h⟩)
      have hdist : ‖f (θb n w)-p‖≤window n := by
        rw [← dist_eq_norm,← hft,hf.dist_eq]
        exact hnear.le
      have hcoord : (f (θb n w)) 1-p 1≤‖f (θb n w)-p‖ := by
        exact (le_abs_self _).trans (by simpa [Real.norm_eq_abs] using
          (PiLp.norm_apply_le (f (θb n w)-p) 1))
      linarith [hwW.2]
    have hA : (∑ i∈Finset.range n,VLogE (s.obs i w) (f (m.estimate n w))) ≤
        ((sampleLogLikelihood s (VUpper p) n w (f (m.estimate n w)) : ℝ):EReal) := by
      unfold sampleLogLikelihood
      rw [coe_sum_ereal]
      exact Finset.sum_le_sum fun i hi ↦ upper_majorizes (vectorInterior_subset hp)
        (vectorInterior_subset (hrsub hθa)) (hobs i hi) (hscale _ hθa)
    have hh := hba.trans (add_le_add_left hA (slack n w:EReal))
    rw [hB,← EReal.coe_add] at hh
    have hh' := EReal.coe_le_coe_iff.mp hh
    unfold C
    change slack n w≤ε at hwS
    linarith

/-- Exact maximizing sequences are the zero-slack special case. -/
theorem slice_mle_limit {p : V} (hp : p∈vectorInterior)
    (s : IIDSample P (law (physicalV p))) (A : F →L[ℝ] V) (ha : Isometry A)
    (t : F) (m : EstimatorSequence Ω F)
    (hm : ExtendedMaximizes s (fun x z ↦ VLogE x (Held.chart A p t z))
      (Held.chart A p t ⁻¹' vectorDomain) m) :
    Consistent P m.estimate t ∧ Efficient P m.estimate t
      (Held.information A (information (p 0) (p 2))) :=
  slice_mle_limit_near hp s A ha t m (fun _ _ ↦ 0) (fun _ _ ↦ le_rfl)
    (by rw [tendstoInMeasure_iff_norm]; intro ε hε; simp [hε.not_ge]) hm.near_zero

/-- Held coordinates are exactly fixed; information is the principal
submatrix indexed by the free coordinates, including a free threshold. -/
theorem held_mle_limit {p : V} (hp : p∈vectorInterior)
    (s : IIDSample P (law (physicalV p))) (e : Fin d ↪ Fin 3)
    (m : EstimatorSequence Ω F)
    (hm : ExtendedMaximizes s
      (fun x z ↦ VLogE x (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z))
      (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) ⁻¹' vectorDomain) m) :
    Consistent P m.estimate (Held.freeTruth e p) ∧ Efficient P m.estimate
      (Held.freeTruth e p) ((information (p 0) (p 2)).submatrix e e) := by
  have H := slice_mle_limit hp s (Held.includeCoordinates e)
    (Held.includeCoordinates_isometry e) (Held.freeTruth e p) m hm
  rwa [Held.includeCoordinates_information] at H

/-- All three reported parameters free on the full fit domain, at every
interior truth. No support restriction is placed on the fitted competitors. -/
theorem mle_limit {p : V} (hp : p∈vectorInterior)
    (s : IIDSample P (law (physicalV p))) (m : EstimatorSequence Ω V)
    (hm : ExtendedMaximizes s VLogE vectorDomain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information (p 0) (p 2)) := by
  let e := Function.Embedding.refl (Fin 3)
  have ht : Held.freeTruth e p=p := rfl
  have hc : Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p)=id := by
    funext z
    ext i
    exact Held.chart_free e p z i
  have hm' : ExtendedMaximizes s
      (fun x z ↦ VLogE x (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z))
      (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) ⁻¹' vectorDomain) m := by
    simpa only [hc,id_eq,preimage_id] using hm
  have H := held_mle_limit hp s e m hm'
  simpa only [ht,show (information (p 0) (p 2)).submatrix e e=information (p 0) (p 2) from rfl] using H

/-- Held coordinates are exactly fixed; information is the principal
submatrix indexed by the free coordinates, including a free threshold. -/
theorem held_mle_limit_near {p : V} (hp : p∈vectorInterior)
    (s : IIDSample P (law (physicalV p))) (e : Fin d ↪ Fin 3)
    (m : EstimatorSequence Ω F)
    (slack : ℕ → Ω → ℝ) (hs0 : ∀ n w, 0≤slack n w)
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : ExtendedNearMaximizes s
      (fun x z ↦ VLogE x (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z))
      (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) ⁻¹' vectorDomain) m slack) :
    Consistent P m.estimate (Held.freeTruth e p) ∧ Efficient P m.estimate
      (Held.freeTruth e p) ((information (p 0) (p 2)).submatrix e e) := by
  have H := slice_mle_limit_near hp s (Held.includeCoordinates e)
    (Held.includeCoordinates_isometry e) (Held.freeTruth e p) m slack hs0 hs hm
  rwa [Held.includeCoordinates_information] at H

/-- All three reported parameters free on the full fit domain, at every
interior truth. No support restriction is placed on the fitted competitors. -/
theorem mle_limit_near {p : V} (hp : p∈vectorInterior)
    (s : IIDSample P (law (physicalV p))) (m : EstimatorSequence Ω V)
    (slack : ℕ → Ω → ℝ) (hs0 : ∀ n w, 0≤slack n w)
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : ExtendedNearMaximizes s VLogE vectorDomain m slack) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information (p 0) (p 2)) := by
  let e := Function.Embedding.refl (Fin 3)
  have ht : Held.freeTruth e p=p := rfl
  have hc : Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p)=id := by
    funext z
    ext i
    exact Held.chart_free e p z i
  have hm' : ExtendedNearMaximizes s
      (fun x z ↦ VLogE x (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z))
      (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) ⁻¹' vectorDomain) m slack := by
    simpa only [hc,id_eq,preimage_id] using hm
  have H := held_mle_limit_near hp s e m slack hs0 hs hm'
  simpa only [ht,show (information (p 0) (p 2)).submatrix e e=information (p 0) (p 2) from rfl] using H

end Asymptotics.Frechet

end
