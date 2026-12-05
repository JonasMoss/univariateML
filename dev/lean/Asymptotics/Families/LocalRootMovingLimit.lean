module

public import Asymptotics.Families.LocalRootExtended
public import Asymptotics.Families.LocalRootObservedStep
public import Asymptotics.Families.MovingSupportSlack

set_option linter.style.header false
set_option linter.unusedSectionVars false

public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal InnerProductSpace

namespace Asymptotics.LocalRootExtended

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {ν : Measure ℝ} [IsProbabilityMeasure ν] {d : ℕ}
local notation "V" => EuclideanSpace ℝ (Fin d)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)

private theorem good_inter {G H : ℕ → Set Ω}
    (hG : Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0))
    (hH : Tendsto (fun n ↦ P (H n)ᶜ) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P (G n ∩ H n)ᶜ) atTop (𝓝 0) := by
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa using hG.add hH) (Eventually.of_forall fun _ ↦ bot_le)
  exact Eventually.of_forall fun n ↦ by rw [compl_inter]; exact measure_union_le _ _

/-- Compact moving-support near maxima inherit the Gaussian expansion
from a smooth upper comparison. Agreement is only needed on the
deterministic shrinking ball wider than root-n; competitors may lie
outside that ball. In particular no global maximizer is postulated. -/
theorem compact_limit_of_majorant (s : IIDSample P ν)
    {L : ℝ → V → EReal} {U : ℝ → V → ℝ}
    {K : Set V} {p : InteriorPoint V} (ht : p.truth∈interior K)
    {g : ℝ → V → V} {H : ℝ → V →L[ℝ] V}
    (h : RelativeScoreLLN.LocalData ν p U g H)
    {I : Matrix (Fin d) (Fin d) ℝ}
    (mom : ScoreMoments ν (fun x ↦ g x p.truth) I)
    (hmean : (∫ x,H x ∂ν) = -op I)
    (hdom : ∀ x q, q∈K → L x q≤(U x q:EReal))
    (window : ℕ → ℝ)
    (hwindow : Tendsto window atTop (𝓝 0))
    (hroot : Tendsto (fun n : ℕ ↦ Real.sqrt (n:ℝ)*window n) atTop atTop)
    (hagree : Tendsto (fun n ↦ P {w | ¬ ∀ i∈Finset.range n, ∀ q,
        dist q p.truth<window n → L (s.obs i w) q=(U (s.obs i w) q:EReal)}) atTop (𝓝 0))
    (m : EstimatorSequence Ω V) (slack : ℕ → Ω → ℝ)
    (hs0 : ∀ n w,0≤slack n w)
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hcons : Consistent P m.estimate p.truth)
    (hm : Frechet.ExtendedNearMaximizes s L K m slack) :
    Efficient P m.estimate p.truth I := by
  let t := p.truth
  let u := normalizedScore s (fun x ↦ g x t)
  let a := rootNError m.estimate t
  let b (n : ℕ) (w : Ω) := op I⁻¹ (u n w)
  have hCLT : TendstoInDistribution b atTop id (fun _ ↦ P) (multivariateGaussian 0 I⁻¹) :=
    mom.inverse_information_clt s
  have hsym (x y : V) : ⟪op I x,y⟫_ℝ=⟪op I y,x⟫_ℝ :=
    (information_inner_comm mom.posDef.isHermitian x y).trans (real_inner_comm _ _)
  have hpos (x : V) (hx : x≠0) : 0<⟪op I x,x⟫_ℝ := by
    rw [real_inner_comm,Matrix.inner_toEuclideanCLM]
    simpa using mom.posDef.dotProduct_mulVec_pos
      (show WithLp.ofLp x≠0 from fun h ↦ hx (WithLp.ofLp_injective 2 h))
  obtain ⟨k,hk,hbound⟩ := exists_quadratic_lower_bound (op I) hpos
  have hunit := (Matrix.isUnit_iff_isUnit_det I).mp mom.posDef.isUnit
  have hmid (n : ℕ) (w : Ω) : op I (b n w)=u n w := by
    unfold b
    rw [← mul_apply_eq_comp,← map_mul,Matrix.mul_nonsing_inv I hunit,map_one]
    rfl
  let θb (n : ℕ) (w : Ω) := t+(Real.sqrt (n:ℝ))⁻¹ • b n w
  let A (n : ℕ) (w : Ω) (z : V) :=
    sampleLogLikelihood s U n w t-sampleLogLikelihood s U n w z
  let Q (n : ℕ) (w : Ω) (v : V) := ⟪op I v,v⟫_ℝ/2-⟪u n w,v⟫_ℝ
  have he := MovingSupport.limit_of_local_comparison_slack
    (a:=a) (b:=b) (fun n ↦ (((m.measurable_estimate n).sub_const t).const_smul
      (Real.sqrt (n:ℝ))).aemeasurable) hCLT hk
    (qa:=fun n w ↦ Q n w (a n w)) (qb:=fun n w ↦ Q n w (b n w))
    (Aa:=fun n w ↦ A n w (m.estimate n w)) (Ab:=fun n w ↦ A n w (θb n w)) ?_
  · exact ⟨mom.posDef,he.2⟩
  intro ε hε
  obtain ⟨r₀,hr₀,hrH,hstoch⟩ := RelativeScoreLLN.uniform_score h s (op I) hmean hε
  obtain ⟨rK,hrK,hsub⟩ := Metric.mem_nhds_iff.mp (mem_interior_iff_mem_nhds.mp ht)
  let r := min r₀ (rK/2)
  have hr : 0<r := lt_min hr₀ (half_pos hrK)
  have hrr : r≤r₀ := min_le_left _ _
  have hrKD : Metric.closedBall t r⊆K := by
    intro z hz
    exact hsub (Metric.mem_ball.mpr ((Metric.mem_closedBall.mp hz).trans_lt
      ((min_le_right _ _).trans_lt (by linarith))))
  let G (n : ℕ) : Set Ω := {w | 0<n ∧ ∀ q∈Metric.closedBall t r₀,
      ‖empiricalMean s (fun x ↦ g x q) n w -
        empiricalMean s (fun x ↦ g x t) n w + op I (q-t)‖≤ε*‖q-t‖}
  have hG : Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) := by
    refine hstoch.congr' ?_
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    congr 1
    ext w
    simp [G,hn,t]
  let C (n : ℕ) : Set Ω := {w | dist (m.estimate n w) t<r}
  let B (n : ℕ) : Set Ω := {w | ‖b n w‖<Real.sqrt (n:ℝ)*window n}
  let F (n : ℕ) : Set Ω := {w | m.estimate n w∈K ∧ ∀ q∈K,
    (∑ i∈Finset.range n,L (s.obs i w) q)≤
    (∑ i∈Finset.range n,L (s.obs i w) (m.estimate n w))+(slack n w:EReal)}
  let E (n : ℕ) : Set Ω := {w | ∀ i∈Finset.range n, ∀ q,
    dist q t<window n → L (s.obs i w) q=(U (s.obs i w) q:EReal)}
  let W (n : ℕ) : Set Ω := {w | window n≤r}
  let S (n : ℕ) : Set Ω := {w | slack n w≤ε}
  have hC : Tendsto (fun n ↦ P (C n)ᶜ) atTop (𝓝 0) := by
    simpa only [C,compl_ofPred,not_lt] using (tendstoInMeasure_iff_dist.mp hcons) r hr
  have hB : Tendsto (fun n ↦ P (B n)ᶜ) atTop (𝓝 0) := by
    simpa only [B,compl_ofPred,not_lt] using
      MovingSupport.tight_shrinking_window (boundedInProbability_of_limit hCLT) hroot
  have hF : Tendsto (fun n ↦ P (F n)ᶜ) atTop (𝓝 0) := hm
  have hE : Tendsto (fun n ↦ P (E n)ᶜ) atTop (𝓝 0) := hagree
  have hW : Tendsto (fun n ↦ P (W n)ᶜ) atTop (𝓝 0) := by
    apply tendsto_const_nhds.congr'
    filter_upwards [hwindow.eventually (eventually_lt_nhds hr)] with n hn
    have hw : W n=univ := by ext w; simp [W,hn.le]
    simp [hw]
  have hS : Tendsto (fun n ↦ P (S n)ᶜ) atTop (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      ((tendstoInMeasure_iff_norm.mp hs) ε hε) (Eventually.of_forall fun _ ↦ bot_le)
    exact Eventually.of_forall fun n ↦ measure_mono (fun w hw ↦ by
      have hh : ε<slack n w := lt_of_not_ge hw
      simpa [Real.norm_eq_abs,abs_of_nonneg (hs0 n w)] using hh.le)
  refine ⟨fun n ↦ (((((G n∩C n)∩B n)∩F n)∩E n)∩W n)∩S n,
    good_inter (good_inter (good_inter (good_inter (good_inter (good_inter hG hC) hB) hF) hE) hW) hS,?_⟩
  intro n w hw
  obtain ⟨⟨⟨⟨⟨⟨hwG,hwC⟩,hwB⟩,hwF⟩,hwE⟩,hwW⟩,hwS⟩ := hw
  have hn : 0<n := hwG.1
  have hsqrt : 0<Real.sqrt (n:ℝ) := Real.sqrt_pos.mpr (by exact_mod_cast hn)
  have hnear : dist (θb n w) t<window n := by
    rw [dist_eq_norm,show θb n w-t=(Real.sqrt (n:ℝ))⁻¹ • b n w by
      unfold θb; abel,norm_smul,Real.norm_of_nonneg (inv_nonneg.mpr hsqrt.le),← div_eq_inv_mul]
    exact (div_lt_iff₀ hsqrt).mpr (by rw [mul_comm]; exact hwB)
  have hθb : θb n w∈Metric.closedBall t r := Metric.mem_closedBall.mpr (hnear.le.trans hwW)
  have hθa : m.estimate n w∈Metric.closedBall t r := Metric.mem_closedBall.mpr hwC.le
  have hbscale : Real.sqrt (n:ℝ) • (θb n w-t)=b n w := by
    unfold θb
    rw [add_sub_cancel_left,smul_smul,mul_inv_cancel₀ hsqrt.ne',one_smul]
  have hst (z : V) (hz : z∈Metric.closedBall t r) :=
    hwG.2 z (Metric.closedBall_subset_closedBall hrr hz)
  have haexp := RelativeScoreLLN.sample_expansion h s (op I) hsym hn w hr
    (hrr.trans hrH) hε.le hst hθa
  have hbexp := RelativeScoreLLN.sample_expansion h s (op I) hsym hn w hr
    (hrr.trans hrH) hε.le hst hθb
  change |A n w (m.estimate n w)-Q n w (a n w)|≤ε*‖a n w‖^2 at haexp
  change |A n w (θb n w)-Q n w (Real.sqrt (n:ℝ) • (θb n w-t))|≤
    ε*‖Real.sqrt (n:ℝ) • (θb n w-t)‖^2 at hbexp
  rw [hbscale] at hbexp
  refine ⟨quadratic_growth (op I) hsym hbound (hmid n w) (a n w),?_,?_,?_⟩
  · exact haexp.trans (mul_le_mul_of_nonneg_left (le_add_of_nonneg_left (norm_nonneg _)) hε.le)
  · exact hbexp.trans (mul_le_mul_of_nonneg_left (le_add_of_nonneg_left (norm_nonneg _)) hε.le)
  · have hba := hwF.2 (θb n w) (hrKD hθb)
    have hBsum : (∑ i∈Finset.range n,L (s.obs i w) (θb n w)) =
        (sampleLogLikelihood s U n w (θb n w):EReal) := by
      unfold sampleLogLikelihood
      rw [Frechet.coe_sum_ereal]
      exact Finset.sum_congr rfl fun i hi ↦ hwE i hi _ hnear
    have hAsum : (∑ i∈Finset.range n,L (s.obs i w) (m.estimate n w))≤
        (sampleLogLikelihood s U n w (m.estimate n w):EReal) := by
      unfold sampleLogLikelihood
      rw [Frechet.coe_sum_ereal]
      exact Finset.sum_le_sum fun i _ ↦ hdom _ _ hwF.1
    have hh := hba.trans (add_le_add_left hAsum (slack n w:EReal))
    rw [hBsum,← EReal.coe_add] at hh
    have hh' := EReal.coe_le_coe_iff.mp hh
    unfold A
    change slack n w≤ε at hwS
    linarith

end Asymptotics.LocalRootExtended
end
