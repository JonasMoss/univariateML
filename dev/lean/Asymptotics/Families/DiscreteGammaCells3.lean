module

public import Asymptotics.Families.DiscreteGammaAtoms
public import Asymptotics.Families.PairClosureInstances
import all UnivariateML.Family.AllFreeDGamma
import all UnivariateML.Family.Discrete3DGamma

set_option linter.style.header false

public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped unitInterval
open UnivariateML.AllFreeDGamma UnivariateML.Discrete3DGamma

namespace Asymptotics.DiscreteGamma

private theorem gamma_cdf_strict {a : ℝ} (ha : 0<a) :
    StrictMonoOn (cdf (gammaMeasure a 1)) (Ioi 0) := by
  apply strictMonoOn_of_deriv_pos (convex_Ioi _)
  · intro x hx
    exact (cdf_derivative ha hx).continuousAt.continuousWithinAt
  · intro x hx
    rw [interior_Ioi] at hx
    rw [(cdf_derivative ha hx).deriv]
    exact gammaPDFReal_pos ha one_pos hx

private theorem quantile_exists {a w : ℝ} (ha : 0<a) (hw : w∈Ioo 0 1) :
    ∃ z>0, cdf (gammaMeasure a 1) z=w := by
  obtain ⟨B,hB,hF⟩ := ((eventually_gt_atTop (0:ℝ)).and
    ((tendsto_cdf_atTop (gammaMeasure a 1)).eventually (Ioi_mem_nhds hw.2))).exists
  have hc : ContinuousOn (cdf (gammaMeasure a 1)) (Icc 0 B) := by
    intro z hz
    have h := cdf_joint_continuous (p:=(a,z)) ha
    exact (ContinuousAt.comp (f:=fun z : ℝ ↦ (a,z)) h (by fun_prop)).continuousWithinAt
  obtain ⟨z,hz,he⟩ := intermediate_value_Icc hB.le hc
    (show w∈Icc (cdf (gammaMeasure a 1) 0) (cdf (gammaMeasure a 1) B) from
      ⟨by rw [cdf_zero ha]; exact hw.1.le,hF.le⟩)
  refine ⟨z,lt_of_le_of_ne hz.1 ?_,he⟩
  intro h
  rw [← h,cdf_zero ha] at he
  exact hw.1.ne' he.symm

private noncomputable def quantile (w a : ℝ) : ℝ := by
  classical
  exact if h : ∃ z>0, cdf (gammaMeasure a 1) z=w then Classical.choose h else 1

private theorem quantile_spec {a w : ℝ} (ha : 0<a) (hw : w∈Ioo 0 1) :
    0<quantile w a ∧ cdf (gammaMeasure a 1) (quantile w a)=w := by
  have h := quantile_exists ha hw
  unfold quantile
  rw [dif_pos h]
  exact Classical.choose_spec h

private theorem quantile_continuousAt {a w : ℝ} (ha : 0<a) (hw : w∈Ioo 0 1) :
    ContinuousAt (quantile w) a := by
  have hspec := quantile_spec ha hw
  apply tendsto_order.mpr
  constructor
  · intro x hx
    let y := (max x 0+quantile w a)/2
    have hy0 : 0<y := by dsimp [y]; linarith [le_max_right x (0:ℝ),hspec.1]
    have hxy : x<y := by dsimp [y]; linarith [le_max_left x (0:ℝ),hx]
    have hya : y<quantile w a := by
      have h := max_lt hx hspec.1
      dsimp [y]
      linarith
    have hlt := gamma_cdf_strict ha hy0 hspec.1 hya
    rw [hspec.2] at hlt
    have hcont : ContinuousAt (fun a : ℝ ↦ cdf (gammaMeasure a 1) y) a :=
      ContinuousAt.comp (f:=fun a : ℝ ↦ (a,y)) (cdf_joint_continuous (p:=(a,y)) ha) (by fun_prop)
    filter_upwards [Ioi_mem_nhds ha,hcont.tendsto.eventually (Iio_mem_nhds hlt)] with t ht hF
    have hq := quantile_spec ht hw
    have hlt' : y<quantile w t := by
      by_contra! h
      exact hF.not_ge (hq.2.symm.trans_le (monotone_cdf (μ:=gammaMeasure t 1) h))
    exact hxy.trans hlt'
  · intro x hx
    have hxp : 0<x := hspec.1.trans hx
    have hlt := gamma_cdf_strict ha hspec.1 hxp hx
    rw [hspec.2] at hlt
    have hcont : ContinuousAt (fun a : ℝ ↦ cdf (gammaMeasure a 1) x) a :=
      ContinuousAt.comp (f:=fun a : ℝ ↦ (a,x)) (cdf_joint_continuous (p:=(a,x)) ha) (by fun_prop)
    filter_upwards [Ioi_mem_nhds ha,hcont.tendsto.eventually (Ioi_mem_nhds hlt)] with t ht hF
    have hq := quantile_spec ht hw
    by_contra! h
    exact hF.not_ge ((monotone_cdf (μ:=gammaMeasure t 1) h).trans_eq hq.2)

/-- The quantile is continuous in positive shape, and the rate is chosen
so that the latent CDF at the shared endpoint equals 1-p exactly.
The two cell tails then control the O(leakage) mixture drift. -/
theorem adjacent_leakage_chart (j : ℕ) (p : I) (hp : (p:ℝ)∈Ioo 0 1) :
    ∃ ε>0, ∀ l∈Ioo 0 ε, ∃ a r, ∃ ha : 0<a, ∃ hr : 0<r,
      (law a r).real {j}+(law a r).real {j+1}=1-l ∧
      |(law a r).real {j+1}-(1-l)*(p:ℝ)|≤l := by
  let w := 1-(p:ℝ)
  have hw : w∈Ioo 0 1 := ⟨sub_pos.mpr hp.2,by dsimp [w]; linarith [hp.1]⟩
  let B := (j:ℝ)+1
  have hB : 0<B := by dsimp [B]; positivity
  let r (a : ℝ) := quantile w a/B
  have hr (a : ℝ) (ha : 0<a) : 0<r a := div_pos (quantile_spec ha hw).1 hB
  have hcut (a : ℝ) (ha : 0<a) : cdf (gammaMeasure a 1) (B*r a)=w := by
    rw [show B*r a=quantile w a by dsimp [r]; field_simp]
    exact (quantile_spec ha hw).2
  let lo : ℝ := j+1/2
  let hi : ℝ := (j+1:ℕ)+1/2
  have hlo : 0<lo := by dsimp [lo]; positivity
  have hhi : 0<hi := by dsimp [hi]; positivity
  have hleft := cell_concentration j (m:=lo) (by dsimp [lo]; linarith) (by dsimp [lo]; linarith)
  have hright := cell_concentration (j+1) (m:=hi) (by dsimp [hi]; linarith) (by dsimp [hi]; linarith)
  let C (a z : ℝ) := cdf (gammaMeasure a 1) z
  have hbracket : ∀ᶠ a in atTop, a/hi≤r a ∧ r a≤a/lo := by
    filter_upwards [eventually_gt_atTop (0:ℝ),hleft.eventually (Ioi_mem_nhds hw.2),
      hright.eventually (Ioi_mem_nhds (show 1-w<1 by linarith [hw.1]))] with a ha hL hR
    have h1 : w<C a (B*(a/lo)) := by
      change w<cellProb a (a/lo) j at hL
      unfold cellProb at hL
      dsimp [C,B]
      linarith [cdf_nonneg (gammaMeasure a 1) ((j:ℝ)*(a/lo))]
    have h2 : C a (B*(a/hi))<w := by
      change 1-w<cellProb a (a/hi) (j+1) at hR
      simp only [cellProb,Nat.cast_succ] at hR
      dsimp [C,B]
      linarith [cdf_le_one (gammaMeasure a 1) (((j:ℝ)+1+1)*(a/hi))]
    constructor
    · by_contra! hh
      exact h2.not_ge ((hcut a ha).symm.trans_le (monotone_cdf (μ:=gammaMeasure a 1) (mul_le_mul_of_nonneg_left hh.le hB.le)))
    · by_contra! hh
      exact h1.not_ge ((monotone_cdf (μ:=gammaMeasure a 1) (mul_le_mul_of_nonneg_left hh.le hB.le)).trans_eq (hcut a ha))
  have hfa : Tendsto (fun a ↦ C a (j*r a)) atTop (𝓝 0) := by
    have ht := hleft.const_sub 1
    simp only [sub_self] at ht
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds ht
    · exact Eventually.of_forall (fun a ↦ cdf_nonneg _ _)
    · filter_upwards [hbracket] with a h
      have hm := monotone_cdf (μ:=gammaMeasure a 1)
        (mul_le_mul_of_nonneg_left h.2 (Nat.cast_nonneg j : (0:ℝ)≤j))
      unfold C cellProb
      linarith [cdf_le_one (gammaMeasure a 1) (((j:ℝ)+1)*(a/lo))]
  have hfb : Tendsto (fun a ↦ C a ((B+1)*r a)) atTop (𝓝 1) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' hright tendsto_const_nhds
    · filter_upwards [hbracket] with a h
      have hm := monotone_cdf (μ:=gammaMeasure a 1)
        (mul_le_mul_of_nonneg_left h.1 (show 0≤B+1 by linarith))
      have hn := cdf_nonneg (gammaMeasure a 1) (B*(a/hi))
      simp only [C,B,cellProb,Nat.cast_succ] at hm hn ⊢
      linarith
    · exact Eventually.of_forall (fun a ↦ cdf_le_one _ _)
  let f (a : ℝ) := C a ((B+1)*r a)-C a (j*r a)
  have ft : Tendsto f atTop (𝓝 1) := by simpa [f] using hfb.sub hfa
  have hf_lt (a : ℝ) (ha : 0<a) : f a<1 := by
    have h1 := zeroMass_lt_one ha (mul_pos (by linarith : 0<B+1) (hr a ha))
    have h2 := cdf_nonneg (gammaMeasure a 1) ((j:ℝ)*r a)
    dsimp [f,C]
    linarith
  refine ⟨1-f 1,sub_pos.mpr (hf_lt 1 one_pos),?_⟩
  intro l hl
  obtain ⟨T,hT,hfT⟩ := ((eventually_gt_atTop (1:ℝ)).and
    (ft.eventually (Ioi_mem_nhds (show 1-l<1 by linarith [hl.1])))).exists
  have hc : ContinuousOn f (Icc 1 T) := by
    intro a ha
    have ha0 : 0<a := zero_lt_one.trans_le ha.1
    have hrc : ContinuousAt r a := (quantile_continuousAt ha0 hw).div_const B
    have h1 (k : ℝ) : ContinuousAt (fun a ↦ C a (k*r a)) a := by
      apply ContinuousAt.comp (f:=fun a : ℝ ↦ (a,k*r a))
        (cdf_joint_continuous (p:=(a,k*r a)) ha0)
      exact continuousAt_id.prodMk (hrc.const_mul k)
    exact ((h1 (B+1)).sub (h1 j)).continuousWithinAt
  obtain ⟨a,ha,hfa⟩ := intermediate_value_Icc hT.le hc
    (show 1-l∈Icc (f 1) (f T) from ⟨by linarith [hl.2],hfT.le⟩)
  have ha0 : 0<a := zero_lt_one.trans_le ha.1
  refine ⟨a,r a,ha0,hr a ha0,?_ ,?_⟩
  · rw [law_cell_real ha0 (hr a ha0),law_cell_real ha0 (hr a ha0)]
    simp only [cellProb,Nat.cast_succ]
    dsimp [f,C,B] at hfa
    linarith
  · rw [law_cell_real ha0 (hr a ha0),cellProb,Nat.cast_succ]
    change |C a ((B+1)*r a)-C a (B*r a)-(1-l)*(p:ℝ)|≤l
    have hh : C a (B*r a)=w := hcut a ha0
    rw [hh,abs_le]
    dsimp [f,C] at hfa
    have h1 := cdf_nonneg (gammaMeasure a 1) ((j:ℝ)*r a)
    have h2 := cdf_le_one (gammaMeasure a 1) ((B+1)*r a)
    have h3 : 0≤l*(p:ℝ) := mul_nonneg hl.1.le hp.1.le
    have h4 : l*(p:ℝ)≤l := mul_le_of_le_one_right hl.1.le hp.2.le
    dsimp [C,w]
    constructor <;> linarith

end Asymptotics.DiscreteGamma
end
