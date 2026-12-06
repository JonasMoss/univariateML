module

public import Asymptotics.Families.DiscreteNormalCells2
public import Asymptotics.Families.PairClosureInstances
import all Asymptotics.Families.DiscreteNormal

set_option linter.style.header false

public section
open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped unitInterval
open UnivariateML.Discrete4DNorm UnivariateML.SkewLSGaussian
open UnivariateML.JoinsDNorm UnivariateML.Discrete3DNorm

namespace Asymptotics.DiscreteNormal

/-- At arbitrary adjacent cells the mean keeps the common CDF threshold
fixed. The two outer tails account for all leakage and change the
conditional mixture by at most the leakage itself in mass coordinates. -/
theorem adjacent_leakage_chart (j : ℤ) (p : I) (hp : (p:ℝ)∈Ioo 0 1) :
    ∃ ε>0, ∀ l∈Ioo 0 ε, ∃ θ, ∃ hθ : θ∈workingDomain,
      (law θ).real {j}+(law θ).real {j+1}=1-l ∧
      |(law θ).real {j+1}-(1-l)*(p:ℝ)|≤l := by
  obtain ⟨lo,hlo⟩ := (cdf_atBot.eventually (Iio_mem_nhds (sub_pos.mpr hp.2))).exists
  obtain ⟨hi,hhi⟩ := (cdf_atTop.eventually (Ioi_mem_nhds (show 1-(p:ℝ)<1 by linarith [hp.1]))).exists
  obtain ⟨t,ht⟩ := intermediate_value_univ lo hi cdf_continuous
    (show 1-(p:ℝ)∈Icc (Φ lo) (Φ hi) from ⟨hlo.le,hhi.le⟩)
  let f : ℝ→ℝ := fun B ↦ Φ (t+B)-Φ (t-B)
  have hf : Continuous f := (cdf_continuous.comp (by fun_prop)).sub (cdf_continuous.comp (by fun_prop))
  have hf1 : f 1<1 := by dsimp [f]; linarith [cdf_pos (t-1),cdf_lt_one (t+1)]
  have hft : Tendsto f atTop (𝓝 1) := by
    have h1 : Tendsto (fun B : ℝ ↦ Φ (t+B)) atTop (𝓝 1) :=
      cdf_atTop.comp (tendsto_atTop_add_const_left atTop t tendsto_id)
    have h2 : Tendsto (fun B : ℝ ↦ Φ (t-B)) atTop (𝓝 0) :=
      cdf_atBot.comp (tendsto_atBot_add_const_left atTop t tendsto_neg_atTop_atBot)
    simpa [f] using h1.sub h2
  refine ⟨1-f 1,sub_pos.mpr hf1,?_⟩
  intro l hl
  obtain ⟨B,hB,hfB⟩ := ((eventually_gt_atTop (1:ℝ)).and
    (hft.eventually (Ioi_mem_nhds (show 1-l<1 by linarith [hl.1])))).exists
  obtain ⟨b,hb,hval⟩ := intermediate_value_Icc hB.le hf.continuousOn
    (show 1-l∈Icc (f 1) (f B) from ⟨by linarith [hl.2],hfB.le⟩)
  have hpos : 0<b := zero_lt_one.trans_le hb.1
  let m := (j:ℝ)+1-t/b
  let θ := (m*b,b)
  have hd : θ∈workingDomain := ⟨mem_univ _,hpos⟩
  have hmass : (law θ).real {j}=Φ t-Φ (t-b) ∧ (law θ).real {j+1}=Φ (t+b)-Φ t := by
    rw [law_cell_cdf hpos,law_cell_cdf hpos]
    unfold cell
    have he₁ : ((j:ℝ)+1-m)*b=t := by dsimp [m]; field_simp; ring
    have he₂ : ((j:ℝ)-m)*b=t-b := by dsimp [m]; field_simp; ring
    have he₃ : (((j+1:ℤ):ℝ)+1-m)*b=t+b := by push_cast; dsimp [m]; field_simp; ring
    have he₄ : (((j+1:ℤ):ℝ)-m)*b=t := by push_cast; exact he₁
    rw [he₁,he₂,he₃,he₄]
    exact ⟨rfl,rfl⟩
  refine ⟨θ,hd,?_ ,?_⟩
  · rw [hmass.1,hmass.2]
    dsimp [f] at hval
    linarith
  · rw [hmass.2,ht,abs_le]
    dsimp [f] at hval
    have h1 : 0≤l*(p:ℝ) := mul_nonneg hl.1.le hp.1.le
    have h2 : l*(p:ℝ)≤l := mul_le_of_le_one_right hl.1.le hp.2.le
    have h3 := cdf_pos (t-b)
    have h4 := cdf_lt_one (t+b)
    constructor <;> linarith

end Asymptotics.DiscreteNormal
end
