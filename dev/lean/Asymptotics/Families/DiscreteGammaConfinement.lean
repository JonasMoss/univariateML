module

public import Asymptotics.Families.DiscreteGammaCompact
public import Asymptotics.Confine.Basic
import all UnivariateML.Family.AllFreeDGamma
import all Asymptotics.Families.DiscreteGamma

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal

namespace Asymptotics.DiscreteGamma

open UnivariateML.Discrete3DGamma UnivariateML.AllFreeDGamma

abbrev Param := ℝ × ℝ

@[expose] def jointDomain : Set Param := Ioi 0 ×ˢ Ioi 0

@[expose] noncomputable def jointLog (k : ℕ) (p : Param) : ℝ :=
  Real.log (cellProb p.1 p.2 k)

theorem law_cell (a r : ℝ) (k : ℕ) : law a r {k} = ENNReal.ofReal (cellProb a r k) := by
  rw [law,withDensity_apply _ (measurableSet_singleton k),lintegral_singleton,
    Measure.count_singleton,mul_one]

theorem cell_le_one {a r : ℝ} (_ha : 0 < a) (_hr : 0 < r) (k : ℕ) :
    cellProb a r k ≤ 1 := by
  unfold cellProb
  linarith [cdf_le_one (gammaMeasure a 1) (((k:ℝ)+1)*r),
    cdf_nonneg (gammaMeasure a 1) ((k:ℝ)*r)]

/-- Finite first moment of a count law implies finite Shannon entropy.
Use the exponential reference weights exp(-k), which need not sum to one. -/
theorem truthLog_integrable {a r : ℝ} (ha : 0 < a) (hr : 0 < r) :
    Integrable (fun k ↦ jointLog k (a,r)) (law a r) := by
  let := law_probability ha hr
  let p := cellProb a r
  let w (k : ℕ) := Real.exp (-(k:ℝ))/p k
  have hw : Integrable w (law a r) := by
    rw [law,integrable_withDensity_iff_integrable_smul' Measurable.of_discrete
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top),integrable_count_iff]
    have he (k : ℕ) : ‖(ENNReal.ofReal (p k)).toReal • w k‖ = Real.exp (-(k:ℝ)) := by
      rw [ENNReal.toReal_ofReal (cell_positive ha hr k).le,smul_eq_mul]
      have hp : p k * w k = Real.exp (-(k:ℝ)) := by
        unfold w
        field_simp [(cell_positive ha hr k).ne',show p k ≠ 0 from (cell_positive ha hr k).ne']
      rw [hp,Real.norm_of_nonneg (Real.exp_pos _).le]
    change Summable (fun k : ℕ ↦ ‖(ENNReal.ofReal (p k)).toReal • w k‖)
    simp_rw [he]
    have hs := summable_geometric_of_norm_lt_one (x:=Real.exp (-1))
      (by rw [Real.norm_of_nonneg (Real.exp_pos _).le]; exact Real.exp_lt_one_iff.mpr (by norm_num))
    convert hs using 1
    ext k
    rw [← Real.exp_nat_mul]
    congr 1
    ring
  apply ((count_integrable ha hr).add hw).mono' Measurable.of_discrete.aestronglyMeasurable
  filter_upwards with k
  have hp : 0 < p k := cell_positive ha hr k
  have hwpos : 0 < w k := div_pos (Real.exp_pos _) hp
  have hlog := Real.log_le_sub_one_of_pos hwpos
  rw [show Real.log (w k) = -(k:ℝ)-Real.log (p k) by
    unfold w
    rw [Real.log_div (Real.exp_pos _).ne' hp.ne',Real.log_exp]] at hlog
  change ‖Real.log (p k)‖ ≤ (k:ℝ)+w k
  rw [Real.norm_eq_abs,abs_of_nonpos (Real.log_nonpos hp.le (cell_le_one ha hr k))]
  linarith

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- The count-cell superlevel is a full-domain stochastic confinement:
every escaping candidate loses on at least one of two fixed cells. -/
theorem joint_compact_confinement {p : Param} (hp : p ∈ jointDomain)
    (s : IIDSample P (law p.1 p.2)) :
    ∃ K : Set Param, IsCompact K ∧ K ⊆ jointDomain ∧
      ∃ δ > 0, Excludes P (meanGap s jointLog p) (jointDomain \ K) δ := by
  let := law_probability hp.1 hp.2
  let L := ∫ k, jointLog k p ∂law p.1 p.2
  have ht : Integrable (fun k ↦ jointLog k p) (law p.1 p.2) :=
    truthLog_integrable hp.1 hp.2
  have hc0 : 0 < cellProb p.1 p.2 0 := cell_positive hp.1 hp.2 0
  have hc2 : 0 < cellProb p.1 p.2 2 := cell_positive hp.1 hp.2 2
  let B := (|L|+1)/min (cellProb p.1 p.2 0) (cellProb p.1 p.2 2)
  have hB : 0 < B := div_pos (by positivity) (lt_min hc0 hc2)
  let W := Real.exp (-B)
  obtain ⟨K,hK,hKD,hlevel⟩ := separated_cells_compact (Real.exp_pos (-B))
  have hcell (j : ℕ) (hj : j=0 ∨ j=2) :
      ∃ δ > 0, Excludes P (meanGap s jointLog p)
        {q ∈ jointDomain | cellProb q.1 q.2 j < W} δ := by
    let g : ℕ → ℝ := fun k ↦ if k=j then -B else 0
    have hg : Measurable g := Measurable.of_discrete
    have hgi : Integrable g (law p.1 p.2) := by
      have he : g = ({j}:Set ℕ).indicator (fun _ ↦ -B) := by ext k; by_cases hk : k=j <;> simp [g,hk]
      rw [he]
      exact (integrable_const _).indicator (measurableSet_singleton _)
    have hgap : (∫ k,g k ∂law p.1 p.2) < L := by
      have he : g = ({j}:Set ℕ).indicator (fun _ ↦ -B) := by ext k; by_cases hk : k=j <;> simp [g,hk]
      rw [he,integral_indicator (measurableSet_singleton _),setIntegral_const,smul_eq_mul,
        measureReal_def,law_cell,ENNReal.toReal_ofReal (cell_positive hp.1 hp.2 j).le]
      have hb : min (cellProb p.1 p.2 0) (cellProb p.1 p.2 2) ≤ cellProb p.1 p.2 j := by
        rcases hj with rfl|rfl
        · exact min_le_left _ _
        · exact min_le_right _ _
      have hh : |L|+1 ≤ B*cellProb p.1 p.2 j := by
        have hd : B*min (cellProb p.1 p.2 0) (cellProb p.1 p.2 2)=|L|+1 := by
          unfold B
          field_simp [(lt_min hc0 hc2).ne']
        rw [← hd]
        exact mul_le_mul_of_nonneg_left hb hB.le
      nlinarith [neg_abs_le L]
    apply excludes_of_envelope s Measurable.of_discrete ht hg hgi ?_ hgap
    apply ae_of_all
    intro k q hq
    by_cases he : k=j
    · subst k
      have hh := Real.strictMonoOn_log (show cellProb q.1 q.2 j ∈ Ioi 0 from cell_positive hq.1.1 hq.1.2 j)
        (show W ∈ Ioi 0 from Real.exp_pos _) hq.2
      rw [show Real.log W = -B by exact Real.log_exp _] at hh
      simpa [jointLog,g] using hh.le
    · simp [jointLog,g,he,Real.log_nonpos (cell_positive hq.1.1 hq.1.2 k).le
        (cell_le_one hq.1.1 hq.1.2 k)]
  obtain ⟨d0,hd0,h0⟩ := hcell 0 (Or.inl rfl)
  obtain ⟨d2,hd2,h2⟩ := hcell 2 (Or.inr rfl)
  refine ⟨K,hK,hKD,min d0 d2,lt_min hd0 hd2,(h0.union h2).mono ?_ le_rfl⟩
  intro q hq
  by_contra hn
  have h0' : W ≤ cellProb q.1 q.2 0 := le_of_not_gt (fun h ↦ hn (Or.inl ⟨hq.1,h⟩))
  have h2' : W ≤ cellProb q.1 q.2 2 := le_of_not_gt (fun h ↦ hn (Or.inr ⟨hq.1,h⟩))
  exact hq.2 (hlevel q.1 q.2 hq.1.1 hq.1.2 h0' h2')

end Asymptotics.DiscreteGamma

end
