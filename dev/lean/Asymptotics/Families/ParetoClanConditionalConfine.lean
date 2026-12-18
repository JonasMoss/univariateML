module

public import Asymptotics.Families.ParetoClanConditionalGlobal
public import Asymptotics.Families.SupportDeletedDomination
public import Asymptotics.Families.GB2Regular

set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real RealInnerProductSpace Matrix
open scoped ENNReal InnerProductSpace
namespace Asymptotics.ParetoClanConditionalConfine
open ParetoClanEdgeScore ParetoClanMixed ParetoClanCriticalJoint
open SupportDeletedDomination
local notation "V" => GB2.Parameter
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {k : ℕ}
local notation "F" => EuclideanSpace ℝ (Fin k)

/-- At every clan truth with exponent at most one the physical gap density decreases.
This holds even when the individual power and beta shape are not subunit. -/
theorem density_antitone {p : V} (hp : p∈GB2.domain) (ha : p 0*p 1≤1) :
    AntitoneOn (ParetoClanMoving.density 0 (p 3) (p 0) (p 1) (p 2)) (Ioi 0) := by
  intro x hx y hy hxy
  rw [ParetoClanEdge.positive_gap_formula hp.2.2.2 hx,ParetoClanEdge.positive_gap_formula hp.2.2.2 hy]
  simp only [sub_zero]
  have hx0 : 0<x := hx
  have hy0 : 0<y := hy
  have hs := hp.2.2.2
  have hpow := Real.rpow_le_rpow_of_nonpos hx hxy (show p 1*p 0-1≤0 by nlinarith)
  have hden : (1+(p 3)^(-(p 0))*x^(p 0))^(p 1+p 2)≤
      (1+(p 3)^(-(p 0))*y^(p 0))^(p 1+p 2) := by
    apply Real.rpow_le_rpow (by positivity) _ (by linarith [hp.2.1,hp.2.2.1])
    exact add_le_add_right (mul_le_mul_of_nonneg_left (Real.rpow_le_rpow hx0.le hxy hp.1.le) (Real.rpow_nonneg hs.le _)) _
  have hcoef : 0≤ParetoClanEdge.coefficient (p 3) (p 0) (p 1) (p 2) := (exp_pos _).le
  have hnum0 := mul_nonneg hcoef (Real.rpow_nonneg hy.le (p 1*p 0-1))
  have hden0 : 0<(1+(p 3)^(-(p 0))*x^(p 0))^(p 1+p 2) := by positivity
  apply (div_le_div_of_nonneg_left hnum0 hden0 hden).trans
  exact div_le_div_of_nonneg_right (mul_le_mul_of_nonneg_left hpow hcoef) hden0.le

theorem shift_dominated {p : V} (hp : p∈GB2.domain) (ha : p 0*p 1≤1) :
    ∀ m≥0,(((distanceLaw p).restrict (Ioi m)).map (fun x ↦ x-m))≤distanceLaw p := by
  intro m hm
  exact shift_le (ParetoClanMoving.density_measurable _ _ _ _ _)
    (density_antitone hp ha) rfl hm

noncomputable def meanLL {n : ℕ} (d : Fin n→ℝ) (q : V) :=
  (n:ℝ)⁻¹*∑ i,GB2.logDensity (d i) q

noncomputable def meanH {n : ℕ} (d : Fin n→ℝ) (q : V) :=
  (n:ℝ)⁻¹•∑ i,GB2.hessian (d i) q

theorem meanLL_continuous {n : ℕ} (q : V) : Continuous (fun d : Fin n→ℝ ↦ meanLL d q) := by
  exact continuous_const.mul (continuous_finsetSum _ fun i _ ↦
    (GB2LogLaw.continuous_logDensity _ _ _ _).comp (continuous_apply i))

theorem meanH_continuous {n : ℕ} (q : V) : Continuous (fun d : Fin n→ℝ ↦ meanH d q) := by
  exact (continuous_const (y:=(n:ℝ)⁻¹)).smul (continuous_finsetSum _ fun i _ ↦
    (GB2.continuous_hessian q).comp (continuous_apply i))

/-- Strict violations of the two deterministic regular fit conditions
are measurable even when the parameter set is uncountable. -/
def bad (p : V) (r δ c : ℝ) (n : ℕ) : Set (Fin n→ℝ) :=
  {d | (∃ q∈GB2.domain, r≤dist q p ∧ meanLL d p-meanLL d q<δ) ∨
    (∃ q∈Metric.closedBall p r, c<‖meanH d q+op (GB2.information p)‖)}

theorem bad_open (p : V) (r δ c : ℝ) (n : ℕ) : IsOpen (bad p r δ c n) := by
  have heq : bad p r δ c n =
    (⋃ q ∈ {q : V | q∈GB2.domain ∧ r≤dist q p}, {d : Fin n→ℝ | meanLL d p-meanLL d q<δ}) ∪
      (⋃ q ∈ Metric.closedBall p r, {d : Fin n→ℝ | c<‖meanH d q+op (GB2.information p)‖}) := by
    ext d
    simp [bad]
    constructor
    · rintro (⟨q,hq,hr,h⟩|⟨q,hq,h⟩)
      · exact Or.inl ⟨q,⟨hq,hr⟩,h⟩
      · exact Or.inr ⟨q,hq,h⟩
    · rintro (⟨q,⟨hq,hr⟩,h⟩|⟨q,hq,h⟩)
      · exact Or.inl ⟨q,hq,hr,h⟩
      · exact Or.inr ⟨q,hq,h⟩
  rw [heq]
  apply IsOpen.union
  · exact isOpen_iUnion fun q ↦ isOpen_iUnion fun _ ↦
      isOpen_lt ((meanLL_continuous p).sub (meanLL_continuous q)) continuous_const
  · exact isOpen_iUnion fun q ↦ isOpen_iUnion fun _ ↦
      isOpen_lt continuous_const ((meanH_continuous q).add continuous_const).norm

theorem meanLL_eq {p : V} (s : IIDSample P (GB2.law p)) (n : ℕ) (w : Ω) (q : V) :
    meanLL (fun i : Fin n ↦ s.obs i w) q=empiricalMean s (fun y ↦ GB2.logDensity y q) n w := by
  unfold meanLL empiricalMean
  rw [Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ GB2.logDensity (s.obs i w) q)]
  rfl

theorem meanH_eq {p : V} (s : IIDSample P (GB2.law p)) (n : ℕ) (w : Ω) (q : V) :
    meanH (fun i : Fin n ↦ s.obs i w) q=empiricalMean s (fun y ↦ GB2.hessian y q) n w := by
  unfold meanH empiricalMean
  rw [Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ GB2.hessian (s.obs i w) q)]

/-- Ordinary GB2 confinement and uniform Hessian control jointly,
on a fixed ball within the positive parameter domain. -/
theorem iid_good {p : V} (hp : p∈GB2.domain) (s : IIDSample P (GB2.law p))
    {c : ℝ} (hc : 0<c) :
    ∃ r>0,Metric.closedBall p r⊆GB2.domain ∧ ∃ δ>0,
      Tendsto (fun n ↦ P {w | (fun i : Fin n ↦ s.obs i w)∈bad p r δ c n}) atTop (𝓝 0) := by
  obtain ⟨r,hr,hrh,hH⟩ := (GB2.localLikelihood hp).uniform_hessian_near_truth s
    (op (GB2.information p)) (GB2.mean_hessian hp) hc
  obtain ⟨K,hK,hKD,hpK,d,hd,hE⟩ := GB2.confines hp s
  let A := K∩{q | r≤dist q p}
  have hA : IsCompact A := hK.inter_right (isClosed_le continuous_const (continuous_id.dist continuous_const))
  have hpA : p∉A := by
    intro h
    have hh := h.2
    change r≤dist p p at hh
    rw [dist_self] at hh
    exact hr.not_ge hh
  obtain ⟨d',hd',hE'⟩ := GB2.compact_excludes hp s hK hKD hpK hA inter_subset_left hpA
  obtain ⟨G,hG,hGap⟩ := hE.union hE'
  let δ := min d d'
  refine ⟨r,hr,(GB2.localLikelihood hp).ball_subset.trans' (Metric.closedBall_subset_closedBall hrh),
    δ,lt_min hd hd',?_⟩
  have HT := hG.add hH
  rw [zero_add] at HT
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds HT (fun _ ↦ bot_le)
  intro n
  apply (measure_mono ?_).trans (measure_union_le _ _)
  intro w hw
  rcases hw with ⟨q,hq,hrq,hlt⟩|⟨q,hq,hlt⟩
  · left
    intro hgood
    have hmem : q∈(GB2.domain\K)∪A := by
      by_cases hqK : q∈K
      · exact Or.inr ⟨hqK,hrq⟩
      · exact Or.inl ⟨hq,hqK⟩
    have H := hGap n w hgood q hmem
    rw [meanLL_eq,meanLL_eq] at hlt
    exact hlt.not_ge H.le
  · right
    refine ⟨q,hq,?_⟩
    rw [meanH_eq] at hlt
    exact hlt.le

/-- Whole-domain confinement and curvature hold after deleting the
minimum and shifting. The ordinary iid proof is transferred through
the density domination for exponent at most one, not by pretending the residuals iid. -/
theorem residual_good {p : V} (hp : p∈GB2.domain) (ha : p 0*p 1≤1)
    (s : IIDSample P (distanceLaw p)) {c : ℝ} (hc : 0<c) :
    ∃ r>0,Metric.closedBall p r⊆GB2.domain ∧ ∃ δ>0,
    Tendsto (fun n ↦ P {w | ∃ j : Fin (n+1),
      (∀ i : Fin n,s.obs j w<s.obs (j.succAbove i) w) ∧
      (fun i : Fin n ↦ log (s.obs (j.succAbove i) w-s.obs j w))∈bad p r δ c n}) atTop (𝓝 0) := by
  let : IsProbabilityMeasure (distanceLaw p) := ParetoClanMoving.law_probability 0 (s:=p 3) hp.1 hp.2.1 hp.2.2.1
  let ss := logSample p s
  obtain ⟨r,hr,hrD,δ,hδ,hgood⟩ := iid_good hp ss hc
  refine ⟨r,hr,hrD,δ,hδ,?_⟩
  let A (n : ℕ) := (fun d : Fin n→ℝ ↦ fun i ↦ log (d i)) ⁻¹' bad p r δ c n
  have hA (n : ℕ) : MeasurableSet (A n) :=
    (bad_open p r δ c n).measurableSet.preimage (Measurable.of_eval fun i ↦ measurable_log.comp (measurable_pi_apply i))
  have hT : Tendsto (fun n ↦ (Measure.pi (fun _ : Fin n ↦ distanceLaw p)) (A n)) atTop (𝓝 0) := by
    apply hgood.congr'
    filter_upwards with n
    rw [← data_law s n,Measure.map_apply_of_aemeasurable (data_aemeasurable s n) (hA n)]
    congr 1
    ext w
    change (fun i : Fin n ↦ ss.obs i w)∈bad p r δ c n ↔ (fun i : Fin n ↦ s.obs i w)∈A n
    simp only [A,mem_preimage]
    simp_rw [show ∀ i : ℕ,ss.obs i w=log (s.obs i w) from fun i ↦ logSample_obs p s i w]
  exact transfer_events (ParetoClanFractionalScore.edge_law hp) (shift_dominated hp ha) s A hT

end Asymptotics.ParetoClanConditionalConfine
