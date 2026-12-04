module

public import Asymptotics.Families.DiscreteGammaConfinement
public import Asymptotics.Families.DiscreteGammaIdentification
public import Asymptotics.Confine.Basic
import all UnivariateML.Family.AllFreeDGamma
import all Asymptotics.Families.DiscreteGamma

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal

namespace Asymptotics.DiscreteGamma

open UnivariateML.Discrete3DGamma UnivariateML.AllFreeDGamma

theorem jointLog_continuousOn (k : ℕ) : ContinuousOn (jointLog k) jointDomain := by
  intro p hp
  have ha : 0 < p.1 := hp.1
  have hr : 0 < p.2 := hp.2
  have hc (y : ℝ) : ContinuousAt (fun q : Param ↦ cdf (gammaMeasure q.1 1) (y*q.2)) p := by
    let F (q : Param) := (q.1,y*q.2)
    exact (cdf_joint_continuous (p:=F p) ha).comp (show ContinuousAt F p by unfold F; fun_prop)
  have h := (hc ((k:ℝ)+1)).sub (hc (k:ℝ))
  exact (h.log (cell_positive ha hr k).ne').continuousWithinAt

theorem jointLog_lower {q : Param} (hq : q ∈ jointDomain) {k : ℕ} (hk : 0 < k) :
    q.1*Real.log q.2-Real.log (Gamma q.1)-(|q.1-1|+q.2)*((k:ℝ)+1) ≤ jointLog k q := by
  have ha : 0 < q.1 := hq.1
  have hr : 0 < q.2 := hq.2
  let B := q.1*Real.log q.2-Real.log (Gamma q.1)-(|q.1-1|+q.2)*((k:ℝ)+1)
  have hB (x : ℝ) (hx : x ∈ Icc (k:ℝ) ((k:ℝ)+1)) : Real.exp B ≤ gammaPDFReal q.1 q.2 x := by
    have hx0 : 0 < x := (Nat.cast_pos.mpr hk).trans_le hx.1
    have hx1 : 1 ≤ x := (by exact_mod_cast hk : (1:ℝ) ≤ k).trans hx.1
    rw [← Real.exp_log (gammaPDFReal_pos ha hr hx0),Real.exp_le_exp,gamma_log_eq ha hr hx0]
    have hlog0 := Real.log_nonneg hx1
    have hlog := Real.log_le_sub_one_of_pos hx0
    have ha1 := neg_abs_le (q.1-1)
    have h1 := mul_le_mul_of_nonneg_right ha1 hlog0
    have h2 := mul_le_mul_of_nonneg_left (show Real.log x ≤ (k:ℝ)+1 by linarith [hx.2]) (abs_nonneg (q.1-1))
    have h3 := mul_le_mul_of_nonneg_left hx.2 hr.le
    unfold B
    linarith
  have hi : IntervalIntegrable (gammaPDFReal q.1 q.2) volume (k:ℝ) ((k:ℝ)+1) := by
    apply ContinuousOn.intervalIntegrable
    intro x hx
    rw [uIcc_of_le (by linarith : (k:ℝ) ≤ (k:ℝ)+1)] at hx
    exact (gammaPDF_continuousAt_pos _ _ ((Nat.cast_pos.mpr hk).trans_le hx.1)).continuousWithinAt
  have hle : Real.exp B ≤ cellProb q.1 q.2 k := by
    rw [cell_fixed_integral ha hr hk]
    have hh := intervalIntegral.integral_mono_on (by linarith : (k:ℝ) ≤ (k:ℝ)+1)
      (intervalIntegrable_const (c:=Real.exp B)) hi hB
    simpa using hh
  have hh := Real.log_le_log (Real.exp_pos B) hle
  rwa [Real.log_exp] at hh

theorem jointLog_integrable {p q : Param} (hp : p ∈ jointDomain) (hq : q ∈ jointDomain) :
    Integrable (fun k ↦ jointLog k q) (law p.1 p.2) := by
  let := law_probability hp.1 hp.2
  let C := |q.1*Real.log q.2-Real.log (Gamma q.1)|+|jointLog 0 q|
  let A := |q.1-1|+q.2
  have hC : 0 ≤ C := by dsimp [C]; positivity
  have hA : 0 ≤ A := add_nonneg (abs_nonneg _) hq.2.le
  apply ((integrable_const C).add (((count_integrable hp.1 hp.2).add (integrable_const 1)).const_mul A)).mono'
    Measurable.of_discrete.aestronglyMeasurable
  filter_upwards with k
  change ‖jointLog k q‖ ≤ C+A*((k:ℝ)+1)
  by_cases hk : k=0
  · subst k
    rw [Real.norm_eq_abs]
    dsimp [C]
    norm_num; linarith [abs_nonneg (q.1*Real.log q.2-Real.log (Gamma q.1))]
  · have hl := jointLog_lower hq (Nat.pos_of_ne_zero hk)
    have hn : jointLog k q ≤ 0 := Real.log_nonpos (cell_positive hq.1 hq.2 k).le
      (cell_le_one hq.1 hq.2 k)
    rw [Real.norm_eq_abs,abs_of_nonpos hn]
    unfold C A
    linarith [neg_abs_le (q.1*Real.log q.2-Real.log (Gamma q.1)),abs_nonneg (jointLog 0 q)]

theorem joint_ratio_integral {p q : Param} (hp : p ∈ jointDomain) (hq : q ∈ jointDomain) :
    Integrable (fun k ↦ Real.exp (jointLog k q-jointLog k p)) (law p.1 p.2) ∧
      (∫ k, Real.exp (jointLog k q-jointLog k p) ∂law p.1 p.2)=1 := by
  let R (k : ℕ) := Real.exp (jointLog k q-jointLog k p)
  have hR (k : ℕ) : cellProb p.1 p.2 k*R k=cellProb q.1 q.2 k := by
    unfold R jointLog
    rw [Real.exp_sub,Real.exp_log (cell_positive hq.1 hq.2 k),Real.exp_log (cell_positive hp.1 hp.2 k)]
    field_simp [(cell_positive hp.1 hp.2 k).ne']
  let := law_probability hq.1 hq.2
  have hsum : HasSum (cellProb q.1 q.2) 1 := by
    have hi : Integrable (fun _ : ℕ ↦ (1:ℝ)) (law q.1 q.2) := integrable_const _
    have hS := hi
    rw [law,integrable_withDensity_iff_integrable_smul' Measurable.of_discrete
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top),integrable_count_iff] at hS
    have hEq (k : ℕ) : ‖(ENNReal.ofReal (cellProb q.1 q.2 k)).toReal • (1:ℝ)‖=cellProb q.1 q.2 k := by
      rw [ENNReal.toReal_ofReal (cell_positive hq.1 hq.2 k).le,smul_eq_mul,mul_one,
        Real.norm_of_nonneg (cell_positive hq.1 hq.2 k).le]
    change Summable (fun k : ℕ ↦ ‖(ENNReal.ofReal (cellProb q.1 q.2 k)).toReal • (1:ℝ)‖) at hS
    simp_rw [hEq] at hS
    have hI := integral_countable hi
    simp_rw [measureReal_def,law_cell,ENNReal.toReal_ofReal (cell_positive hq.1 hq.2 _).le,
      smul_eq_mul,mul_one] at hI
    have he : (∫ _ : ℕ, (1:ℝ) ∂law q.1 q.2)=1 := by simp
    rw [he] at hI
    exact hS.hasSum_iff.mpr hI.symm
  have hi : Integrable R (law p.1 p.2) := by
    rw [law,integrable_withDensity_iff_integrable_smul' Measurable.of_discrete
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top),integrable_count_iff]
    change Summable (fun k : ℕ ↦ ‖(ENNReal.ofReal (cellProb p.1 p.2 k)).toReal • R k‖)
    have he (k : ℕ) : ‖(ENNReal.ofReal (cellProb p.1 p.2 k)).toReal • R k‖=cellProb q.1 q.2 k := by
      rw [ENNReal.toReal_ofReal (cell_positive hp.1 hp.2 k).le,smul_eq_mul,hR,
        Real.norm_of_nonneg (cell_positive hq.1 hq.2 k).le]
    simp_rw [he]
    exact hsum.summable
  refine ⟨hi,?_⟩
  change (∫ k,R k ∂law p.1 p.2)=1
  rw [integral_countable hi]
  have he (k : ℕ) : (law p.1 p.2).real {k} • R k=cellProb q.1 q.2 k := by
    rw [measureReal_def,law_cell,ENNReal.toReal_ofReal (cell_positive hp.1 hp.2 k).le,smul_eq_mul,hR]
  simp_rw [he]
  exact hsum.tsum_eq

theorem expected_jointLog_lt {p q : Param} (hp : p ∈ jointDomain) (hq : q ∈ jointDomain) (hne : q≠p) :
    (∫ k,jointLog k q ∂law p.1 p.2)<∫ k,jointLog k p ∂law p.1 p.2 := by
  let := law_probability hp.1 hp.2
  let L (k : ℕ) := jointLog k q-jointLog k p
  let U (k : ℕ) := Real.exp (L k)-1-L k
  have hL : Integrable L (law p.1 p.2) := (jointLog_integrable hp hq).sub (jointLog_integrable hp hp)
  have hr := joint_ratio_integral hp hq
  have hU : Integrable U (law p.1 p.2) := (hr.1.sub (integrable_const _)).sub hL
  have hUnn (k : ℕ) : 0≤U k := by
    dsimp [U]
    linarith [Real.add_one_le_exp (L k)]
  have hUint : (∫ k,U k ∂law p.1 p.2) =
      (∫ k,jointLog k p ∂law p.1 p.2)-(∫ k,jointLog k q ∂law p.1 p.2) := by
    have hA : Integrable (fun k ↦ Real.exp (L k)-1) (law p.1 p.2) := hr.1.sub (integrable_const _)
    change (∫ k,Real.exp (L k)-1-L k ∂law p.1 p.2)=_
    rw [integral_sub hA hL,integral_sub hr.1 (integrable_const _)]
    have hh : (∫ k,Real.exp (L k) ∂law p.1 p.2)=1 := hr.2
    change _ - (∫ k, L k ∂law p.1 p.2)=_
    have hL' : (∫ k,L k ∂law p.1 p.2)=(∫ k,jointLog k q ∂law p.1 p.2)-(∫ k,jointLog k p ∂law p.1 p.2) :=
      integral_sub (jointLog_integrable hp hq) (jointLog_integrable hp hp)
    rw [hh,hL']
    simp
  have hpos : 0<∫ k,U k ∂law p.1 p.2 := by
    apply lt_of_le_of_ne' (integral_nonneg hUnn)
    intro hz
    have hae := (integral_eq_zero_iff_of_nonneg_ae (ae_of_all _ hUnn) hU).mp hz
    have he (k : ℕ) : U k=0 := by
      by_contra h
      have hh : law p.1 p.2 {k}≤law p.1 p.2 {j | U j≠0} := measure_mono (by
        intro j hj
        have hj' : j=k := mem_singleton_iff.mp hj
        subst j
        exact h)
      have hzero : law p.1 p.2 {j | U j≠0}=0 := mem_ae_iff.mp hae
      rw [hzero,law_cell] at hh
      exact (not_le_of_gt (ENNReal.ofReal_pos.mpr (cell_positive hp.1 hp.2 k))) hh
    have hall (k : ℕ) : cellProb q.1 q.2 k=cellProb p.1 p.2 k := by
      by_contra hn
      have hlog : L k≠0 := by
        intro h
        apply hn
        have h' : jointLog k q=jointLog k p := sub_eq_zero.mp h
        unfold jointLog at h'
        exact Real.log_injOn_pos (cell_positive hq.1 hq.2 k) (cell_positive hp.1 hp.2 k) h'
      have hExp : Real.exp (L k)≠1 := by simpa using hlog
      have h := Real.log_lt_sub_one_of_pos (Real.exp_pos (L k)) hExp
      rw [Real.log_exp] at h
      have hh := he k
      dsimp [U] at hh
      linarith
    have h := three_cells_identifiable hq.1 hq.2 hp.1 hp.2 (hall 1) (hall 3) (hall 5)
    exact hne (Prod.ext h.1 h.2)
  rw [hUint] at hpos
  linarith

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem joint_compact_separation {p : Param} (hp : p ∈ jointDomain)
    (s : IIDSample P (law p.1 p.2)) {K : Set Param} (hK : IsCompact K)
    (hdom : K ⊆ jointDomain) {ε : ℝ} (hε : 0 < ε) :
    ∃ δ > 0, Excludes P (meanGap s jointLog p) (K ∩ {q | ε ≤ dist q p}) δ := by
  let := law_probability hp.1 hp.2
  have hA : IsCompact (K ∩ {q | ε ≤ dist q p}) :=
    hK.inter_right (isClosed_le continuous_const (continuous_id.dist continuous_const))
  apply compact_excludes_of_continuous s hA inter_subset_left (by simp [hε.not_ge])
    Measurable.of_discrete (jointLog_integrable hp hp) (fun _ _ ↦ Measurable.of_discrete)
    (fun q hq ↦ jointLog_integrable hp (hdom hq)) (fun k ↦ (jointLog_continuousOn k).mono hdom) ?_ ?_
  · intro q hq
    refine ⟨univ,fun _ ↦ 0,isOpen_univ,mem_univ _,integrable_const _,?_⟩
    exact ae_of_all _ fun k q hq ↦ Real.log_nonpos
      (cell_positive (hdom hq.1).1 (hdom hq.1).2 k).le
      (cell_le_one (hdom hq.1).1 (hdom hq.1).2 k)
  · exact fun q hq hne ↦ expected_jointLog_lt hp (hdom hq) hne

theorem joint_full_domain_excludes {p : Param} (hp : p ∈ jointDomain)
    (s : IIDSample P (law p.1 p.2)) {ε : ℝ} (hε : 0 < ε) :
    ∃ δ > 0, Excludes P (meanGap s jointLog p) (jointDomain ∩ {q | ε ≤ dist q p}) δ := by
  obtain ⟨K,hK,hdom,δ,hδ,hconf⟩ := joint_compact_confinement hp s
  obtain ⟨d,hd,hsep⟩ := joint_compact_separation hp s hK hdom hε
  refine ⟨min δ d,lt_min hδ hd,(hconf.union hsep).mono ?_ le_rfl⟩
  intro q hq
  by_cases h : q ∈ K
  · exact Or.inr ⟨h,hq.2⟩
  · exact Or.inl ⟨hq.1,h⟩

theorem joint_consistent_of_gap {p : Param} (hp : p ∈ jointDomain)
    (s : IIDSample P (law p.1 p.2)) (m : EstimatorSequence Ω Param) {slack : ℕ → Ω → ℝ}
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hfit : Tendsto (fun n ↦ P {w | ¬ (m.estimate n w ∈ jointDomain ∧
      meanGap s jointLog p n w (m.estimate n w) ≤ slack n w)}) atTop (𝓝 0)) :
    Consistent P m.estimate p := by
  apply consistent_of_positive_excludes m (K:=jointDomain) _ _ hs hfit
  · refine ⟨1,one_pos,fun _ ↦ univ,by simp,?_⟩
    intro n w hw q hq
    exact False.elim (hq.2 hq.1)
  · intro ε hε
    exact joint_full_domain_excludes hp s hε

end Asymptotics.DiscreteGamma

end
