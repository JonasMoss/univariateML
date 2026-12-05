module

public import Asymptotics.Families.NSBetaMixedScores
public import Asymptotics.Families.NSBetaMixedUniform
public import Asymptotics.Families.SupportCriticalLog
public import Asymptotics.Families.SupportConcaveQuadratic
import all Asymptotics.Families.Beta

set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real RealInnerProductSpace Matrix
open scoped ENNReal InnerProductSpace
namespace Asymptotics.NSBetaCriticalJoint

open NSBetaMixedContrast NSBetaMixedScores

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {k : ℕ}
local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "F" => EuclideanSpace ℝ (Fin k)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)

noncomputable def rate := Endpoint.criticalRate
noncomputable def coefficient (p : V) := NSBetaEdge.coefficient (p 0) (p 1)/2
noncomputable def nuisance (p : V) (e : Fin k ↪ Fin 2) (n : ℕ) (v : F) :=
  p+(sqrt (n:ℝ))⁻¹•Held.includeCoordinates e v
noncomputable def endpointScore (p : V) (s : IIDSample P (betaMeasure (p 0) (p 1))) (n : ℕ) (w : Ω) :=
  (∑ i ∈ Finset.range n,((s.obs i w)⁻¹-(p 0+p 1-1)/(p 0-1)))/rate n
noncomputable def regularScore (p : V) (e : Fin k ↪ Fin 2)
    (s : IIDSample P (betaMeasure (p 0) (p 1))) (n : ℕ) (w : Ω) :=
  normalizedScore s (freeScore p e) n w
noncomputable def jointContrast (p : V) (e : Fin k ↪ Fin 2)
    (s : IIDSample P (betaMeasure (p 0) (p 1))) (n : ℕ) (w : Ω) (z : ℝ×F) :=
  let q := nuisance p e n z.2
  let d : Fin n→ℝ := fun i ↦ s.obs i w
  contrast d (q 0) (q 1) (z.1/rate n) 0-contrast d (p 0) (p 1) 0 0
noncomputable def quadratic (p : V) (e : Fin k ↪ Fin 2)
    (s : IIDSample P (betaMeasure (p 0) (p 1))) (n : ℕ) (w : Ω) (z : ℝ×F) :=
  endpointScore p s n w*z.1-coefficient p*z.1^2/2+
    ⟪regularScore p e s n w,z.2⟫-⟪op (freeInfo p e) z.2,z.2⟫/2

theorem coefficient_pos {p : V} (ha : 0<p 0) (hb : 0<p 1) : 0<coefficient p :=
  div_pos (inv_pos.mpr (beta_pos ha hb)) (by norm_num)

theorem fixed_contrast_eq {n : ℕ} (d : Fin n→ℝ) (p : V) :
    contrast d (p 0) (p 1) 0 0=∑ i,Beta.logDensity (d i) p := by
  simp only [contrast,Beta.logDensity,Beta.pairLogDensity,add_zero,log_one,mul_zero,sub_zero,
    Finset.sum_sub_distrib,Finset.sum_add_distrib,← Finset.mul_sum,Finset.sum_const,
    Finset.card_univ,Fintype.card_fin,nsmul_eq_mul]

theorem nuisance_norm {p : V} (e : Fin k ↪ Fin 2) {n : ℕ} (hn : 0<n) (v : F) (i : Fin 2) :
    |nuisance p e n v i-p i|≤‖v‖/sqrt (n:ℝ) := by
  have hs : 0<sqrt (n:ℝ) := sqrt_pos.mpr (Nat.cast_pos.mpr hn)
  have H := PiLp.norm_apply_le (Held.includeCoordinates e v) i
  rw [Real.norm_eq_abs,(Held.includeCoordinates_isometry e).norm_map_of_map_zero (map_zero _) v] at H
  change |p i+(sqrt (n:ℝ))⁻¹*Held.includeCoordinates e v i-p i|≤_
  rw [add_sub_cancel_left,abs_mul,abs_of_pos (inv_pos.mpr hs)]
  simpa [div_eq_mul_inv,mul_comm] using mul_le_mul_of_nonneg_left H (inv_nonneg.mpr hs.le)

/-- Full regular shape contrast restricted to any held-coordinate slice. -/
theorem uniform_regular {p : V} (ha : 0<p 0) (hb : 0<p 1) (e : Fin k ↪ Fin 2)
    (s : IIDSample P (betaMeasure (p 0) (p 1))) (M ε : ℝ) (hM : 0<M) (hε : 0<ε) :
    Tendsto (fun n ↦ P {w | ∃ v : F,‖v‖≤M ∧
      ε≤|contrast (fun i : Fin n ↦ s.obs i w) (nuisance p e n v 0) (nuisance p e n v 1) 0 0-
        contrast (fun i : Fin n ↦ s.obs i w) (p 0) (p 1) 0 0-⟪regularScore p e s n w,v⟫+
        ⟪op (freeInfo p e) v,v⟫/2|}) atTop (𝓝 0) := by
  have H := SupportConcaveQuadratic.uniform_quadratic (Beta.regular ha hb s) M ε hM hε
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds H (fun _ ↦ bot_le)
  intro n
  apply measure_mono
  rintro w ⟨v,hv,hh⟩
  let A := Held.includeCoordinates e
  refine ⟨A v,?_,?_⟩
  · simpa [A,(Held.includeCoordinates_isometry e).norm_map_of_map_zero (map_zero _) v] using hv
  · have hscore : ⟪regularScore p e s n w,v⟫=⟪normalizedScore s (Beta.score p) n w,A v⟫ := by
      unfold regularScore freeScore normalizedScore
      rw [← map_sum,← map_smul,ContinuousLinearMap.adjoint_inner_left]
    have hi : ⟪op (freeInfo p e) v,v⟫=⟪op (Beta.information p) (A v),A v⟫ := by
      unfold freeInfo
      rw [← Held.includeCoordinates_information (J:=Beta.information p) e]
      exact Held.information_quadratic A (Beta.information p) v
    rw [fixed_contrast_eq,fixed_contrast_eq,hscore,hi] at hh
    have he (q : V) : (∑ i : Fin n,Beta.logDensity (s.obs i w) q)=sampleLogLikelihood s Beta.logDensity n w q := by
      rw [Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ Beta.logDensity (s.obs i w) q)]
      rfl
    rw [he,he] at hh
    exact hh

/-- The normalizing width term has a negligible second-order remainder
at the critical scale. -/
theorem width_remainder {u : ℝ} (hu : |u|≤1/2) : |log (1+u)-u|≤4*u^2 := by
  have H := SupportCriticalLog.log_gap_error (d:=1) one_pos (by norm_num : (0:ℝ)≤1/2) le_rfl (by simpa using hu)
  simp only [log_one,sub_zero,div_one,show 6*(1/2:ℝ)=3 by norm_num] at H
  have hh := abs_sub (log (1+u)-u+u^2/2) (u^2/2)
  rw [add_sub_cancel_right,abs_of_nonneg (by positivity : 0≤u^2/2)] at hh
  linarith [sq_nonneg u]

theorem uniform_endpoint {p : V} (ha : p 0=2) (hb : 0<p 1)
    (s : IIDSample P (betaMeasure (p 0) (p 1))) (M ε : ℝ) (hM : 0<M) (hε : 0<ε) :
    Tendsto (fun n ↦ P {w | ∃ v : ℝ,|v|≤M ∧
      ε≤|contrast (fun i : Fin n ↦ s.obs i w) (p 0) (p 1) (v/rate n) 0-
        contrast (fun i : Fin n ↦ s.obs i w) (p 0) (p 1) 0 0-
        endpointScore p s n w*v+coefficient p*v^2/2|}) atTop (𝓝 0) := by
  have ha0 : 0<p 0 := by linarith
  let := isProbabilityMeasureBeta ha0 hb
  have h := NSBetaEdge.edge ha0 hb
  have he : Edge.EdgeLaw (betaMeasure (p 0) (p 1)) (coefficient p) 2 := by
    simpa [coefficient,ha] using h.1
  have hd : Edge.EdgeDensity (betaMeasure (p 0) (p 1)) (coefficient p) 2 (betaPDFReal (p 0) (p 1)) := by
    simpa [coefficient,ha] using h.2
  have H := SupportCriticalLog.uniform_log_gap he hd s M (ε/2) hM (by positivity)
  have H' := (ENNReal.tendsto_toReal_zero_iff (fun _ ↦ measure_ne_top _ _)).mp H
  have hW : Tendsto (fun n : ℕ ↦ 4*(p 0+p 1-1)*M^2*((n:ℝ)/(rate n)^2)) atTop (𝓝 0) := by
    simpa [rate] using NSBetaEdge.critical_negligible.const_mul (4*(p 0+p 1-1)*M^2)
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds H' (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [Endpoint.criticalRate_atTop.eventually (eventually_gt_atTop (2*M)),
    hW.eventually (Iio_mem_nhds (show 0<ε/2 by positivity))] with n hn hW
  apply measure_mono
  rintro w ⟨v,hv,herr⟩
  have hr : 0<rate n := by linarith [show 2*M<rate n from hn]
  have hU : |v/rate n|≤1/2 := by
    rw [abs_div,abs_of_pos hr]
    exact (div_le_iff₀ hr).mpr (by linarith [show 2*M<rate n from hn])
  have hR := width_remainder hU
  have heq : contrast (fun i : Fin n ↦ s.obs i w) (p 0) (p 1) (v/rate n) 0-
        contrast (fun i : Fin n ↦ s.obs i w) (p 0) (p 1) 0 0-
        endpointScore p s n w*v+coefficient p*v^2/2 =
      SupportCriticalLog.gapContrast s n w v-v/rate n*(∑ i : Fin n,(s.obs i w)⁻¹)+coefficient p*v^2/2-
        (n:ℝ)*(p 0+p 1-1)*(log (1+v/rate n)-v/rate n) := by
    unfold contrast endpointScore SupportCriticalLog.gapContrast
    simp only [add_zero,log_one,mul_zero,sub_zero,Finset.sum_sub_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul]
    rw [Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ (s.obs i w)⁻¹)]
    have he : p 0-1=1 := by linarith
    rw [he,one_mul,div_one]
    unfold rate
    ring
  rw [heq] at herr
  have htri := abs_sub (SupportCriticalLog.gapContrast s n w v-v/rate n*(∑ i : Fin n,(s.obs i w)⁻¹)+coefficient p*v^2/2)
    ((n:ℝ)*(p 0+p 1-1)*(log (1+v/rate n)-v/rate n))
  have hpos : 0≤(n:ℝ)*(p 0+p 1-1) := mul_nonneg (Nat.cast_nonneg _) (by linarith)
  rw [abs_mul,abs_of_nonneg hpos] at htri
  have hV : v^2≤M^2 := by nlinarith [sq_abs v,(abs_le.mp hv).1,(abs_le.mp hv).2]
  have hbound : (n:ℝ)*(p 0+p 1-1)*|log (1+v/rate n)-v/rate n|≤4*(p 0+p 1-1)*M^2*((n:ℝ)/(rate n)^2) := by
    calc
      _ ≤ (n:ℝ)*(p 0+p 1-1)*(4*(v/rate n)^2) := mul_le_mul_of_nonneg_left hR hpos
      _ = 4*(p 0+p 1-1)*((n:ℝ)/(rate n)^2)*v^2 := by ring
      _ ≤ 4*(p 0+p 1-1)*((n:ℝ)/(rate n)^2)*M^2 := mul_le_mul_of_nonneg_left hV (mul_nonneg (by linarith : 0≤4*(p 0+p 1-1)) (div_nonneg (Nat.cast_nonneg _) (sq_nonneg _)))
      _ = _ := by ring
  refine ⟨v,hv,?_⟩
  change ε/2≤|SupportCriticalLog.gapContrast s n w v-v/rate n*(∑ i : Fin n,(s.obs i w)⁻¹)+coefficient p*v^2/2|
  linarith


theorem uniform_joint {p : V} (ha : p 0=2) (hb : 0<p 1) (e : Fin k ↪ Fin 2)
    (s : IIDSample P (betaMeasure (p 0) (p 1))) (M ε : ℝ) (hM : 0<M) (hε : 0<ε) :
    Tendsto (fun n ↦ P {w | ∃ z : ℝ×F,‖z‖≤M ∧
      ε≤|jointContrast p e s n w z-quadratic p e s n w z|}) atTop (𝓝 0) := by
  have ha0 : 0<p 0 := by linarith
  let := isProbabilityMeasureBeta ha0 hb
  have he : Edge.EdgeLaw (betaMeasure (p 0) (p 1)) (coefficient p) 2 := by
    simpa [coefficient,ha] using (NSBetaEdge.edge ha0 hb).1
  let δ := ε/4
  have hδ : 0<δ := by positivity
  have H1 := uniform_endpoint ha hb s M δ hM hδ
  have H2 := uniform_regular ha0 hb e s M δ hM hδ
  have H3 := NSBetaMixedUniform.uniform_mixed (a:=p 0) (b:=p 1) (by linarith) hb s rate
    Endpoint.criticalRate_atTop Endpoint.GPDJoint.critical_sqrt_ratio M M δ hM hM hδ
  have H4 := (ENNReal.tendsto_toReal_zero_iff (fun _ ↦ measure_ne_top _ _)).mp
    (Edge.Gaussian.critical_clearance he s (2*M) (by positivity))
  have H := ((H1.add H2).add H3).add H4
  simp only [add_zero] at H
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds H (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [Endpoint.criticalRate_atTop.eventually (eventually_gt_atTop 0),
    eventually_gt_atTop (0:ℕ)] with n hr hn
  have hr' : 0<rate n := hr
  let E := {w | ∃ v : ℝ,|v|≤M ∧
      δ≤|contrast (fun i : Fin n ↦ s.obs i w) (p 0) (p 1) (v/rate n) 0-
        contrast (fun i : Fin n ↦ s.obs i w) (p 0) (p 1) 0 0-
        endpointScore p s n w*v+coefficient p*v^2/2|}
  let N := {w | ∃ v : F,‖v‖≤M ∧
      δ≤|contrast (fun i : Fin n ↦ s.obs i w) (nuisance p e n v 0) (nuisance p e n v 1) 0 0-
        contrast (fun i : Fin n ↦ s.obs i w) (p 0) (p 1) 0 0-⟪regularScore p e s n w,v⟫+
        ⟪op (freeInfo p e) v,v⟫/2|}
  let C := {w | ∃ u A B : ℝ, |u|≤M/rate n ∧
      |A-p 0|≤M/sqrt (n:ℝ) ∧ |B-p 1|≤M/sqrt (n:ℝ) ∧
      (∀ i : Fin n, |u|≤s.obs i w/2) ∧
      δ≤|contrast (fun i : Fin n ↦ s.obs i w) A B u 0 -
        contrast (fun i : Fin n ↦ s.obs i w) (p 0) (p 1) u 0 -
        (contrast (fun i : Fin n ↦ s.obs i w) A B 0 0 -
         contrast (fun i : Fin n ↦ s.obs i w) (p 0) (p 1) 0 0)|}
  let G := {w | ∃ i : Fin n,s.obs i w≤2*M/rate n}
  have hsub : {w | ∃ z : ℝ×F,‖z‖≤M ∧
      ε≤|jointContrast p e s n w z-quadratic p e s n w z|}⊆((E∪N)∪C)∪G := by
    rintro w ⟨z,hz,herr⟩
    by_contra hbad
    let d : Fin n→ℝ := fun i ↦ s.obs i w
    let q := nuisance p e n z.2
    let u := z.1/rate n
    have hz1 : |z.1|≤M := (le_max_left _ _).trans (by simpa [Prod.norm_def,Real.norm_eq_abs] using hz)
    have hz2 : ‖z.2‖≤M := (le_max_right _ _).trans (by simpa [Prod.norm_def] using hz)
    have hu : |u|≤M/rate n := by
      unfold u
      rw [abs_div,abs_of_pos hr']
      exact div_le_div_of_nonneg_right hz1 hr'.le
    have hgap (i : Fin n) : |u|≤d i/2 := by
      have hh : 2*M/rate n<d i := lt_of_not_ge fun h ↦ hbad (Or.inr ⟨i,h⟩)
      linarith [show 2*M/rate n=2*(M/rate n) by ring]
    have h1 : |contrast d (p 0) (p 1) u 0-contrast d (p 0) (p 1) 0 0-
        endpointScore p s n w*z.1+coefficient p*z.1^2/2|<δ :=
      lt_of_not_ge fun h ↦ hbad (Or.inl (Or.inl (Or.inl ⟨z.1,hz1,h⟩)))
    have h2 : |contrast d (q 0) (q 1) 0 0-contrast d (p 0) (p 1) 0 0-⟪regularScore p e s n w,z.2⟫+
        ⟪op (freeInfo p e) z.2,z.2⟫/2|<δ :=
      lt_of_not_ge fun h ↦ hbad (Or.inl (Or.inl (Or.inr ⟨z.2,hz2,h⟩)))
    have hcoord (i : Fin 2) : |q i-p i|≤M/sqrt (n:ℝ) :=
      (nuisance_norm e hn z.2 i).trans (div_le_div_of_nonneg_right hz2 (sqrt_nonneg _))
    have h3 : |contrast d (q 0) (q 1) u 0-contrast d (p 0) (p 1) u 0-
        (contrast d (q 0) (q 1) 0 0-contrast d (p 0) (p 1) 0 0)|<δ :=
      lt_of_not_ge fun h ↦ hbad (Or.inl (Or.inr ⟨u,q 0,q 1,hu,hcoord 0,hcoord 1,hgap,h⟩))
    have heq : jointContrast p e s n w z-quadratic p e s n w z =
      (contrast d (p 0) (p 1) u 0-contrast d (p 0) (p 1) 0 0-
        endpointScore p s n w*z.1+coefficient p*z.1^2/2)+
      (contrast d (q 0) (q 1) 0 0-contrast d (p 0) (p 1) 0 0-⟪regularScore p e s n w,z.2⟫+
        ⟪op (freeInfo p e) z.2,z.2⟫/2)+
      (contrast d (q 0) (q 1) u 0-contrast d (p 0) (p 1) u 0-
        (contrast d (q 0) (q 1) 0 0-contrast d (p 0) (p 1) 0 0)) := by
      unfold jointContrast quadratic
      dsimp only
      change contrast d (q 0) (q 1) u 0-contrast d (p 0) (p 1) 0 0-_=_
      ring
    rw [heq] at herr
    have htri' := abs_add_le (contrast d (p 0) (p 1) u 0-contrast d (p 0) (p 1) 0 0-
        endpointScore p s n w*z.1+coefficient p*z.1^2/2)
      (contrast d (q 0) (q 1) 0 0-contrast d (p 0) (p 1) 0 0-⟪regularScore p e s n w,z.2⟫+
        ⟪op (freeInfo p e) z.2,z.2⟫/2)
    have hlim := herr.trans (abs_add_le _ _)
    have hlim' := hlim.trans (add_le_add htri' le_rfl)
    dsimp [δ] at h1 h2 h3
    linarith
  exact (measure_mono hsub).trans ((measure_union_le _ _).trans
    (add_le_add ((measure_union_le _ _).trans (add_le_add (measure_union_le _ _) le_rfl)) le_rfl))

end Asymptotics.NSBetaCriticalJoint
