module
public import Asymptotics.Families.LeftGB2PowerCompetingFace

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.LeftGB2CompetingProbability
open Twopiece4ExponentialRace Twopiece4GedPathLaw Twopiece4GedProfilePath
open Twopiece4GedRaceConvergence Twopiece4UniformSoftmin

def isolated {n : ℕ} (D : ℝ) : Set (Fin n→ℝ) :=
  {x | ∃ j,∀ i≠j,x j+D≤x i}

theorem isolated_meas {n : ℕ} (D : ℝ) : MeasurableSet (isolated (n:=n) D) := by
  have he : isolated (n:=n) D=⋃ j : Fin n,⋂ i : Fin n,⋂ (_ : i≠j),{x : Fin n→ℝ | x j+D≤x i} := by
    ext x
    simp [isolated]
  rw [he]
  apply MeasurableSet.iUnion
  intro j
  apply MeasurableSet.iInter
  intro i
  apply MeasurableSet.iInter
  intro _
  exact measurableSet_le ((measurable_pi_apply j).add_const _) (measurable_pi_apply i)

theorem isolated_perm {n : ℕ} (D : ℝ) (e : Equiv.Perm (Fin n)) (x : Fin n→ℝ) :
    x ∘ e∈isolated D ↔ x∈isolated D := by
  constructor
  · rintro ⟨j,hj⟩
    refine ⟨e j,fun i hi ↦ ?_⟩
    have H := hj (e.symm i) (by intro h; apply hi; rw [← h,e.apply_symm_apply])
    simpa [Function.comp_apply] using H
  · rintro ⟨j,hj⟩
    refine ⟨e.symm j,fun i hi ↦ ?_⟩
    have H := hj (e i) (by intro h; apply hi; rw [← h,e.symm_apply_apply])
    simpa [Function.comp_apply] using H

theorem race_isolated {n : ℕ} (hn : 1<n) {D : ℝ} (w : ℕ→ℝ) (hw : ∀ j,0<w j)
    (hD : D≤w 1) :
    arrivals n (1/(n:ℝ)) (fun j ↦ w j.val)∈isolated D := by
  have hn0 : 0<n := by omega
  let j : Fin n := ⟨0,hn0⟩
  refine ⟨j,?_⟩
  intro i hi
  have hi0 : 0 < i.val := by
    by_contra! h; apply hi; apply Fin.ext; exact Nat.eq_zero_of_le_zero h
  have he : arrivals n (1/(n:ℝ)) (fun j ↦ w j.val) j=w 0 := by
    rw [arrivals_sum]
    rw [Finset.sum_eq_single j]
    · simp [j,show (n:ℝ)≠0 by exact_mod_cast hn0.ne']
    · intro k _ hk
      have h : ¬k ≤ j := by intro h; apply hk; apply Fin.ext; exact Nat.eq_zero_of_le_zero h
      rw [if_neg h]
    · simp
  rw [he]
  have hI : i.val-1+1<n := by omega
  have hEq : (⟨i.val-1+1,hI⟩ : Fin n)=i := by apply Fin.ext; simp only [Fin.val_mk]; omega
  rw [← hEq,actual_gap hn0 w (i.val-1) hI]
  have H : w 1≤gap w (i.val-1) :=
    Finset.single_le_sum (fun k _ ↦ (hw (k+1)).le) (show 0∈Finset.range (i.val-1+1) by simp)
  linarith [H.trans (gap_le_raceGap hw hI)]

theorem isolated_law {n : ℕ} (hn : 0<n) (D : ℝ) :
    product n (1/(n:ℝ)) (isolated D)=
      stdExpSpace {w | arrivals n (1/(n:ℝ)) (fun j ↦ w j.val)∈isolated D} := by
  let F (x : Fin n→ℝ) := (isolated D).indicator (1 : (Fin n→ℝ)→ℝ≥0∞) x
  have hf : Measurable F := measurable_const.indicator (isolated_meas D)
  have hsym (e : Equiv.Perm (Fin n)) (x : Fin n→ℝ) : F (x ∘ e)=F x := by
    by_cases hx : x∈isolated D
    · unfold F; rw [indicator_of_mem hx,indicator_of_mem ((isolated_perm D e x).2 hx)]; rfl
    · unfold F; rw [indicator_of_notMem hx,indicator_of_notMem (fun h ↦ hx ((isolated_perm D e x).1 h))]
  have H := arrivals_lintegral n (show 0<1/(n:ℝ) by positivity) F hf hsym
  have hA : MeasurableSet ((arrivals n (1/(n:ℝ))) ⁻¹' isolated D) :=
    (arrivals_measurable n _) (isolated_meas D)
  have he : (fun x ↦ F (arrivals n (1/(n:ℝ)) x))=
      ((arrivals n (1/(n:ℝ))) ⁻¹' isolated D).indicator (1 : (Fin n→ℝ)→ℝ≥0∞) := by funext x; rfl
  rw [he,lintegral_indicator_one hA,show F=(isolated D).indicator (1 : (Fin n→ℝ)→ℝ≥0∞) from rfl,
    lintegral_indicator_one (isolated_meas D)] at H
  rw [← H,← prefix_law n,Measure.map_apply (Measurable.of_eval fun i ↦ measurable_pi_apply i.val) hA]
  rfl

theorem isolated_prob {n : ℕ} (hn : 1<n) {D : ℝ} (hD : 0<D) :
    ENNReal.ofReal (exp (-D))≤product n (1/(n:ℝ)) (isolated D) := by
  rw [isolated_law (by omega : 0<n)]
  have hsub : {w | D<w 1} ≤ᵐ[stdExpSpace]
    {w | arrivals n (1/(n:ℝ)) (fun j ↦ w j.val)∈isolated D} := by
    filter_upwards [raw_positive] with w hw h
    exact race_isolated hn w hw h.le
  have hL := measure_mono_ae hsub
  have he : stdExpSpace {w | D<w 1}=ENNReal.ofReal (exp (-D)) := by
    let _ := isProbabilityMeasure_expMeasure (r:=1) one_pos
    have hmap : stdExpSpace.map (fun w : ℕ→ℝ ↦ w 1)=expMeasure 1 := by
      rw [stdExpSpace_def,Measure.infinitePi_map_eval]
    have hM := Measure.map_apply (measurable_pi_apply 1) (measurableSet_Ioi (a:=D))
      (μ:=stdExpSpace)
    rw [hmap,TauCeti.Probability.measure_Ioi_expMeasure one_pos,if_pos hD.le,one_mul] at hM
    exact hM.symm
  rwa [he] at hL

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {a : ℝ}

theorem sample_isolated (ha : 0<a) (s : IIDSample P (expMeasure a)) {n : ℕ} (hn : 1<n) :
    ENNReal.ofReal (exp (-9))≤P {w | LeftGammaRace.marks s n w∈isolated 9} := by
  have h := Measure.map_apply_of_aemeasurable (LeftGammaRace.marks_measurable s n) (isolated_meas (n:=n) 9)
  rw [LeftGammaRace.marks_law ha s (by omega)] at h
  exact (isolated_prob hn (by norm_num : (0:ℝ)<9)).trans_eq h

/-- A fixed positive probability, uniformly in sample size, for the
competing GB2 closure branch at power truth. The exhibited finite
GB2 candidate strictly beats the one-sided sharp trace at true rate. -/
theorem competing_prob (ha : 0<a) (s : IIDSample P (expMeasure a)) {n : ℕ} (hn : 4≤n) :
    ENNReal.ofReal (exp (-9))≤P {w | ∃ j : Fin n,
      (∀ i : Fin n, -s.obs i w≤ -s.obs j w) ∧
      ∃ b p q : ℝ, 0<b ∧ 0<p ∧ 0<q ∧
        LeftGB2PowerCompetingFace.sharp (fun i : Fin n ↦ -s.obs i w) a (-s.obs j w) <
          ∑ i : Fin n,GB2LogLaw.logDensity (-s.obs j w-(9/a)/(n:ℝ)) b p q (-s.obs i w)} := by
  apply (sample_isolated ha s (show 1<n by omega)).trans
  apply measure_mono
  intro w hw
  obtain ⟨j,hj⟩ := hw
  have hnR : 0<(n:ℝ) := Nat.cast_pos.mpr (by omega)
  have hrest (i : Fin n) (hij : i≠j) : -s.obs i w≤ -s.obs j w-(9/a)/(n:ℝ) := by
    have H := hj i hij
    change (n:ℝ)*a*s.obs j w+9≤(n:ℝ)*a*s.obs i w at H
    apply (mul_le_mul_iff_left₀ (mul_pos hnR ha)).mp
    calc
      _ = -((n:ℝ)*a*s.obs i w) := by ring
      _ ≤ -((n:ℝ)*a*s.obs j w)-9 := by linarith
      _ = (-s.obs j w-(9/a)/(n:ℝ))*((n:ℝ)*a) := by field_simp [ha.ne',hnR.ne']
  refine ⟨j,fun i ↦ ?_,?_⟩
  · by_cases h : i=j
    · rw [h]
    · exact (hrest i h).trans (sub_le_self _ (by positivity))
  · have hD : 8/a<9/a := div_lt_div_of_pos_right (by norm_num) ha
    have H := LeftGB2PowerCompetingFace.finite_competing_trace hn (fun i : Fin n ↦ -s.obs i w) j ha hD rfl hrest
    obtain ⟨t,ht,ht'⟩ := (H.and (self_mem_nhdsWithin (s:=Ioi (0:ℝ)))).exists
    have ht0 : 0<t := ht'
    refine ⟨t⁻¹,a*t,((n:ℝ)*a/2)*t,inv_pos.mpr ht0,mul_pos ha ht0,by positivity,ht⟩

theorem sharp_fitted_competition (ha : 0<a) (s : IIDSample P (expMeasure a)) :
    ∀ᶠ n : ℕ in atTop,
      ENNReal.ofReal (exp (-17)/2)≤P {w | ∃ j : Fin n,
        (∀ i : Fin n, -s.obs i w≤ -s.obs j w) ∧
        ∃ b p q : ℝ, 0<b ∧ 0<p ∧ 0<q ∧
          LeftGB2PowerCompetingFace.sharp (fun i : Fin n ↦ -s.obs i w)
            (Threshold.exponentialShape s n w) (-s.obs j w) <
            ∑ i : Fin n,GB2LogLaw.logDensity (-s.obs j w-(17/a)/(n:ℝ)) b p q (-s.obs i w)} := by
  have hC := tendstoInMeasure_iff_norm.mp (LeftGammaRace.sharp_consistent ha s) (a/2) (half_pos ha)
  have hη : 0<ENNReal.ofReal (exp (-17)/2) := ENNReal.ofReal_pos.mpr (by positivity)
  filter_upwards [eventually_ge_atTop (4:ℕ),hC.eventually (Iio_mem_nhds hη)] with n hn hc
  let I := {w | LeftGammaRace.marks s n w∈isolated 17}
  let B := {w | a/2≤‖Threshold.exponentialShape s n w-a‖}
  let C := {w | ∃ j : Fin n,
        (∀ i : Fin n, -s.obs i w≤ -s.obs j w) ∧
        ∃ b p q : ℝ, 0<b ∧ 0<p ∧ 0<q ∧
          LeftGB2PowerCompetingFace.sharp (fun i : Fin n ↦ -s.obs i w)
            (Threshold.exponentialShape s n w) (-s.obs j w) <
            ∑ i : Fin n,GB2LogLaw.logDensity (-s.obs j w-(17/a)/(n:ℝ)) b p q (-s.obs i w)}
  have hI : ENNReal.ofReal (exp (-17))≤P I := by
    have h := Measure.map_apply_of_aemeasurable (LeftGammaRace.marks_measurable s n) (isolated_meas (n:=n) 17)
    rw [LeftGammaRace.marks_law ha s (by omega)] at h
    exact (isolated_prob (by omega : 1<n) (by norm_num : (0:ℝ)<17)).trans_eq h
  have hsub : I⊆C∪B := by
    intro w hw
    by_cases hB : w∈B
    · exact Or.inr hB
    apply Or.inl
    have hA : a/2<Threshold.exponentialShape s n w := by
      have H : ‖Threshold.exponentialShape s n w-a‖<a/2 := lt_of_not_ge hB
      rw [Real.norm_eq_abs] at H
      linarith [(abs_lt.mp H).1]
    let A := Threshold.exponentialShape s n w
    have hA0 : 0<A := (half_pos ha).trans hA
    obtain ⟨j,hj⟩ := hw
    have hnR : 0<(n:ℝ) := Nat.cast_pos.mpr (by omega)
    have hrest (i : Fin n) (hij : i≠j) : -s.obs i w≤ -s.obs j w-(17/a)/(n:ℝ) := by
      have H := hj i hij
      change (n:ℝ)*a*s.obs j w+17≤(n:ℝ)*a*s.obs i w at H
      apply (mul_le_mul_iff_left₀ (mul_pos hnR ha)).mp
      calc
        _ = -((n:ℝ)*a*s.obs i w) := by ring
        _ ≤ -((n:ℝ)*a*s.obs j w)-17 := by linarith
        _ = (-s.obs j w-(17/a)/(n:ℝ))*((n:ℝ)*a) := by field_simp [ha.ne',hnR.ne']
    refine ⟨j,fun i ↦ ?_,?_⟩
    · by_cases h : i=j
      · rw [h]
      · exact (hrest i h).trans (sub_le_self _ (by positivity))
    · have hD : 8/A<17/a := by
        apply (div_lt_div_iff₀ hA0 ha).mpr
        change 8*a<17*A
        nlinarith only [hA,ha]
      have H := LeftGB2PowerCompetingFace.finite_competing_trace hn (fun i : Fin n ↦ -s.obs i w) j hA0 hD rfl hrest
      obtain ⟨t,ht,ht'⟩ := (H.and (self_mem_nhdsWithin (s:=Ioi (0:ℝ)))).exists
      have ht0 : 0<t := ht'
      exact ⟨t⁻¹,A*t,((n:ℝ)*A/2)*t,inv_pos.mpr ht0,mul_pos hA0 ht0,by positivity,ht⟩
  have H := hI.trans ((measure_mono hsub).trans (measure_union_le _ _))
  have hB : P B<ENNReal.ofReal (exp (-17)/2) := hc
  change ENNReal.ofReal (exp (-17)/2)≤P C
  by_contra! hC
  have H' := ENNReal.add_lt_add hC hB
  rw [← ENNReal.ofReal_add (by positivity) (by positivity),show exp (-17)/2+exp (-17)/2=exp (-17) by ring] at H'
  exact (not_lt_of_ge H) H'

#print axioms sharp_fitted_competition
#print axioms competing_prob
#print axioms sample_isolated
end Asymptotics.LeftGB2CompetingProbability
