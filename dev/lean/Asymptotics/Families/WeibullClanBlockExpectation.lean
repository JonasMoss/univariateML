module

public import Asymptotics.Families.WeibullClanConcaveBlock
public import Asymptotics.Families.WeibullClanFaceExclusion

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.WeibullClan
open GenGamma (spike spike_measurable)

variable {ν : Measure ℝ} [IsProbabilityMeasure ν]
local notation "μ" n => (Measure.pi fun _ : Fin n ↦ ν)

/-- Pair law under a finite iid product, for arbitrary block length. -/
theorem pair_map {n : ℕ} {i j : Fin n} (hij : i≠j) :
    MeasurePreserving (fun x : Fin n → ℝ ↦ (x i,x j)) (μ n) (ν.prod ν) := by
  have h : iIndepFun (fun i (x : Fin n → ℝ) ↦ x i) (μ n) :=
    iIndepFun_pi (X := fun _ ↦ id) fun _ ↦ aemeasurable_id
  refine ⟨(measurable_pi_apply i).prodMk (measurable_pi_apply j),?_⟩
  rw [(h.indepFun hij).map_prod_eq_prod_map_map (measurable_pi_apply i).aemeasurable
    (measurable_pi_apply j).aemeasurable,
    (measurePreserving_eval (fun _ : Fin n ↦ ν) i).map_eq,
    (measurePreserving_eval (fun _ : Fin n ↦ ν) j).map_eq]

@[expose] noncomputable def pairAverage {n : ℕ} (f : ℝ × ℝ → ℝ) (y : Fin n → ℝ) : ℝ :=
  (∑ i : Fin n,∑ j : Fin n,if i=j then 0 else f (y i,y j))/((n:ℝ)*(n-1))

theorem pairAverage_measurable {n : ℕ} {f : ℝ × ℝ → ℝ} (hf : Measurable f) :
    Measurable (pairAverage (n:=n) f) := by
  unfold pairAverage
  apply Measurable.div_const
  apply Finset.measurable_fun_sum
  intro i _
  apply Finset.measurable_fun_sum
  intro j _
  split_ifs
  · exact measurable_const
  · exact hf.comp ((measurable_pi_apply i).prodMk (measurable_pi_apply j))

theorem pairAverage_integrable {n : ℕ} {f : ℝ × ℝ → ℝ}
    (hf : Measurable f) (hi : Integrable f (ν.prod ν)) :
    Integrable (pairAverage (n:=n) f) (μ n) := by
  unfold pairAverage
  apply Integrable.div_const
  apply integrable_finsetSum
  intro i _
  apply integrable_finsetSum
  intro j _
  split_ifs with h
  · exact integrable_const _
  · exact (pair_map h).integrable_comp_of_integrable hi

theorem pairAverage_const {n : ℕ} (hn : 2≤n) (C : ℝ) (y : Fin n → ℝ) :
    pairAverage (fun _ ↦ C) y=C := by
  unfold pairAverage
  have he (i : Fin n) : (∑ j : Fin n,if i=j then (0:ℝ) else C)=(n:ℝ)*C-C := by
    calc
      _ = ∑ j : Fin n, (C-(if i=j then C else 0)) := by
        apply Finset.sum_congr rfl
        intro j _
        split_ifs <;> ring
      _ = _ := by simp [Finset.sum_sub_distrib,eq_comm,nsmul_eq_mul]
  simp only [he,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul]
  have hnR : (1:ℝ)<n := by exact_mod_cast (show 1<n by omega)
  field_simp [show (n:ℝ)≠0 by linarith,show (n:ℝ)-1≠0 by linarith]
  <;> ring

theorem pairAverage_integral {n : ℕ} (hn : 2≤n) {f : ℝ × ℝ → ℝ}
    (hf : Measurable f) (hi : Integrable f (ν.prod ν)) :
    (∫ y, pairAverage f y ∂(μ n))=∫ x,f x ∂(ν.prod ν) := by
  have hI (i j : Fin n) : Integrable (fun y : Fin n → ℝ ↦ if i=j then 0 else f (y i,y j)) (μ n) := by
    split_ifs with h
    · exact integrable_const _
    · exact (pair_map h).integrable_comp_of_integrable hi
  unfold pairAverage
  rw [integral_div,integral_finsetSum _ (fun i _ ↦ integrable_finsetSum _ (fun j _ ↦ hI i j))]
  have he (i : Fin n) :
      (∫ y, (∑ j : Fin n,if i=j then 0 else f (y i,y j)) ∂(μ n))=
        ∑ j : Fin n,if i=j then 0 else ∫ x,f x ∂(ν.prod ν) := by
    rw [integral_finsetSum _ (fun j _ ↦ hI i j)]
    apply Finset.sum_congr rfl
    intro j _
    split_ifs with h
    · simp
    · change (∫ y, f ((fun y : Fin n → ℝ ↦ (y i,y j)) y) ∂(μ n))=_
      rw [← (pair_map (ν:=ν) h).map_eq,integral_map (pair_map (ν:=ν) h).measurable.aemeasurable hf.aestronglyMeasurable]
  simp_rw [he]
  exact pairAverage_const hn _ (fun _ ↦ 0)

theorem pairAverage_nonneg {n : ℕ} (hn : 2≤n) {f : ℝ × ℝ → ℝ}
    (hf : ∀ x,0≤f x) (y : Fin n → ℝ) : 0≤pairAverage f y := by
  unfold pairAverage
  apply div_nonneg
  · apply Finset.sum_nonneg
    intro i _
    apply Finset.sum_nonneg
    intro j _
    split_ifs <;> simp [hf]
  · have hnR : (1:ℝ)<n := by exact_mod_cast (show 1<n by omega)
    positivity

theorem pairAverage_mono {n : ℕ} (hn : 2≤n) {f g : ℝ × ℝ → ℝ}
    (hfg : ∀ x,f x≤g x) (y : Fin n → ℝ) : pairAverage f y≤pairAverage g y := by
  unfold pairAverage
  apply div_le_div_of_nonneg_right
  · apply Finset.sum_le_sum
    intro i _
    apply Finset.sum_le_sum
    intro j _
    split_ifs <;> simp [hfg]
  · have hnR : (1:ℝ)<n := by exact_mod_cast (show 1<n by omega)
    positivity

theorem pairAverage_add {n : ℕ} (f g : ℝ × ℝ → ℝ) (y : Fin n → ℝ) :
    pairAverage (fun x ↦ f x+g x) y=pairAverage f y+pairAverage g y := by
  unfold pairAverage
  simp_rw [show ∀ i j : Fin n, (if i=j then 0 else f (y i,y j)+g (y i,y j))=
      (if i=j then 0 else f (y i,y j))+(if i=j then 0 else g (y i,y j)) by
        intro i j; split_ifs <;> simp,
    Finset.sum_add_distrib,add_div]

/-- The normalized pair envelope is uniformly integrable across all block
lengths. In particular on an event of small probability its expected
contribution is small, with constants independent of block length. -/
theorem pairAverage_small_event {f : ℝ × ℝ → ℝ} (hf : Measurable f)
    (hi : Integrable f (ν.prod ν)) (hnn : ∀ x,0≤f x) {ε : ℝ} (hε : 0<ε) :
    ∃ δ>0, ∀ {n : ℕ}, 2≤n → ∀ E : Set (Fin n → ℝ), MeasurableSet E →
      (μ n).real E<δ → (∫ y in E,pairAverage f y ∂(μ n))<ε := by
  let g (k : ℕ) (x : ℝ × ℝ) := max 0 (f x-k)
  have hg (k : ℕ) : Measurable (g k) := measurable_const.max (hf.sub_const _)
  have hg0 (k : ℕ) (x : ℝ × ℝ) : 0≤g k x := le_max_left _ _
  have hgle (k : ℕ) (x : ℝ × ℝ) : g k x≤f x :=
    max_le (hnn _) (sub_le_self _ (Nat.cast_nonneg k))
  have hgi (k : ℕ) : Integrable (g k) (ν.prod ν) :=
    hi.mono' (hg k).aestronglyMeasurable
      (ae_of_all _ fun x ↦ by rw [Real.norm_of_nonneg (hg0 k x)]; exact hgle k x)
  have hlim : Tendsto (fun k ↦ ∫ x,g k x ∂(ν.prod ν)) atTop (𝓝 0) := by
    have H := tendsto_integral_filter_of_dominated_convergence f
      (Eventually.of_forall fun k ↦ (hg k).aestronglyMeasurable)
      (Eventually.of_forall fun k ↦ ae_of_all _ fun x ↦ by
        rw [Real.norm_of_nonneg (hg0 k x)]; exact hgle k x) hi
      (ae_of_all _ fun x ↦ show Tendsto (fun k ↦ g k x) atTop (𝓝 0) from by
        apply tendsto_const_nhds.congr'
        filter_upwards [(tendsto_natCast_atTop_atTop (R:=ℝ)).eventually_ge_atTop (f x)] with k hk
        exact (max_eq_left (sub_nonpos.mpr hk)).symm)
    simpa using H
  obtain ⟨k,hk⟩ := (hlim.eventually_lt_const (show 0<ε/2 by positivity)).exists
  let C : ℝ := k+1
  have hC : 0<C := by unfold C; positivity
  refine ⟨ε/(2*C),by positivity,?_⟩
  intro n hn E hE hδ
  have hpoint (x : ℝ × ℝ) : f x≤C+g k x := by
    have h := le_max_right 0 (f x-(k:ℝ))
    dsimp [g,C] at *
    linarith
  have hfbound (y : Fin n → ℝ) : pairAverage f y≤C+pairAverage (g k) y := by
    have h := pairAverage_mono hn hpoint y
    rwa [pairAverage_add,pairAverage_const hn] at h
  calc
    (∫ y in E,pairAverage f y ∂(μ n)) ≤
        ∫ y in E, C+pairAverage (g k) y ∂(μ n) :=
      integral_mono (pairAverage_integrable hf hi).integrableOn
        ((integrable_const C).add (pairAverage_integrable (hg k) (hgi k))).integrableOn hfbound
    _ = C*(μ n).real E+∫ y in E,pairAverage (g k) y ∂(μ n) := by
      rw [integral_add (integrable_const _) (pairAverage_integrable (hg k) (hgi k)).integrableOn,
        setIntegral_const,smul_eq_mul,mul_comm ((μ n).real E)]
    _ ≤ C*(μ n).real E+∫ y,pairAverage (g k) y ∂(μ n) := by
      apply add_le_add_right
      exact setIntegral_le_integral (pairAverage_integrable (hg k) (hgi k))
        (ae_of_all _ (pairAverage_nonneg hn (hg0 k)))
    _ < ε := by
      rw [pairAverage_integral hn (hg k) (hgi k)]
      have hδ' := (lt_div_iff₀ (show 0<2*C by positivity)).mp hδ
      nlinarith

/-- Given a pointwise limiting trace that tends to minus infinity per observation,
clipping it below the target and above the universal pair envelope produces
an integrable floor with strict expected separation. The upper clipping is
legitimate when the full finite likelihoods already obey that envelope. -/
theorem expected_trace_floor {f : ℝ × ℝ → ℝ} (hf : Measurable f)
    (hi : Integrable f (ν.prod ν)) (hnn : ∀ x,0≤f x)
    (trace : (n : ℕ) → (Fin n → ℝ) → ℝ)
    (hm : ∀ n, Measurable (trace n)) (T : ℝ)
    (hbad : Tendsto (fun n ↦ (μ n).real {y | T-2<trace n y}) atTop (𝓝 0)) :
    ∃ n≥2, ∃ floor : (Fin n → ℝ) → ℝ, Measurable floor ∧ Integrable floor (μ n) ∧
      (∀ y, min (trace n y) (pairAverage f y)≤floor y) ∧
      (∫ y,floor y ∂(μ n))<T := by
  let E (n : ℕ) : Set (Fin n → ℝ) := {y | T-2<trace n y}
  have hE (n : ℕ) : MeasurableSet (E n) := measurableSet_lt measurable_const (hm n)
  obtain ⟨δ,hδ,hsmall⟩ := pairAverage_small_event hf hi hnn (show (0:ℝ)<1/2 by norm_num)
  let C := |T-2|+1
  have hC : 0<C := by dsimp [C]; positivity
  obtain ⟨n,hn,hN⟩ : ∃ n≥2, (μ n).real (E n)<min δ (1/(2*C)) := by
    have hpos : 0<min δ (1/(2*C)) := lt_min hδ (by positivity)
    exact ((eventually_ge_atTop 2).and (hbad.eventually_lt_const hpos)).exists
  let upper := pairAverage (n:=n) f
  let floor (y : Fin n → ℝ) := max (T-2) (min (trace n y) (upper y))
  have hu := pairAverage_integrable (n:=n) hf hi
  have hum := pairAverage_measurable (n:=n) hf
  have hfm : Measurable floor := measurable_const.max ((hm n).min hum)
  have hfi : Integrable floor (μ n) := by
    apply ((integrable_const |T-2|).add hu).mono' hfm.aestronglyMeasurable
    exact ae_of_all _ fun y ↦ by
      have hup := pairAverage_nonneg hn hnn y
      rw [Real.norm_eq_abs,abs_le]
      dsimp [floor]
      constructor
      · linarith [le_max_left (T-2) (min (trace n y) (upper y)),neg_abs_le (T-2)]
      · exact max_le (by linarith [le_abs_self (T-2)]) (by linarith [min_le_right (trace n y) (upper y),abs_nonneg (T-2)])
  refine ⟨n,hn,floor,hfm,hfi,fun y ↦ le_max_right _ _,?_⟩
  have hpoint (y : Fin n → ℝ) : floor y≤T-2+(E n).indicator (fun y ↦ C+upper y) y := by
    by_cases h : y∈E n
    · rw [indicator_of_mem h]
      have hu0 := pairAverage_nonneg hn hnn y
      dsimp [floor,C]
      exact max_le (by linarith [abs_nonneg (T-2)]) (by
        linarith [min_le_right (trace n y) (upper y),neg_abs_le (T-2)])
    · rw [indicator_of_notMem h,add_zero]
      have h' : trace n y≤T-2 := le_of_not_gt h
      exact max_le le_rfl ((min_le_left _ _).trans h')
  have hI : Integrable ((E n).indicator (fun y ↦ C+upper y)) (μ n) :=
    ((integrable_const C).add hu).indicator (hE n)
  calc
    (∫ y,floor y ∂(μ n)) ≤ ∫ y,T-2+(E n).indicator (fun y ↦ C+upper y) y ∂(μ n) :=
      integral_mono hfi ((integrable_const _).add hI) hpoint
    _ = T-2+C*(μ n).real (E n)+(∫ y in E n,upper y ∂(μ n)) := by
      rw [integral_add (integrable_const _) hI,integral_const,show (μ n).real univ=1 by simp [Measure.real],one_smul,
        integral_indicator (hE n),integral_add (integrable_const _) hu.integrableOn,
        setIntegral_const,smul_eq_mul,mul_comm ((μ n).real (E n))]
      ring
    _ < T := by
      have h₁ := hsmall hn (E n) (hE n) (hN.trans_le (min_le_left _ _))
      have h₂ := (lt_div_iff₀ (show 0<2*C by positivity)).mp (hN.trans_le (min_le_right _ _))
      nlinarith

end Asymptotics.WeibullClan
end
