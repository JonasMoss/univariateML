module

public import Asymptotics.Basic.Limit
public import Asymptotics.Lattice.Cells
public import Asymptotics.Lattice.ExactInterval
public import Asymptotics.Confine.Basic
import all Asymptotics.Lattice.Atom
import Mathlib.Analysis.SpecialFunctions.Log.Basic
import Mathlib.Algebra.Order.BigOperators.Group.Finset

set_option linter.style.header false

public section

open Set Finset Real Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal unitInterval
namespace Asymptotics.FiniteSupportCompetitiveRate

/-- If a normalized count law beats a positive finite-support truth on
the empirical log criterion, its cellwise square-root discrepancy is
controlled by the empirical Pearson discrepancy, even when the competitor
leaks mass outside the truth support. -/
theorem squareRoot_bound {ι : Type*} (F : Finset ι) (p q f : ι→ℝ)
    (hp : ∀ i∈F, 0<p i) (hq : ∀ i∈F, 0<q i)
    (hf : ∀ i∈F, 0≤f i) (hp1 : ∑ i∈F,p i=1)
    (hq1 : ∑ i∈F,q i≤1)
    (hfit : 0≤∑ i∈F,f i*log (q i/p i)) :
    ∑ i∈F,(sqrt (q i)-sqrt (p i))^2 ≤
      4*(∑ i∈F,(f i-p i)^2/p i) := by
  let a (i : ι) := sqrt (q i)-sqrt (p i)
  let b (i : ι) := (f i-p i)/sqrt (p i)
  have hlog (i : ι) (hi : i∈F) :
      f i*log (q i/p i) ≤ 2*f i*a i/sqrt (p i) := by
    have h := log_le_sub_one_of_pos (show 0<sqrt (q i)/sqrt (p i) by positivity [hp i hi,hq i hi])
    have he : log (q i/p i)=2*log (sqrt (q i)/sqrt (p i)) := by
      rw [show (2:ℝ)=((2:ℕ):ℝ) by norm_num,← log_pow,div_pow,sq_sqrt (hq i hi).le,sq_sqrt (hp i hi).le]
    rw [he]
    have hh := mul_le_mul_of_nonneg_left h (show 0≤2*f i by positivity [hf i hi])
    unfold a
    have hs : sqrt (p i)≠0 := (sqrt_pos.mpr (hp i hi)).ne'
    rw [show 2*f i*(sqrt (q i)-sqrt (p i))/sqrt (p i)=
        2*f i*(sqrt (q i)/sqrt (p i)-1) by field_simp]
    nlinarith
  have hsum := sum_le_sum hlog
  have hzero : 0≤∑ i∈F,2*f i*a i/sqrt (p i) := hfit.trans hsum
  have he (i : ι) (hi : i∈F) :
      2*f i*a i/sqrt (p i)= q i-p i-(a i)^2+2*b i*a i := by
    have hs : sqrt (p i)≠0 := (sqrt_pos.mpr (hp i hi)).ne'
    unfold a b
    field_simp [hs]
    linear_combination sqrt (p i)*(sq_sqrt (hq i hi).le) +
      (sqrt (p i)-2*sqrt (q i))*(sq_sqrt (hp i hi).le)
  have hbound (i : ι) : 2*b i*a i ≤ (a i)^2/2+2*(b i)^2 := by
    nlinarith [sq_nonneg (a i-2*b i)]
  have hh := sum_le_sum (fun i (_ : i∈F) ↦ hbound i)
  have hz : (∑ i∈F,2*f i*a i/sqrt (p i))=
      (∑ i∈F,q i)-(∑ i∈F,p i)-(∑ i∈F,(a i)^2)+∑ i∈F,2*b i*a i := by
    rw [← sum_sub_distrib,← sum_sub_distrib,← sum_add_distrib]
    exact sum_congr rfl he
  rw [hz,hp1] at hzero
  rw [sum_add_distrib,← sum_div,← mul_sum] at hh
  have hh' : (∑ i∈F,(b i)^2) = ∑ i∈F,(f i-p i)^2/p i := by
    apply sum_congr rfl
    intro i hi
    rw [show (b i)^2=((f i-p i)/sqrt (p i))^2 from rfl,
      div_pow,sq_sqrt (hp i hi).le]
  rw [hh'] at hh
  linarith

/-- Root-n boundedness of all empirical cell frequencies follows jointly
from the individual finite-variance CLTs (no independence between cells
is needed). -/
theorem empirical_cell_tight {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {ν : Measure ℕ} [IsProbabilityMeasure ν]
    (s : IIDSample P ν) (k : ℕ) :
    BoundedInProbability P (rootNError (empiricalMean s (fun x ↦ if x=k then (1:ℝ) else 0))
      (ν.real {k})) := by
  let f : ℕ→ℝ := fun x ↦ if x=k then 1 else 0
  let X : ℕ→Ω→ℝ := fun i w ↦ f (s.obs i w)
  have hf : Measurable f := Measurable.of_discrete
  have hLp : MemLp f 2 ν := by
    apply (memLp_const (1:ℝ)).mono' hf.aestronglyMeasurable
    exact ae_of_all _ fun x ↦ by by_cases h:x=k <;> simp [f,h]
  have hm : (∫ x,f x ∂ν)=ν.real {k} := by
    have he : f=({k}:Set ℕ).indicator (fun _ ↦ (1:ℝ)) := by
      funext x
      simp [f,Set.indicator]
    rw [he,integral_indicator (measurableSet_singleton _)]
    simp [measureReal_def]
  have hm' : (∫ w,X 0 w ∂P)=ν.real {k} :=
    ((s.law 0).integral_comp hLp.aestronglyMeasurable).trans hm
  have hG : HasLaw (id:ℝ→ℝ) (gaussianReal 0 Var[X 0;P].toNNReal)
      (gaussianReal 0 Var[X 0;P].toNNReal) := ⟨measurable_id.aemeasurable,Measure.map_id⟩
  have hc := tendstoInDistribution_inv_sqrt_mul_sum_sub hG ((s.law 0).memLp_comp hLp)
    (s.independent.comp (fun _ ↦ f) (fun _ ↦ hf))
    (fun i ↦ (s.identDistrib i 0).comp hf)
  change TendstoInDistribution
    (fun (n : ℕ) w ↦ (sqrt n)⁻¹ * (∑ i ∈ Finset.range n, X i w -
      (n:ℝ)*(∫ w,X 0 w ∂P))) atTop id (fun _ ↦ P) _ at hc
  rw [hm'] at hc
  apply boundedInProbability_of_limit (Z:=id) (Q:=gaussianReal 0 Var[X 0;P].toNNReal)
  refine hc.congr (fun n ↦ ae_of_all P fun w ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  by_cases hn : n=0
  · simp [hn,rootNError]
  · have hn' : (0:ℝ)<n := Nat.cast_pos.mpr (Nat.pos_of_ne_zero hn)
    have hs := sqrt_pos.mpr hn'
    have hsq := sq_sqrt hn'.le
    simp only [rootNError,empiricalMean,smul_eq_mul,f,X]
    field_simp
    rw [hsq]

theorem finite_tight {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (F : Finset ℕ) (X : ℕ→ℕ→Ω→ℝ)
    (hX : ∀ k∈F, BoundedInProbability P (X k)) {η : ℝ≥0∞} (hη : 0<η) :
    ∃ R≥(0:ℝ), ∀ᶠ n in atTop, P {w | ∃ k∈F, R< |X k n w|}<η := by
  classical
  induction F using Finset.induction_on generalizing η with
  | empty => exact ⟨0,le_rfl,Eventually.of_forall fun n ↦ by simp [hη]⟩
  | @insert k F hk ih =>
    have hh : 0<η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by norm_num⟩
    obtain ⟨R,hR,hR'⟩ := hX k (Finset.mem_insert_self _ _) (η/2) hh
    obtain ⟨S,hS,hS'⟩ := ih (fun i hi ↦ hX i (Finset.mem_insert_of_mem hi)) hh
    refine ⟨max R S,hR.trans (le_max_left _ _),?_⟩
    filter_upwards [hR',hS'] with n hnR hnS
    have hsub : {w | ∃ i∈insert k F, max R S< |X i n w|} ⊆
        {w | R<‖X k n w‖} ∪ {w | ∃ i∈F, S< |X i n w|} := by
      rintro w ⟨i,hi,hw⟩
      rcases Finset.mem_insert.mp hi with rfl|hi
      · exact Or.inl (by change R<‖X i n w‖; rw [Real.norm_eq_abs]; exact (le_max_left _ _).trans_lt hw)
      · exact Or.inr ⟨i,hi,(le_max_right _ _).trans_lt hw⟩
    calc
      _ ≤ P ({w | R<‖X k n w‖} ∪ {w | ∃ i∈F, S< |X i n w|}) := measure_mono hsub
      _ ≤ P {w | R<‖X k n w‖}+P {w | ∃ i∈F, S< |X i n w|} := measure_union_le _ _
      _ < η/2+η/2 := ENNReal.add_lt_add hnR hnS
      _ = η := ENNReal.add_halves η

/-- The deterministic bound plus finite-cell CLTs gives an actual
root-n cell-mass rate, on any competitive event tending to probability one.
This does not assume differentiability or injectivity of the fitted chart. -/
theorem cell_tight_of_competitive {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {ν : Measure ℕ} [IsProbabilityMeasure ν]
    (s : IIDSample P ν) (F : Finset ℕ)
    (hp : ∀ i∈F,0<ν.real {i}) (hp1 : ∑ i∈F,ν.real {i}=1)
    (fit : ℕ→Ω→ProbabilityMeasure ℕ)
    (hfit : Tendsto (fun n ↦ P {w | ¬ ((∀ i∈F,0<(fit n w:Measure ℕ).real {i}) ∧
      0≤∑ i∈F,empiricalMean s (fun x ↦ if x=i then (1:ℝ) else 0) n w *
        log ((fit n w:Measure ℕ).real {i}/ν.real {i}))}) atTop (𝓝 0))
    {k : ℕ} (hk : k∈F) :
    BoundedInProbability P (rootNError (fun n w ↦ (fit n w:Measure ℕ).real {k}) (ν.real {k})) := by
  let p (i : ℕ) := ν.real {i}
  let f (i n : ℕ) (w : Ω) := empiricalMean s (fun x ↦ if x=i then (1:ℝ) else 0) n w
  let X (i : ℕ) := rootNError (f i) (p i)
  intro η hη
  have hh : 0<η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by norm_num⟩
  obtain ⟨R,hR,hR'⟩ := finite_tight F X (fun i _ ↦ empirical_cell_tight s i) hh
  let C := ∑ i∈F, 1/p i
  have hC : 0≤C := Finset.sum_nonneg fun i hi ↦ one_div_nonneg.mpr (hp i hi).le
  refine ⟨4*R*sqrt C,by positivity,?_⟩
  filter_upwards [hR',hfit.eventually (Iio_mem_nhds hh),eventually_gt_atTop (0:ℕ)] with n hnR hnfit hn
  let B := {w | ¬ ((∀ i∈F,0<(fit n w:Measure ℕ).real {i}) ∧
      0≤∑ i∈F,f i n w * log ((fit n w:Measure ℕ).real {i}/p i))}
  have hB : P B<η/2 := hnfit
  have hs : {w | 4*R*sqrt C<‖rootNError (fun n w ↦ (fit n w:Measure ℕ).real {k}) (p k) n w‖}
      ⊆ {w | ∃ i∈F,R< |X i n w|} ∪ B := by
    intro w hw
    by_contra h
    simp only [Set.mem_union,mem_ofPred_eq,B,not_or,not_exists,not_not] at h
    have hf := h.2
    let q (i : ℕ) := (fit n w:Measure ℕ).real {i}
    have hq1 : ∑ i∈F,q i≤1 := by
      unfold q; rw [sum_measureReal_singleton]
      exact measureReal_le_one
    have hfn (i : ℕ) : 0≤f i n w := by
      unfold f empiricalMean
      apply mul_nonneg (inv_nonneg.mpr (by positivity))
      exact Finset.sum_nonneg fun j _ ↦ by dsimp; split <;> norm_num
    have hb := squareRoot_bound F p q (fun i ↦ f i n w) hp hf.1 (fun i _ ↦ hfn i) hp1 hq1 hf.2
    have hn' : 0<(n:ℝ) := by exact_mod_cast hn
    have hb' := mul_le_mul_of_nonneg_left hb hn'.le
    have hfbound (i : ℕ) (hi : i∈F) : (n:ℝ)*(f i n w-p i)^2≤R^2 := by
      have he := pow_le_pow_left₀ (abs_nonneg _) (le_of_not_gt (fun hh ↦ h.1 i ⟨hi,hh⟩)) 2
      rw [sq_abs] at he
      unfold X rootNError at he
      rw [smul_eq_mul,mul_pow,sq_sqrt hn'.le] at he
      exact he
    have hbcell : (sqrt (q k)-sqrt (p k))^2≤∑ i∈F,(sqrt (q i)-sqrt (p i))^2 :=
      Finset.single_le_sum (f:=fun i ↦ (sqrt (q i)-sqrt (p i))^2) (fun i _ ↦ sq_nonneg _) hk
    have hsum : (n:ℝ)*(∑ i∈F,(f i n w-p i)^2/p i)≤R^2*C := by
      rw [Finset.mul_sum,show R^2*C=∑ i∈F,R^2*(1/p i) from Finset.mul_sum _ _ _]
      apply Finset.sum_le_sum
      intro i hi
      rw [← mul_div_assoc,mul_one_div]
      exact div_le_div_of_nonneg_right (hfbound i hi) (hp i hi).le
    have hsq : (n:ℝ)*(sqrt (q k)-sqrt (p k))^2≤4*R^2*C := by
      have := mul_le_mul_of_nonneg_left hbcell hn'.le
      nlinarith only [this,hb',hsum]
    have hp0 := (hp k hk).le
    have hq0 := (hf.1 k hk).le
    have hp2 : p k≤1 := measureReal_le_one
    have hq2 : q k≤1 := measureReal_le_one
    have hs2 : 0≤sqrt (q k)+sqrt (p k) := by positivity
    have hs3 : sqrt (q k)+sqrt (p k)≤2 := by
      have a := sqrt_le_sqrt hp2
      have b := sqrt_le_sqrt hq2
      rw [sqrt_one] at a b
      linarith
    have h4 : (q k-p k)^2≤4*(sqrt (q k)-sqrt (p k))^2 := by
      have he : (q k-p k)^2=(sqrt (q k)-sqrt (p k))^2*(sqrt (q k)+sqrt (p k))^2 := by
        calc
          _ = ((sqrt (q k))^2-(sqrt (p k))^2)^2 := by rw [sq_sqrt (show 0≤q k from hq0),sq_sqrt (show 0≤p k from hp0)]
          _ = _ := by ring
      rw [he]
      have hh := pow_le_pow_left₀ hs2 hs3 2
      nlinarith [mul_le_mul_of_nonneg_left hh (sq_nonneg (sqrt (q k)-sqrt (p k)))]
    have hfinal := mul_le_mul_of_nonneg_left h4 hn'.le
    change 4*R*sqrt C < |sqrt (n:ℝ)*(q k-p k)| at hw
    have hcontra := pow_lt_pow_left₀ hw (by positivity : 0≤4*R*sqrt C) (by decide : 2≠0)
    simp only [sq_abs,mul_pow,sq_sqrt hn'.le,sq_sqrt hC] at hcontra
    nlinarith only [hcontra,hfinal,hsq]
  calc
    _ ≤ P ({w | ∃ i∈F,R< |X i n w|} ∪ B) := measure_mono hs
    _ ≤ P {w | ∃ i∈F,R< |X i n w|}+P B := measure_union_le _ _
    _ < η/2+η/2 := ENNReal.add_lt_add hnR hB
    _ = η := ENNReal.add_halves η

/-- For finite-support truth, maximum product likelihood supplies the
competitive event unconditionally, provided the fit domain contains
the true law (e.g. the binomial face of a hypergeometric closure). -/
theorem mle_cell_tight {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {ν : Measure ℕ} [IsProbabilityMeasure ν]
    (s : IIDSample P ν) (F : Finset ℕ)
    (hp : ∀ i∈F,0<ν.real {i}) (hp1 : ∑ i∈F,ν.real {i}=1)
    (D : Set (ProbabilityMeasure ℕ)) (ht : (⟨ν,inferInstance⟩ : ProbabilityMeasure ℕ)∈D)
    (fit : ℕ→Ω→ProbabilityMeasure ℕ)
    (hm : Tendsto (fun n ↦ P {w | ¬ IsMaxOn
      (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w)) D (fit n w)}) atTop (𝓝 0))
    {k : ℕ} (hk : k∈F) :
    BoundedInProbability P (rootNError (fun n w ↦ (fit n w:Measure ℕ).real {k}) (ν.real {k})) := by
  have htF : ν (F:Set ℕ)=1 := by
    rw [sum_measureReal_singleton (μ:=ν)] at hp1
    have h := congrArg ENNReal.ofReal hp1
    simpa [measureReal_def,ENNReal.ofReal_toReal (measure_ne_top _ _)] using h
  have hs : ∀ᵐ w ∂P, ∀ i : ℕ, s.obs i w∈F := by
    apply ae_all_iff.mpr
    intro i
    apply ((s.law i).ae_iff (show Measurable (fun x : ℕ ↦ x∈F) from Measurable.of_discrete)).mpr
    rw [ae_iff]
    change ν (F:Set ℕ)ᶜ=0
    rw [measure_compl (F.finite_toSet.measurableSet) (measure_ne_top _ _),htF,measure_univ,tsub_self]
  let G (n : ℕ) : Set Ω := {w | (∀ i : Fin n, s.obs i w∈F) ∧
    (∀ k∈F,∃ i : Fin n, s.obs i w=k)}
  have hG : ∀ n, NullMeasurableSet (G n) P := by
    intro n
    let X : Ω → (Fin n → ℕ) := fun w i ↦ s.obs i w
    have hx : AEMeasurable X P := aemeasurable_pi_iff.mpr fun i ↦ (s.law i).aemeasurable
    let S : Set (Fin n → ℕ) := {x | (∀ i, x i∈F) ∧ (∀ k∈F,∃ i, x i=k)}
    exact hx.nullMeasurableSet_preimage (Set.to_countable S).measurableSet
  have hev : ∀ᵐ w ∂P, ∀ᶠ n in atTop, w∈G n := by
    filter_upwards [hs,Lattice.eventually_full_occupancy s F hp] with w hw ho
    filter_upwards [ho] with n hn
    exact ⟨fun i ↦ hw i,fun k hk ↦ by obtain ⟨i,hi,he⟩:=hn k hk; exact ⟨⟨i,Finset.mem_range.mp hi⟩,he⟩⟩
  have hg := nullEvent_failure hG hev
  apply cell_tight_of_competitive s F hp hp1 fit _ hk
  let B (n : ℕ) : Set Ω := {w | ¬ IsMaxOn
      (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w)) D (fit n w)}
  have hbad : Tendsto (fun n ↦ P (G n)ᶜ+P (B n)) atTop (𝓝 0) := by
    simpa [B] using hg.add hm
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hbad
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  apply le_trans (measure_mono (t:=(G n)ᶜ∪B n) ?_) (measure_union_le _ _)
  intro w hw
  by_contra h
  simp only [Set.mem_union,mem_compl_iff, B, mem_ofPred_eq,not_or,not_not] at h
  have htpos : 0<Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w) (⟨ν,inferInstance⟩ : ProbabilityMeasure ℕ) := by
    unfold Lattice.massLikelihood
    exact Finset.prod_pos fun i _ ↦ hp _ (h.1.1 i)
  have hmax := h.2 ht
  have hq (i : ℕ) (hi : i∈F) : 0<(fit n w:Measure ℕ).real {i} := by
    by_contra! hh
    have hz := le_antisymm hh measureReal_nonneg
    exact (not_lt_of_ge hmax) (Lattice.missing_atom_excluded _ _ _ htpos i (h.1.2 i hi) hz)
  apply hw
  refine ⟨hq,?_⟩
  let g (k : ℕ) := log ((fit n w:Measure ℕ).real {k}/ν.real {k})
  have hl := log_le_log htpos hmax
  unfold Lattice.massLikelihood at hl
  change log (∏ i : Fin n, ν.real {s.obs i w}) ≤
    log (∏ i : Fin n,(fit n w:Measure ℕ).real {s.obs i w}) at hl
  rw [log_prod (fun i _ ↦ (hp _ (h.1.1 i)).ne'),log_prod (fun i _ ↦ (hq _ (h.1.1 i)).ne')] at hl
  have hsum : 0≤∑ i : Fin n, g (s.obs i w) := by
    have hh := sub_nonneg.mpr hl
    rw [← Finset.sum_sub_distrib] at hh
    have he : (∑ i : Fin n,g (s.obs i w)) =
        ∑ i : Fin n, (log ((fit n w:Measure ℕ).real {s.obs i w}) - log (ν.real {s.obs i w})) := by
      apply Finset.sum_congr rfl
      intro i _
      exact log_div (hq _ (h.1.1 i)).ne' (hp _ (h.1.1 i)).ne'
    rw [he]
    exact hh
  have he : (∑ i∈F,empiricalMean s (fun x ↦ if x=i then (1:ℝ) else 0) n w*g i)=
      (n:ℝ)⁻¹*(∑ j : Fin n,g (s.obs j w)) := by
    simp only [empiricalMean,smul_eq_mul,mul_assoc,← Finset.mul_sum]
    congr 1
    simp_rw [Finset.sum_mul]
    rw [Finset.sum_comm]
    rw [Fin.sum_univ_eq_sum_range (fun j : ℕ ↦ g (s.obs j w)) n]
    apply Finset.sum_congr rfl
    intro j hj
    have hjF := h.1.1 ⟨j,Finset.mem_range.mp hj⟩
    simp only [ite_mul,one_mul,zero_mul]
    rw [Finset.sum_eq_single (s.obs j w)]
    · simp
    · intro i hi hne; simp [Ne.symm hne]
    · intro hnot; exact (hnot hjF).elim
  change 0≤∑ i∈F,empiricalMean s (fun x ↦ if x=i then (1:ℝ) else 0) n w*g i
  rw [he]
  exact mul_nonneg (inv_nonneg.mpr (Nat.cast_nonneg _))
    hsum

/-- Binomial-face cell-mass rate. Applies to all hypergeometric fitted
closures containing the stated binomial truth, independent of which
finite margin is held. -/
theorem binomial_cell_tight {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (d : ℕ) (p : I) (hp : (p:ℝ)∈Set.Ioo 0 1)
    (s : IIDSample P (binomial d p)) (D : Set (ProbabilityMeasure ℕ))
    (ht : (⟨binomial d p,inferInstance⟩:ProbabilityMeasure ℕ)∈D)
    (fit : ℕ→Ω→ProbabilityMeasure ℕ)
    (hm : Tendsto (fun n ↦ P {w | ¬ IsMaxOn
      (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w)) D (fit n w)}) atTop (𝓝 0))
    {k : ℕ} (hk : k≤d) :
    BoundedInProbability P (rootNError (fun n w ↦ (fit n w:Measure ℕ).real {k})
      ((binomial d p).real {k})) := by
  apply mle_cell_tight s (Finset.Iic d) _ _ D ht fit hm (Finset.mem_Iic.mpr hk)
  · intro k hk
    rw [binomial_real_singleton]
    exact mul_pos (mul_pos (by exact_mod_cast Nat.choose_pos (Finset.mem_Iic.mp hk))
      (pow_pos hp.1 _)) (pow_pos (sub_pos.mpr hp.2) _)
  · rw [sum_measureReal_singleton]
    simpa using Lattice.binomial_support_real d p

end Asymptotics.FiniteSupportCompetitiveRate
end
