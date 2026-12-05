module
public import Asymptotics.Families.GedUniformExperiment
import Mathlib.MeasureTheory.Integral.DominatedConvergence
import Mathlib.Probability.Independence.Integration
set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.Twopiece2UniformJoint
open GedUniformExperiment (integral_scale_reverse binomial_limit uniform_integral)
open Threshold (uniformLaw)
variable {k : ℕ}
noncomputable def cost (n : ℕ) (τ l : Fin k → ℝ) (r : ℝ) := ∑ j, l j * r ^ ((n:ℝ)/τ j)
noncomputable def limitCost (τ l : Fin k → ℝ) (u : ℝ) := ∑ j, l j * exp (-u/τ j)
noncomputable def edgeExponent (τ l : Fin k → ℝ) := ∫ u in Ioi (0:ℝ), 1-exp (-limitCost τ l u)
noncomputable def edgeLoss (n : ℕ) (τ l : Fin k → ℝ) (u : ℝ) :=
  (Ioo (0:ℝ) (n:ℝ)).indicator (fun u ↦ 1-exp (-cost n τ l (1-u/n))) u

theorem cost_measurable (n : ℕ) (τ l : Fin k → ℝ) : Measurable (cost n τ l) := by
  unfold cost
  exact Finset.measurable_sum _ (fun j _ ↦ by fun_prop)

theorem edgeLoss_measurable (n : ℕ) (τ l : Fin k → ℝ) : Measurable (edgeLoss n τ l) := by
  unfold edgeLoss
  exact (measurable_const.sub (Real.measurable_exp.comp ((cost_measurable n τ l).comp
    (by fun_prop)).neg)).indicator measurableSet_Ioo

theorem edgeLoss_bound {n : ℕ} {τ l : Fin k → ℝ} {u : ℝ}
    (hτ : ∀ j, 0<τ j) (hl : ∀ j, 0≤l j) (hu : 0<u) :
    ‖edgeLoss n τ l u‖≤limitCost τ l u := by
  have hlim : 0≤limitCost τ l u := Finset.sum_nonneg (fun j _ ↦ mul_nonneg (hl j) (exp_pos _).le)
  by_cases h : u<(n:ℝ)
  · have hn : 0<(n:ℝ) := hu.trans h
    have hb : 0<1-u/n := by linarith [(div_lt_one hn).2 h]
    have hp (j : Fin k) : (1-u/n)^((n:ℝ)/τ j)≤exp (-u/τ j) := by
      rw [rpow_def_of_pos hb]
      apply exp_le_exp.mpr
      calc
        _ ≤ (1-u/n-1)*((n:ℝ)/τ j) := mul_le_mul_of_nonneg_right (log_le_sub_one_of_pos hb) (div_nonneg hn.le (hτ j).le)
        _ = _ := by field_simp [hn.ne', (hτ j).ne']; ring
    have hc : 0≤cost n τ l (1-u/n) := Finset.sum_nonneg (fun j _ ↦ mul_nonneg (hl j) (rpow_nonneg hb.le _))
    have hle : cost n τ l (1-u/n)≤limitCost τ l u :=
      Finset.sum_le_sum (fun j _ ↦ mul_le_mul_of_nonneg_left (hp j) (hl j))
    rw [edgeLoss,indicator_of_mem (show u∈Ioo (0:ℝ) (n:ℝ) from ⟨hu,h⟩),
      Real.norm_of_nonneg (sub_nonneg.mpr (exp_le_one_iff.mpr (neg_nonpos.mpr hc)))]
    linarith [add_one_le_exp (-cost n τ l (1-u/n))]
  · rw [edgeLoss,indicator_of_notMem (show u∉Ioo (0:ℝ) (n:ℝ) from fun hu ↦ h hu.2),norm_zero]
    exact hlim

theorem edgeLoss_tendsto {τ l : Fin k → ℝ} {u : ℝ} (hτ : ∀ j, 0<τ j) (hu : 0<u) :
    Tendsto (fun n : ℕ ↦ edgeLoss n τ l u) atTop (𝓝 (1-exp (-limitCost τ l u))) := by
  have h (j : Fin k) : Tendsto (fun n : ℕ ↦ l j * (1-u/n)^((n:ℝ)/τ j)) atTop
      (𝓝 (l j * exp (-u/τ j))) := by
    simpa [sub_eq_add_neg,neg_div] using (Asymptotics.Ged.soft_edge_power (-u) (τ j) (hτ j)).const_mul (l j)
  have hs : Tendsto (fun n : ℕ ↦ cost n τ l (1-u/n)) atTop (𝓝 (limitCost τ l u)) :=
    tendsto_finsetSum _ (fun j _ ↦ h j)
  apply (tendsto_const_nhds.sub (continuous_exp.continuousAt.tendsto.comp hs.neg)).congr'
  filter_upwards [eventually_gt_atTop (Nat.ceil u)] with n hn
  have hn' : u<(n:ℝ) := (Nat.le_ceil u).trans_lt (Nat.cast_lt.mpr hn)
  rw [edgeLoss,indicator_of_mem (show u∈Ioo (0:ℝ) (n:ℝ) from ⟨hu,hn'⟩)]
  rfl

theorem edgeExponent_limit {τ l : Fin k → ℝ} (hτ : ∀ j, 0<τ j) (hl : ∀ j, 0≤l j) :
    Tendsto (fun n : ℕ ↦ ∫ u in Ioi (0:ℝ),edgeLoss n τ l u) atTop (𝓝 (edgeExponent τ l)) := by
  unfold edgeExponent
  apply tendsto_integral_filter_of_dominated_convergence (limitCost τ l)
  · exact Eventually.of_forall fun n ↦ (edgeLoss_measurable n τ l).aestronglyMeasurable
  · exact Eventually.of_forall fun n ↦ by
      filter_upwards [ae_restrict_mem measurableSet_Ioi] with u hu
      exact edgeLoss_bound hτ hl hu
  · unfold limitCost
    apply integrable_finsetSum
    intro j hj
    have hi : IntegrableOn (fun u : ℝ ↦ exp (-(1/τ j)*u)) (Ioi 0) :=
      integrableOn_exp_mul_Ioi (by linarith [one_div_pos.mpr (hτ j)]) _
    convert hi.const_mul (l j) using 1
    ext u
    congr 2
    ring
  · filter_upwards [ae_restrict_mem measurableSet_Ioi] with u hu
    exact edgeLoss_tendsto hτ hu

theorem exponent_eq {n : ℕ} (hn : 0<n) (τ l : Fin k → ℝ) :
    (∫ u in Ioi (0:ℝ),edgeLoss n τ l u)=
      (n:ℝ)*(∫ r in Ioo (0:ℝ) 1,1-exp (-cost n τ l r)) := by
  unfold edgeLoss
  rw [integral_indicator measurableSet_Ioo,Measure.restrict_restrict measurableSet_Ioo,
    inter_eq_left.mpr (show Ioo (0:ℝ) (n:ℝ)⊆Ioi 0 from Ioo_subset_Ioi_self)]
  exact integral_scale_reverse (Nat.cast_pos.mpr hn) (fun r ↦ 1-exp (-cost n τ l r))

theorem one_point_exponent_limit {τ l : Fin k → ℝ} (hτ : ∀ j, 0<τ j) (hl : ∀ j, 0≤l j) :
    Tendsto (fun n : ℕ ↦ (n:ℝ)*(∫ r in Ioo (0:ℝ) 1,1-exp (-cost n τ l r)))
      atTop (𝓝 (edgeExponent τ l)) := by
  apply (edgeExponent_limit hτ hl).congr'
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  exact exponent_eq hn τ l


/-- The Laplace transform of the sum of standardized power losses at
shape n/tau under the unit uniform law. -/
theorem unit_laplace {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (sample : IIDSample P (uniformLaw 0 1))
    {τ l : Fin k → ℝ} (hτ : ∀ j, 0<τ j) (hl : ∀ j, 0≤l j) :
    Tendsto (fun n : ℕ ↦ ∫ w,exp (-∑ i : Fin n,cost n τ l (sample.obs i w)) ∂P)
      atTop (𝓝 (exp (-edgeExponent τ l))) := by
  let a (n : ℕ) := (n:ℝ)*(∫ r in Ioo (0:ℝ) 1,1-exp (-cost n τ l r))
  have ha := one_point_exponent_limit hτ hl
  have h := binomial_limit (a:=a) ha
  apply h.congr'
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  let f (x : ℝ) := exp (-cost n τ l x)
  have hf : Measurable f := Real.measurable_exp.comp (cost_measurable n τ l).neg
  have hi (i : Fin n) : AEStronglyMeasurable f (P.map (sample.obs i)) := hf.aestronglyMeasurable
  have hprod := (sample.independent.precomp Fin.val_injective).integral_fun_prod_comp
    (fun i : Fin n ↦ (sample.law i).aemeasurable) (f:=fun _ : Fin n ↦ f) hi
  have he (i : Fin n) : (∫ w,f (sample.obs i w) ∂P)=∫ x,f x ∂uniformLaw 0 1 := by
    calc
      _ = ∫ x,f x ∂P.map (sample.obs i) := (integral_map (sample.law i).aemeasurable hf.aestronglyMeasurable).symm
      _ = _ := by rw [(sample.law i).map_eq]
  simp_rw [he] at hprod
  have hp : (∫ x,f x ∂uniformLaw 0 1)=1-a n/(n:ℝ) := by
    have hI : Integrable f (volume.restrict (Ioo (0:ℝ) 1)) := by
      apply (integrable_const (1:ℝ)).mono' hf.aestronglyMeasurable
      filter_upwards [ae_restrict_mem measurableSet_Ioo] with x hx
      rw [Real.norm_of_nonneg (exp_pos _).le]
      exact exp_le_one_iff.mpr (neg_nonpos.mpr (Finset.sum_nonneg (fun j _ ↦ mul_nonneg (hl j) (rpow_nonneg hx.1.le _))))
    rw [uniform_integral 0 1 zero_lt_one f]
    norm_num only [sub_zero,inv_one,one_mul]
    dsimp [a]
    rw [mul_div_cancel_left₀ _ (Nat.cast_ne_zero.mpr hn.ne')]
    rw [integral_sub (integrable_const _) hI]
    simp [measureReal_def,Real.volume_Ioo]
  simp_rw [hp] at hprod
  simp only [Finset.prod_const,Finset.card_univ,Fintype.card_fin] at hprod
  rw [← hprod]
  congr 1
  funext w
  simp only [f,← exp_sum,Finset.sum_neg_distrib]



noncomputable def markedLoss (m a b : ℝ) (n : ℕ) (τ l r : Fin k → ℝ) (x : ℝ) :=
  if x<m then cost n τ l ((m-x)/a) else cost n τ r ((x-m)/b)

/-- Joint Laplace transform for the two soft-edge losses. The limiting
exponent is additive: the two sides have the corresponding independent
Poisson shot-noise exponents. -/
theorem two_side_laplace {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {m a b : ℝ} {τ l r : Fin k → ℝ} (ha : 0<a) (hb : 0<b)
    (hτ : ∀ j, 0<τ j) (hl : ∀ j, 0≤l j) (hr : ∀ j, 0≤r j)
    (sample : IIDSample P (uniformLaw (m-a) (m+b))) :
    Tendsto (fun n : ℕ ↦ ∫ w,exp (-∑ i : Fin n,
      markedLoss m a b n τ l r (sample.obs i w)) ∂P) atTop
      (𝓝 (exp (-(a/(a+b)*edgeExponent τ l+b/(a+b)*edgeExponent τ r)))) := by
  let E (n : ℕ) (c : Fin k → ℝ) := (n:ℝ)*(∫ x in Ioo (0:ℝ) 1,1-exp (-cost n τ c x))
  let C (n : ℕ) := a/(a+b)*E n l+b/(a+b)*E n r
  have hC : Tendsto C atTop (𝓝 (a/(a+b)*edgeExponent τ l+b/(a+b)*edgeExponent τ r)) :=
    ((one_point_exponent_limit hτ hl).const_mul _).add ((one_point_exponent_limit hτ hr).const_mul _)
  apply (binomial_limit hC).congr'
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  let f (x : ℝ) := exp (-markedLoss m a b n τ l r x)
  have hf : Measurable f := by
    unfold f markedLoss
    exact continuous_exp.measurable.comp ((Measurable.ite (measurableSet_Iio)
      ((cost_measurable n τ l).comp (by fun_prop))
      ((cost_measurable n τ r).comp (by fun_prop))).neg)
  have hi (i : Fin n) : AEStronglyMeasurable f (P.map (sample.obs i)) := hf.aestronglyMeasurable
  have hprod := (sample.independent.precomp Fin.val_injective).integral_fun_prod_comp
    (fun i : Fin n ↦ (sample.law i).aemeasurable) (f:=fun _ : Fin n ↦ f) hi
  have he (i : Fin n) : (∫ w,f (sample.obs i w) ∂P)=∫ x,f x ∂uniformLaw (m-a) (m+b) := by
    calc
      _ = ∫ x,f x ∂P.map (sample.obs i) := (integral_map (sample.law i).aemeasurable hf.aestronglyMeasurable).symm
      _ = _ := by rw [(sample.law i).map_eq]
  simp_rw [he] at hprod
  have hI (c : Fin k → ℝ) (hc : ∀ j, 0≤c j) : IntegrableOn (fun x : ℝ ↦ exp (-cost n τ c x)) (Ioo 0 1) := by
    apply (integrable_const (1:ℝ)).mono' (Real.measurable_exp.comp (cost_measurable n τ c).neg).aestronglyMeasurable
    filter_upwards [ae_restrict_mem measurableSet_Ioo] with x hx
    change ‖exp (-cost n τ c x)‖ ≤ 1
    rw [Real.norm_of_nonneg (exp_pos _).le]
    exact exp_le_one_iff.mpr (neg_nonpos.mpr (Finset.sum_nonneg (fun j _ ↦ mul_nonneg (hc j) (rpow_nonneg hx.1.le _))))
  have hEq (c : Fin k → ℝ) (hc : ∀ j, 0≤c j) : (∫ x in Ioo (0:ℝ) 1,exp (-cost n τ c x))=1-E n c/n := by
    dsimp [E]
    rw [mul_div_cancel_left₀ _ (Nat.cast_ne_zero.mpr hn.ne'),integral_sub (integrable_const _) (hI c hc)]
    simp [measureReal_def,Real.volume_Ioo]
  have hp : (∫ x,f x ∂uniformLaw (m-a) (m+b))=1-C n/n := by
    have heq : f=fun x ↦ if x<m then exp (-cost n τ l ((m-x)/a))
        else exp (-cost n τ r ((x-m)/b)) := by
      funext x
      by_cases hx : x<m <;> simp [f,markedLoss,hx]
    rw [heq,GedUniformExperiment.integral_two_sides ha hb _ _ (hI l hl) (hI r hr),hEq l hl,hEq r hr]
    dsimp [C]
    field_simp [(add_pos ha hb).ne',Nat.cast_ne_zero.mpr hn.ne']
    ring
  simp_rw [hp] at hprod
  simp only [Finset.prod_const,Finset.card_univ,Fintype.card_fin] at hprod
  rw [← hprod]
  congr 1
  funext w
  simp only [f,← exp_sum,Finset.sum_neg_distrib]




/-- Moving marks: joint Laplace exponent on a finite grid of shapes
and endpoint-width displacements. -/
theorem changing_marks_exponent {τ l : Fin k → ℝ} {L : ℕ → Fin k → ℝ}
    (hτ : ∀ j, 0<τ j) (hl : ∀ j, 0≤l j)
    (hL : ∀ n j, 0≤L n j) (hconv : ∀ j, Tendsto (fun n ↦ L n j) atTop (𝓝 (l j))) :
    Tendsto (fun n : ℕ ↦ (n:ℝ)*(∫ r in Ioo (0:ℝ) 1,1-exp (-cost n τ (L n) r)))
      atTop (𝓝 (edgeExponent τ l)) := by
  have hB (j : Fin k) : ∀ᶠ n in atTop, L n j ≤ l j+1 :=
    (hconv j).eventually_le_const (by linarith)
  have hBall : ∀ᶠ n in atTop, ∀ j, L n j≤l j+1 :=
    Filter.eventually_all.mpr hB
  have hd : Tendsto (fun n : ℕ ↦ ∫ u in Ioi (0:ℝ),edgeLoss n τ (L n) u)
      atTop (𝓝 (edgeExponent τ l)) := by
    unfold edgeExponent
    apply tendsto_integral_filter_of_dominated_convergence (limitCost τ (fun j ↦ l j+1))
    · exact Eventually.of_forall fun n ↦ (edgeLoss_measurable n τ (L n)).aestronglyMeasurable
    · filter_upwards [hBall] with n hn
      filter_upwards [ae_restrict_mem measurableSet_Ioi] with u hu
      exact (edgeLoss_bound hτ (hL n) hu).trans
        (Finset.sum_le_sum fun j _ ↦ mul_le_mul_of_nonneg_right (hn j) (exp_pos _).le)
    · unfold limitCost
      apply integrable_finsetSum
      intro j hj
      have hi : IntegrableOn (fun u : ℝ ↦ exp (-(1/τ j)*u)) (Ioi 0) :=
        integrableOn_exp_mul_Ioi (by linarith [one_div_pos.mpr (hτ j)]) _
      convert hi.const_mul (l j+1) using 1
      ext u
      congr 2
      ring
    · filter_upwards [ae_restrict_mem measurableSet_Ioi] with u hu
      have hh (j : Fin k) : Tendsto (fun n : ℕ ↦ L n j * (1-u/n)^((n:ℝ)/τ j))
          atTop (𝓝 (l j*exp (-u/τ j))) := by
        simpa [sub_eq_add_neg,neg_div] using (hconv j).mul
          (Asymptotics.Ged.soft_edge_power (-u) (τ j) (hτ j))
      have hs : Tendsto (fun n : ℕ ↦ cost n τ (L n) (1-u/n)) atTop (𝓝 (limitCost τ l u)) :=
        tendsto_finsetSum _ (fun j _ ↦ hh j)
      apply (tendsto_const_nhds.sub (continuous_exp.continuousAt.tendsto.comp hs.neg)).congr'
      filter_upwards [eventually_gt_atTop (Nat.ceil u)] with n hn
      have hn' : u<(n:ℝ) := (Nat.le_ceil u).trans_lt (Nat.cast_lt.mpr hn)
      rw [edgeLoss,indicator_of_mem (show u∈Ioo (0:ℝ) (n:ℝ) from ⟨hu,hn'⟩)]
      rfl
  apply hd.congr'
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  exact exponent_eq hn τ (L n)

theorem changing_marks_laplace {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {m a b : ℝ} {τ l r : Fin k → ℝ} (ha : 0<a) (hb : 0<b)
    (hτ : ∀ j, 0<τ j) (hl : ∀ j, 0≤l j) (hr : ∀ j, 0≤r j)
    (L R : ℕ → Fin k → ℝ) (hL : ∀ n j, 0≤L n j) (hR : ∀ n j, 0≤R n j)
    (hLc : ∀ j, Tendsto (fun n ↦ L n j) atTop (𝓝 (l j)))
    (hRc : ∀ j, Tendsto (fun n ↦ R n j) atTop (𝓝 (r j)))
    (sample : IIDSample P (uniformLaw (m-a) (m+b))) :
    Tendsto (fun n : ℕ ↦ ∫ w,exp (-∑ i : Fin n,
      markedLoss m a b n τ (L n) (R n) (sample.obs i w)) ∂P) atTop
      (𝓝 (exp (-(a/(a+b)*edgeExponent τ l+b/(a+b)*edgeExponent τ r)))) := by
  let E (n : ℕ) (c : Fin k → ℝ) := (n:ℝ)*(∫ x in Ioo (0:ℝ) 1,1-exp (-cost n τ c x))
  let C (n : ℕ) := a/(a+b)*E n (L n)+b/(a+b)*E n (R n)
  have hC : Tendsto C atTop (𝓝 (a/(a+b)*edgeExponent τ l+b/(a+b)*edgeExponent τ r)) :=
    ((changing_marks_exponent hτ hl hL hLc).const_mul _).add ((changing_marks_exponent hτ hr hR hRc).const_mul _)
  apply (binomial_limit hC).congr'
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  let f (x : ℝ) := exp (-markedLoss m a b n τ (L n) (R n) x)
  have hf : Measurable f := by
    unfold f markedLoss
    exact continuous_exp.measurable.comp ((Measurable.ite (measurableSet_Iio)
      ((cost_measurable n τ (L n)).comp (by fun_prop))
      ((cost_measurable n τ (R n)).comp (by fun_prop))).neg)
  have hi (i : Fin n) : AEStronglyMeasurable f (P.map (sample.obs i)) := hf.aestronglyMeasurable
  have hprod := (sample.independent.precomp Fin.val_injective).integral_fun_prod_comp
    (fun i : Fin n ↦ (sample.law i).aemeasurable) (f:=fun _ : Fin n ↦ f) hi
  have he (i : Fin n) : (∫ w,f (sample.obs i w) ∂P)=∫ x,f x ∂uniformLaw (m-a) (m+b) := by
    calc
      _ = ∫ x,f x ∂P.map (sample.obs i) := (integral_map (sample.law i).aemeasurable hf.aestronglyMeasurable).symm
      _ = _ := by rw [(sample.law i).map_eq]
  simp_rw [he] at hprod
  have hI (c : Fin k → ℝ) (hc : ∀ j, 0≤c j) : IntegrableOn (fun x : ℝ ↦ exp (-cost n τ c x)) (Ioo 0 1) := by
    apply (integrable_const (1:ℝ)).mono' (Real.measurable_exp.comp (cost_measurable n τ c).neg).aestronglyMeasurable
    filter_upwards [ae_restrict_mem measurableSet_Ioo] with x hx
    change ‖exp (-cost n τ c x)‖ ≤ 1
    rw [Real.norm_of_nonneg (exp_pos _).le]
    exact exp_le_one_iff.mpr (neg_nonpos.mpr (Finset.sum_nonneg (fun j _ ↦ mul_nonneg (hc j) (rpow_nonneg hx.1.le _))))
  have hEq (c : Fin k → ℝ) (hc : ∀ j, 0≤c j) : (∫ x in Ioo (0:ℝ) 1,exp (-cost n τ c x))=1-E n c/n := by
    dsimp [E]
    rw [mul_div_cancel_left₀ _ (Nat.cast_ne_zero.mpr hn.ne'),integral_sub (integrable_const _) (hI c hc)]
    simp [measureReal_def,Real.volume_Ioo]
  have hp : (∫ x,f x ∂uniformLaw (m-a) (m+b))=1-C n/n := by
    have heq : f=fun x ↦ if x<m then exp (-cost n τ (L n) ((m-x)/a))
        else exp (-cost n τ (R n) ((x-m)/b)) := by
      funext x
      by_cases hx : x<m <;> simp [f,markedLoss,hx]
    rw [heq,GedUniformExperiment.integral_two_sides ha hb _ _ (hI (L n) (hL n)) (hI (R n) (hR n)),hEq (L n) (hL n),hEq (R n) (hR n)]
    dsimp [C]
    field_simp [(add_pos ha hb).ne',Nat.cast_ne_zero.mpr hn.ne']
    ring
  simp_rw [hp] at hprod
  simp only [Finset.prod_const,Finset.card_univ,Fintype.card_fin] at hprod
  rw [← hprod]
  congr 1
  funext w
  simp only [f,← exp_sum,Finset.sum_neg_distrib]



/-- A nonzero local displacement of either width is encoded by a
multiplicative mark, whose limit is exponentially dependent on the
displacement and on the local inverse shape. -/
theorem width_mark_limit (d τ : ℝ) (hτ : 0<τ) :
    Tendsto (fun n : ℕ ↦ (1+d/(n:ℝ))^(-(n:ℝ)/τ)) atTop
      (𝓝 (exp (-d/τ))) := by
  have h := (Asymptotics.Ged.soft_edge_power d τ hτ).inv₀ (exp_pos _).ne'
  rw [← exp_neg, ← neg_div] at h
  apply h.congr'
  obtain ⟨N,hN⟩ := exists_nat_gt (|d|+1)
  filter_upwards [eventually_ge_atTop N] with n hn
  have hnreal : |d|+1<(n:ℝ) := hN.trans_le (Nat.cast_le.mpr hn)
  have hp : 0≤1+d/(n:ℝ) := by
    have hh : 0<(n:ℝ) := by linarith [abs_nonneg d]
    have hd : -1<d/(n:ℝ) := (lt_div_iff₀ hh).2 (by linarith [neg_abs_le d])
    linarith
  rw [← rpow_neg hp]
  congr 2
  ring


/-- Fixed join, jointly displaced left and right widths. The individual
marks are exactly the standardized power costs of the widened sides
whenever the widths are positive. -/
theorem displaced_width_laplace {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {m a b : ℝ} {τ l r d e : Fin k → ℝ}
    (ha : 0<a) (hb : 0<b) (hτ : ∀ j, 0<τ j) (hl : ∀ j, 0≤l j) (hr : ∀ j, 0≤r j)
    (sample : IIDSample P (uniformLaw (m-a) (m+b))) :
    Tendsto (fun n : ℕ ↦ ∫ w, exp (-∑ i : Fin n,
      markedLoss m a b n τ
        (fun j ↦ l j*(1+d j/(n:ℝ))^(-(n:ℝ)/τ j))
        (fun j ↦ r j*(1+e j/(n:ℝ))^(-(n:ℝ)/τ j)) (sample.obs i w)) ∂P)
      atTop (𝓝 (exp (-(a/(a+b)*edgeExponent τ (fun j ↦ l j*exp (-d j/τ j))+
        b/(a+b)*edgeExponent τ (fun j ↦ r j*exp (-e j/τ j)))))) := by
  -- Before the widths become positive, use clipped marks; this does
  -- not change their asymptotic values.
  let L (n : ℕ) (j : Fin k) := l j*max ((1+d j/(n:ℝ))^(-(n:ℝ)/τ j)) 0
  let R (n : ℕ) (j : Fin k) := r j*max ((1+e j/(n:ℝ))^(-(n:ℝ)/τ j)) 0
  have hc (z : ℝ) (j : Fin k) : Tendsto
      (fun n : ℕ ↦ max ((1+z/(n:ℝ))^(-(n:ℝ)/τ j)) 0) atTop (𝓝 (exp (-z/τ j))) := by
    simpa [max_eq_left (exp_pos _).le] using (width_mark_limit z (τ j) (hτ j)).max (tendsto_const_nhds (x:=(0:ℝ)))
  have h := changing_marks_laplace ha hb hτ
    (fun j ↦ mul_nonneg (hl j) (exp_pos _).le)
    (fun j ↦ mul_nonneg (hr j) (exp_pos _).le) L R
    (fun n j ↦ mul_nonneg (hl j) (le_max_right _ _))
    (fun n j ↦ mul_nonneg (hr j) (le_max_right _ _))
    (fun j ↦ (hc (d j) j).const_mul (l j)) (fun j ↦ (hc (e j) j).const_mul (r j)) sample
  apply h.congr'
  have hpos (z : ℝ) : ∀ᶠ n : ℕ in atTop, 0≤1+z/(n:ℝ) := by
    obtain ⟨N,hN⟩ := exists_nat_gt (|z|+1)
    filter_upwards [eventually_ge_atTop N] with n hn
    have hnreal : |z|+1<(n:ℝ) := hN.trans_le (Nat.cast_le.mpr hn)
    have hh : 0<(n:ℝ) := by linarith [abs_nonneg z]
    have hd : -1<z/(n:ℝ) := (lt_div_iff₀ hh).2 (by linarith [neg_abs_le z])
    linarith
  filter_upwards [Filter.eventually_all.mpr (fun j ↦ hpos (d j)),
    Filter.eventually_all.mpr (fun j ↦ hpos (e j))] with n hd he
  have hL : L n = fun j ↦ l j*(1+d j/(n:ℝ))^(-(n:ℝ)/τ j) := by
    funext j
    simp [L,max_eq_left (rpow_nonneg (hd j) _)]
  have hR : R n = fun j ↦ r j*(1+e j/(n:ℝ))^(-(n:ℝ)/τ j) := by
    funext j
    simp [R,max_eq_left (rpow_nonneg (he j) _)]
  rw [hL,hR]

end Asymptotics.Twopiece2UniformJoint
