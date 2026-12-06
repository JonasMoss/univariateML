module

public import Asymptotics.Families.GedUniformSoftEdge
public import Asymptotics.Families.SgedUniformFace
public import Asymptotics.Threshold.Uniform
import all Asymptotics.Threshold.Uniform
public import Asymptotics.Special.Binet
import Mathlib.MeasureTheory.Integral.DominatedConvergence
import Mathlib.MeasureTheory.Integral.IntegralEqImproper
import Mathlib.Probability.Independence.Integration

set_option linter.style.header false

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.GedUniformExperiment

/-- Laplace exponent for the limiting soft edge with intensity one. -/
noncomputable def edgeExponent (τ l : ℝ) : ℝ :=
  ∫ u in Ioi (0:ℝ), 1-exp (-l*exp (-u/τ))

/-- The inward coordinate of an observation in the standardized uniform
interval is multiplied by the sample size. -/
noncomputable def edgeLoss (n : ℕ) (τ l u : ℝ) : ℝ :=
  (Ioo (0:ℝ) (n:ℝ)).indicator (fun u ↦ 1-exp (-l*(1-u/n)^((n:ℝ)/τ))) u

theorem edgeLoss_measurable (n : ℕ) (τ l : ℝ) : Measurable (edgeLoss n τ l) := by
  unfold edgeLoss
  exact (by fun_prop : Measurable (fun u : ℝ ↦ 1-exp (-l*(1-u/n)^((n:ℝ)/τ)))).indicator measurableSet_Ioo

theorem edgeLoss_bound {n : ℕ} {τ l u : ℝ} (hτ : 0<τ) (hl : 0≤l) (hu : 0<u) :
    ‖edgeLoss n τ l u‖≤l*exp (-u/τ) := by
  by_cases h : u<(n:ℝ)
  · have hn : 0<(n:ℝ) := hu.trans h
    have hbase : 0<1-u/n := by linarith [(div_lt_one hn).2 h]
    have hpow : (1-u/n)^((n:ℝ)/τ)≤exp (-u/τ) := by
      rw [rpow_def_of_pos hbase]
      apply exp_le_exp.mpr
      have hh := mul_le_mul_of_nonneg_right (log_le_sub_one_of_pos hbase) (div_nonneg hn.le hτ.le)
      calc
        _ ≤ (1-u/n-1)*((n:ℝ)/τ) := hh
        _ = _ := by field_simp [hn.ne',hτ.ne']; ring
    have hnon : 0≤l*(1-u/n)^((n:ℝ)/τ) := mul_nonneg hl (rpow_nonneg hbase.le _)
    rw [edgeLoss,indicator_of_mem (show u∈Ioo (0:ℝ) (n:ℝ) from ⟨hu,h⟩),neg_mul,
      Real.norm_of_nonneg (sub_nonneg.mpr (exp_le_one_iff.mpr (neg_nonpos.mpr hnon)))]
    have he := add_one_le_exp (-l*(1-u/n)^((n:ℝ)/τ))
    rw [neg_mul] at he
    nlinarith only [he,mul_le_mul_of_nonneg_left hpow hl]
  · rw [edgeLoss,indicator_of_notMem (show u∉Ioo (0:ℝ) (n:ℝ) from fun hu ↦ h hu.2),norm_zero]
    positivity

theorem edgeLoss_tendsto {τ l u : ℝ} (hτ : 0<τ) (hu : 0<u) :
    Tendsto (fun n : ℕ ↦ edgeLoss n τ l u) atTop
      (𝓝 (1-exp (-l*exp (-u/τ)))) := by
  have h := Asymptotics.Ged.soft_edge_power (-u) τ hτ
  have hh := continuous_exp.continuousAt.tendsto.comp (h.const_mul (-l))
  apply (tendsto_const_nhds.sub hh).congr'
  filter_upwards [eventually_gt_atTop (Nat.ceil u)] with n hn
  have hn' : u<(n:ℝ) := (Nat.le_ceil u).trans_lt (Nat.cast_lt.mpr hn)
  rw [edgeLoss,indicator_of_mem (show u∈Ioo (0:ℝ) (n:ℝ) from ⟨hu,hn'⟩)]
  simp [sub_eq_add_neg,neg_div]

theorem edgeExponent_limit {τ l : ℝ} (hτ : 0<τ) (hl : 0≤l) :
    Tendsto (fun n : ℕ ↦ ∫ u in Ioi (0:ℝ),edgeLoss n τ l u) atTop (𝓝 (edgeExponent τ l)) := by
  unfold edgeExponent
  apply tendsto_integral_filter_of_dominated_convergence (fun u ↦ l*exp (-u/τ))
  · exact Eventually.of_forall fun n ↦ (edgeLoss_measurable n τ l).aestronglyMeasurable
  · exact Eventually.of_forall fun n ↦ by
      filter_upwards [ae_restrict_mem measurableSet_Ioi] with u hu
      exact edgeLoss_bound hτ hl hu
  · have hi : IntegrableOn (fun u : ℝ ↦ exp (-(1/τ)*u)) (Ioi 0) :=
      integrableOn_exp_mul_Ioi (by linarith [one_div_pos.mpr hτ]) _
    convert hi.const_mul l using 1
    ext u
    congr 2
    ring
  · filter_upwards [ae_restrict_mem measurableSet_Ioi] with u hu
    exact edgeLoss_tendsto hτ hu


theorem integral_scale_reverse {b : ℝ} (hb : 0<b) (f : ℝ → ℝ) :
    (∫ u in Ioo (0:ℝ) b, f (1-u/b))=b*(∫ r in Ioo (0:ℝ) 1,f r) := by
  let g (u : ℝ) := 1-u/b
  have him : g '' Ioo (0:ℝ) b=Ioo 0 1 := by
    ext r
    constructor
    · rintro ⟨u,hu,rfl⟩
      exact ⟨sub_pos.mpr ((div_lt_one hb).2 hu.2),sub_lt_self _ (div_pos hu.1 hb)⟩
    · intro hr
      refine ⟨b*(1-r),⟨mul_pos hb (sub_pos.mpr hr.2),?_⟩,?_⟩
      · nlinarith [mul_pos hb hr.1]
      · dsimp [g]
        field_simp [hb.ne']; ring
  have hd (u : ℝ) : HasDerivAt g (-b⁻¹) u := by
    convert (((hasDerivAt_id u).div_const b).const_sub 1) using 1 <;> simp [g,one_div]
  have hi : InjOn g (Ioo 0 b) := by
    intro u hu v hv he
    dsimp [g] at he
    exact (div_left_inj' hb.ne').mp (by linarith)
  have h := integral_image_eq_integral_abs_deriv_smul measurableSet_Ioo
    (fun u _ ↦ (hd u).hasDerivWithinAt) hi f
  rw [him] at h
  simp only [abs_neg,abs_of_pos (inv_pos.mpr hb),smul_eq_mul,integral_const_mul] at h
  rw [h,← mul_assoc,mul_inv_cancel₀ hb.ne',one_mul]

theorem exponent_eq {n : ℕ} (hn : 0<n) (τ l : ℝ) :
    (∫ u in Ioi (0:ℝ),edgeLoss n τ l u)=
      (n:ℝ)*(∫ r in Ioo (0:ℝ) 1,1-exp (-l*r^((n:ℝ)/τ))) := by
  unfold edgeLoss
  rw [integral_indicator measurableSet_Ioo,Measure.restrict_restrict measurableSet_Ioo,
    inter_eq_left.mpr (show Ioo (0:ℝ) (n:ℝ)⊆Ioi 0 from Ioo_subset_Ioi_self)]
  exact integral_scale_reverse (Nat.cast_pos.mpr hn) (fun r ↦ 1-exp (-l*r^((n:ℝ)/τ)))

theorem one_point_exponent_limit {τ l : ℝ} (hτ : 0<τ) (hl : 0≤l) :
    Tendsto (fun n : ℕ ↦ (n:ℝ)*(∫ r in Ioo (0:ℝ) 1,1-exp (-l*r^((n:ℝ)/τ))))
      atTop (𝓝 (edgeExponent τ l)) := by
  apply (edgeExponent_limit hτ hl).congr'
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  exact exponent_eq hn τ l


theorem binomial_limit {a : ℕ → ℝ} {A : ℝ} (ha : Tendsto a atTop (𝓝 A)) :
    Tendsto (fun n : ℕ ↦ (1-a n/(n:ℝ))^n) atTop (𝓝 (exp (-A))) := by
  let t (n : ℕ) := -a n/(n:ℝ)
  have ht : Tendsto t atTop (𝓝 0) := by
    simpa [t,div_eq_mul_inv] using ha.neg.mul (tendsto_inv_atTop_zero.comp (tendsto_natCast_atTop_atTop (R:=ℝ)))
  have hc := (Binet.logQuot_analytic (by norm_num : (-1:ℝ)<0)).continuousAt.tendsto.comp ht
  rw [Binet.logQuot_zero] at hc
  have h := continuous_exp.continuousAt.tendsto.comp (ha.neg.mul hc)
  simp only [mul_one] at h
  apply h.congr'
  filter_upwards [eventually_gt_atTop (0:ℕ),ht.eventually (Ioi_mem_nhds (by norm_num : (-1:ℝ)<0))] with n hn htn
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have hpos : 0<1+t n := by linarith
  have he : (n:ℝ)*t n= -a n := by dsimp [t]; field_simp [hn'.ne']
  have hlog : log (1+t n)=t n*Binet.logQuot (t n) := by
    by_cases hz : t n=0
    · simp [hz]
    · rw [Binet.logQuot_formula hz]
      field_simp [hz]
  calc
    exp (-a n*Binet.logQuot (t n)) = exp ((n:ℝ)*log (1+t n)) := by rw [hlog,← mul_assoc,he]
    _ = (1+t n)^n := by rw [mul_comm,← rpow_def_of_pos hpos,rpow_natCast]
    _ = _ := by congr 1; dsimp [t]; ring

open Threshold (uniformLaw)

theorem uniform_integral (a b : ℝ) (hab : a<b) (f : ℝ → ℝ) :
    (∫ x,f x ∂uniformLaw a b)=(b-a)⁻¹*(∫ x in Ioo a b,f x) := by
  rw [uniformLaw,integral_smul_measure,ENNReal.toReal_inv,ENNReal.toReal_ofReal (sub_pos.mpr hab).le,smul_eq_mul]

/-- The Laplace transform of the sum of standardized power losses at
shape n/tau under the unit uniform law. -/
theorem unit_laplace {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (sample : IIDSample P (uniformLaw 0 1))
    {τ l : ℝ} (hτ : 0<τ) (hl : 0≤l) :
    Tendsto (fun n : ℕ ↦ ∫ w,exp (-l*∑ i : Fin n,(sample.obs i w)^((n:ℝ)/τ)) ∂P)
      atTop (𝓝 (exp (-edgeExponent τ l))) := by
  let a (n : ℕ) := (n:ℝ)*(∫ r in Ioo (0:ℝ) 1,1-exp (-l*r^((n:ℝ)/τ)))
  have ha := one_point_exponent_limit hτ hl
  have h := binomial_limit (a:=a) ha
  apply h.congr'
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  let f (x : ℝ) := exp (-l*x^((n:ℝ)/τ))
  have hf : Measurable f := by unfold f; fun_prop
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
      exact exp_le_one_iff.mpr (mul_nonpos_of_nonpos_of_nonneg (neg_nonpos.mpr hl) (rpow_nonneg hx.1.le _))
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
  simp only [f,← exp_sum,Finset.mul_sum]


/-- Integrate an affine pullback over an interval of positive width. -/
theorem integral_affine_unit {a b : ℝ} (hab : a<b) (f : ℝ → ℝ) :
    (∫ x in Ioo a b,f ((x-a)/(b-a)))=(b-a)*(∫ r in Ioo (0:ℝ) 1,f r) := by
  let g (x : ℝ) := (x-a)/(b-a)
  have hw := sub_pos.mpr hab
  have him : g '' Ioo a b=Ioo 0 1 := by
    ext r
    constructor
    · rintro ⟨x,hx,rfl⟩
      exact ⟨div_pos (sub_pos.mpr hx.1) hw,(div_lt_one hw).2 (sub_lt_sub_right hx.2 _)⟩
    · intro hr
      refine ⟨a+(b-a)*r,⟨lt_add_of_pos_right _ (mul_pos hw hr.1),?_⟩,?_⟩
      · nlinarith [mul_pos hw (sub_pos.mpr hr.2)]
      · dsimp [g]; field_simp [hw.ne']; ring
  have hd (x : ℝ) : HasDerivAt g (b-a)⁻¹ x := by
    convert ((hasDerivAt_id x).sub_const a).div_const (b-a) using 1 <;> simp [g,one_div]
  have hi : InjOn g (Ioo a b) := by
    intro x hx y hy he
    dsimp [g] at he
    have h := (div_left_inj' hw.ne').mp he
    linarith
  have h := integral_image_eq_integral_abs_deriv_smul measurableSet_Ioo
    (fun x _ ↦ (hd x).hasDerivWithinAt) hi f
  rw [him] at h
  simp only [abs_of_pos (inv_pos.mpr hw),smul_eq_mul,integral_const_mul] at h
  rw [h,← mul_assoc,mul_inv_cancel₀ hw.ne',one_mul]

theorem integral_reflected_unit (f : ℝ → ℝ) :
    (∫ r in Ioo (0:ℝ) 1,f (1-r))=∫ r in Ioo (0:ℝ) 1,f r := by
  simpa using integral_scale_reverse (b:=1) one_pos f

theorem integral_two_sides {m a b : ℝ} (ha : 0<a) (hb : 0<b)
    (L R : ℝ → ℝ) (hL : IntegrableOn L (Ioo 0 1)) (hR : IntegrableOn R (Ioo 0 1)) :
    (∫ x,(if x<m then L ((m-x)/a) else R ((x-m)/b)) ∂uniformLaw (m-a) (m+b))=
      (a/(a+b))*(∫ r in Ioo (0:ℝ) 1,L r)+(b/(a+b))*(∫ r in Ioo (0:ℝ) 1,R r) := by
  have hml : m-a<m := by linarith
  have hmr : m<m+b := by linarith
  have hI : m-a<m+b := hml.trans hmr
  let f (x : ℝ) := if x<m then L ((m-x)/a) else R ((x-m)/b)
  have hl : (∫ x in Ioo (m-a) m,f x)=a*(∫ r in Ioo (0:ℝ) 1,L r) := by
    rw [setIntegral_congr_fun measurableSet_Ioo (fun x hx ↦ by unfold f; rw [ite_eq_left hx.2])]
    have h := integral_affine_unit hml (fun r ↦ L (1-r))
    rw [integral_reflected_unit] at h
    rw [show m-(m-a)=a by ring] at h
    convert h using 2
    funext x
    congr 1
    field_simp [ha.ne']; ring
  have hr : (∫ x in Ioo m (m+b),f x)=b*(∫ r in Ioo (0:ℝ) 1,R r) := by
    rw [setIntegral_congr_fun measurableSet_Ioo (fun x hx ↦ by unfold f; rw [ite_eq_right (not_lt_of_gt hx.1)])]
    have h := integral_affine_unit hmr R
    simpa only [add_sub_cancel_left] using h
  -- Integrability follows from the corresponding affine change of variables.
  have hIL : IntegrableOn (fun x ↦ L ((m-x)/a)) (Ioo (m-a) m) := by
    -- Use the image change of variables criterion directly.
    let g (x : ℝ) := (m-x)/a
    have him : g '' Ioo (m-a) m=Ioo 0 1 := by
      ext r
      constructor
      · rintro ⟨x,hx,rfl⟩
        exact ⟨div_pos (sub_pos.mpr hx.2) ha,(div_lt_one ha).2 (by linarith [hx.1])⟩
      · intro hr
        refine ⟨m-a*r,⟨?_,sub_lt_self _ (mul_pos ha hr.1)⟩,?_⟩
        · have hh := mul_lt_mul_of_pos_left hr.2 ha
          linarith
        · dsimp [g]; field_simp [ha.ne']; ring
    have hd (x : ℝ) : HasDerivAt g (-a⁻¹) x := by
      simpa [g,one_div,neg_div] using ((hasDerivAt_id x).const_sub m).div_const a
    have hinj : InjOn g (Ioo (m-a) m) := by
      intro x hx y hy he
      dsimp [g] at he
      have hh := (div_left_inj' ha.ne').mp he
      linarith
    have he := integrableOn_image_iff_integrableOn_abs_deriv_smul measurableSet_Ioo
      (fun x _ ↦ (hd x).hasDerivWithinAt) hinj L
    rw [him] at he
    simp only [abs_neg,abs_of_pos (inv_pos.mpr ha),smul_eq_mul] at he
    have h' := (he.mp hL).const_mul a
    change Integrable (fun x ↦ L ((m-x)/a)) (volume.restrict (Ioo (m-a) m))
    simpa [g,← mul_assoc,mul_inv_cancel₀ ha.ne'] using h'
  have hIR : IntegrableOn (fun x ↦ R ((x-m)/b)) (Ioo m (m+b)) := by
    let g (x : ℝ) := (x-m)/b
    have him : g '' Ioo m (m+b)=Ioo 0 1 := by
      ext r
      constructor
      · rintro ⟨x,hx,rfl⟩
        exact ⟨div_pos (sub_pos.mpr hx.1) hb,(div_lt_one hb).2 (by linarith [hx.2])⟩
      · intro hr
        refine ⟨m+b*r,⟨lt_add_of_pos_right _ (mul_pos hb hr.1),?_⟩,?_⟩
        · nlinarith [mul_lt_mul_of_pos_left hr.2 hb]
        · dsimp [g]; field_simp [hb.ne']; ring
    have hd (x : ℝ) : HasDerivAt g b⁻¹ x := by
      convert ((hasDerivAt_id x).sub_const m).div_const b using 1 <;> simp [g,one_div]
    have hinj : InjOn g (Ioo m (m+b)) := by
      intro x hx y hy he
      dsimp [g] at he
      have hh := (div_left_inj' hb.ne').mp he
      linarith
    have he := integrableOn_image_iff_integrableOn_abs_deriv_smul measurableSet_Ioo
      (fun x _ ↦ (hd x).hasDerivWithinAt) hinj R
    rw [him] at he
    simp only [abs_of_pos (inv_pos.mpr hb),smul_eq_mul] at he
    have h' := (he.mp hR).const_mul b
    change Integrable (fun x ↦ R ((x-m)/b)) (volume.restrict (Ioo m (m+b)))
    simpa [g,← mul_assoc,mul_inv_cancel₀ hb.ne'] using h'
  have hiL : IntegrableOn f (Ioo (m-a) m) := by
    apply hIL.congr_fun (fun x hx ↦ by simp [f,hx.2]) measurableSet_Ioo
  have hiR : IntegrableOn f (Ioo m (m+b)) := by
    apply hIR.congr_fun (fun x hx ↦ by simp [f,not_lt_of_gt hx.1]) measurableSet_Ioo
  have hsplit : (Ioo (m-a) m ∪ Ioo m (m+b))=(Ioo (m-a) (m+b)) \ {m} := by
    ext x
    simp only [mem_union,mem_Ioo,mem_diff,mem_singleton_iff]
    constructor <;> intro h
    · rcases h with ⟨h1,h2⟩|⟨h1,h2⟩
      · exact ⟨⟨h1,h2.trans hmr⟩,h2.ne⟩
      · exact ⟨⟨hml.trans h1,h2⟩,h1.ne'⟩
    · rcases lt_or_gt_of_ne h.2 with hx|hx
      · exact Or.inl ⟨h.1.1,hx⟩
      · exact Or.inr ⟨hx,h.1.2⟩
  have hdj : Disjoint (Ioo (m-a) m) (Ioo m (m+b)) := by
    rw [Set.disjoint_left]
    intro x hl hr
    exact hl.2.not_ge hr.1.le
  rw [uniform_integral _ _ hI]
  change _*(∫ x in Ioo (m-a) (m+b),f x)=_
  have he : Ioo (m-a) (m+b) =ᵐ[(volume : Measure ℝ)] (Ioo (m-a) (m+b)) \ {m} := by
    have hn : ∀ᵐ x ∂(volume : Measure ℝ), x≠m := by rw [ae_iff]; simp
    filter_upwards [hn] with x hx
    simp [hx]
  rw [setIntegral_congr_set he,← hsplit,
    setIntegral_union hdj measurableSet_Ioo hiL hiR,hl,hr]
  rw [show m+b-(m-a)=a+b by ring]
  ring


noncomputable def markedLoss (m a b : ℝ) (v : ℝ) (l r : ℝ) (x : ℝ) :=
  if x<m then l*((m-x)/a)^v else r*((x-m)/b)^v

/-- Joint Laplace transform for the two soft-edge losses. The limiting
exponent is additive: the two sides have the corresponding independent
Poisson shot-noise exponents. -/
theorem two_side_laplace {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {m a b τ l r : ℝ} (ha : 0<a) (hb : 0<b)
    (hτ : 0<τ) (hl : 0≤l) (hr : 0≤r)
    (sample : IIDSample P (uniformLaw (m-a) (m+b))) :
    Tendsto (fun n : ℕ ↦ ∫ w,exp (-∑ i : Fin n,
      markedLoss m a b ((n:ℝ)/τ) l r (sample.obs i w)) ∂P) atTop
      (𝓝 (exp (-(a/(a+b)*edgeExponent τ l+b/(a+b)*edgeExponent τ r)))) := by
  let E (n : ℕ) (c : ℝ) := (n:ℝ)*(∫ x in Ioo (0:ℝ) 1,1-exp (-c*x^((n:ℝ)/τ)))
  let C (n : ℕ) := a/(a+b)*E n l+b/(a+b)*E n r
  have hC : Tendsto C atTop (𝓝 (a/(a+b)*edgeExponent τ l+b/(a+b)*edgeExponent τ r)) :=
    ((one_point_exponent_limit hτ hl).const_mul _).add ((one_point_exponent_limit hτ hr).const_mul _)
  apply (binomial_limit hC).congr'
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  let f (x : ℝ) := exp (-markedLoss m a b ((n:ℝ)/τ) l r x)
  have hf : Measurable f := by
    unfold f markedLoss
    exact continuous_exp.measurable.comp ((Measurable.ite (measurableSet_Iio)
      (by fun_prop : Measurable (fun x : ℝ ↦ l*((m-x)/a)^((n:ℝ)/τ)))
      (by fun_prop : Measurable (fun x : ℝ ↦ r*((x-m)/b)^((n:ℝ)/τ)))).neg)
  have hi (i : Fin n) : AEStronglyMeasurable f (P.map (sample.obs i)) := hf.aestronglyMeasurable
  have hprod := (sample.independent.precomp Fin.val_injective).integral_fun_prod_comp
    (fun i : Fin n ↦ (sample.law i).aemeasurable) (f:=fun _ : Fin n ↦ f) hi
  have he (i : Fin n) : (∫ w,f (sample.obs i w) ∂P)=∫ x,f x ∂uniformLaw (m-a) (m+b) := by
    calc
      _ = ∫ x,f x ∂P.map (sample.obs i) := (integral_map (sample.law i).aemeasurable hf.aestronglyMeasurable).symm
      _ = _ := by rw [(sample.law i).map_eq]
  simp_rw [he] at hprod
  have hI (c : ℝ) (hc : 0≤c) : IntegrableOn (fun x : ℝ ↦ exp (-c*x^((n:ℝ)/τ))) (Ioo 0 1) := by
    apply (integrable_const (1:ℝ)).mono' (by fun_prop)
    filter_upwards [ae_restrict_mem measurableSet_Ioo] with x hx
    rw [Real.norm_of_nonneg (exp_pos _).le]
    exact exp_le_one_iff.mpr (mul_nonpos_of_nonpos_of_nonneg (neg_nonpos.mpr hc) (rpow_nonneg hx.1.le _))
  have hEq (c : ℝ) (hc : 0≤c) : (∫ x in Ioo (0:ℝ) 1,exp (-c*x^((n:ℝ)/τ)))=1-E n c/n := by
    dsimp [E]
    rw [mul_div_cancel_left₀ _ (Nat.cast_ne_zero.mpr hn.ne'),integral_sub (integrable_const _) (hI c hc)]
    simp [measureReal_def,Real.volume_Ioo]
  have hp : (∫ x,f x ∂uniformLaw (m-a) (m+b))=1-C n/n := by
    have heq : f=fun x ↦ if x<m then exp (-l*((m-x)/a)^((n:ℝ)/τ))
        else exp (-r*((x-m)/b)^((n:ℝ)/τ)) := by
      funext x
      by_cases hx : x<m <;> simp [f,markedLoss,hx,neg_mul]
    rw [heq,integral_two_sides ha hb _ _ (hI l hl) (hI r hr),hEq l hl,hEq r hr]
    dsimp [C]
    field_simp [(add_pos ha hb).ne',Nat.cast_ne_zero.mpr hn.ne']
    ring
  simp_rw [hp] at hprod
  simp only [Finset.prod_const,Finset.card_univ,Fintype.card_fin] at hprod
  rw [← hprod]
  congr 1
  funext w
  simp only [f,← exp_sum,Finset.sum_neg_distrib]

theorem ged_laplace {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {m a τ l : ℝ} (ha : 0<a)
    (hτ : 0<τ) (hl : 0≤l) (sample : IIDSample P (uniformLaw (m-a) (m+a))) :
    Tendsto (fun n : ℕ ↦ ∫ w,exp (-l*∑ i : Fin n,
      (|sample.obs i w-m|/a)^((n:ℝ)/τ)) ∂P) atTop (𝓝 (exp (-edgeExponent τ l))) := by
  have h := two_side_laplace ha ha hτ hl hl sample
  have he : a/(a+a)=1/2 := by field_simp [ha.ne']; ring
  rw [he,show 1/2*edgeExponent τ l+1/2*edgeExponent τ l=edgeExponent τ l by ring] at h
  apply h.congr
  intro n
  congr 1
  funext w
  rw [Finset.mul_sum,← Finset.sum_neg_distrib]
  congr 2
  funext i
  unfold markedLoss
  by_cases hx : sample.obs i w<m
  · rw [ite_eq_left hx,abs_of_nonpos (sub_nonpos.mpr hx.le),neg_sub,neg_mul]
  · rw [ite_eq_right hx,abs_of_nonneg (sub_nonneg.mpr (le_of_not_gt hx)),neg_mul]


theorem normalizer_limit (τ : ℝ) :
    Tendsto (fun n : ℕ ↦ -(n:ℝ)*log (Gamma (1+τ/n))) atTop
      (𝓝 (eulerMascheroniConstant*τ)) := by
  let f (t : ℝ) := log (Gamma (1+t))
  have hd : HasDerivAt f (-eulerMascheroniConstant) 0 := by
    have hG : HasDerivAt (fun t : ℝ ↦ log (Gamma t)) (-eulerMascheroniConstant) (1+(0:ℝ)) := by
      simpa using hasDerivAt_Gamma_one.log (by simp)
    have h := hG.comp 0 ((hasDerivAt_id (0:ℝ)).const_add 1)
    simpa [f,Function.comp_def] using h
  have h0 : f 0=0 := by simp [f]
  let a (n : ℕ) := τ/(n:ℝ)
  have ha : Tendsto a atTop (𝓝 0) := by
    simpa [a,div_eq_mul_inv] using (tendsto_inv_atTop_zero.comp
      (tendsto_natCast_atTop_atTop (R:=ℝ))).const_mul τ
  by_cases hτ : τ=0
  · simp [hτ]
  have hne : ∀ᶠ n in atTop, a n≠0 := by
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    exact div_ne_zero hτ (Nat.cast_ne_zero.mpr hn.ne')
  have hat : Tendsto a atTop (𝓝[≠] (0:ℝ)) :=
    tendsto_nhdsWithin_iff.mpr ⟨ha,hne.mono (fun n hn ↦ by simpa using hn)⟩
  have hs := hd.tendsto_slope_zero.comp hat
  have hh := hs.const_mul (-τ)
  apply (show Tendsto (fun n : ℕ ↦ -τ*((a n)⁻¹*(f (0+a n)-f 0))) atTop
      (𝓝 (eulerMascheroniConstant*τ)) by simpa [smul_eq_mul,mul_comm eulerMascheroniConstant τ] using hh).congr'
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  rw [zero_add,h0,sub_zero]
  dsimp [a,f]
  field_simp [hτ,Nat.cast_ne_zero.mpr hn.ne'] <;> ring

/-- The actual sample log likelihood at fixed uniform endpoints and local
shape n/tau has a non-Gaussian Laplace transform limit. -/
theorem ged_likelihood_transform {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {m a τ l : ℝ} (ha : 0<a) (hτ : 0<τ) (hl : 0≤l)
    (sample : IIDSample P (uniformLaw (m-a) (m+a))) :
    Tendsto (fun n : ℕ ↦ ∫ w,exp (l*(finLogLikelihood Ged.logDensity
      (fun i : Fin n ↦ sample.obs i w) (m,a,(n:ℝ)/τ)+(n:ℝ)*log (2*a))) ∂P)
      atTop (𝓝 (exp (l*eulerMascheroniConstant*τ-edgeExponent τ l))) := by
  have h := ged_laplace ha hτ hl sample
  have hN := continuous_exp.continuousAt.tendsto.comp ((normalizer_limit τ).const_mul l)
  have hh := hN.mul h
  rw [← exp_add,show l*(eulerMascheroniConstant*τ)+ -edgeExponent τ l=
    l*eulerMascheroniConstant*τ-edgeExponent τ l by ring] at hh
  apply hh.congr'
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  rw [← integral_const_mul]
  apply integral_congr_ae
  filter_upwards [] with w
  simp only [Function.comp_apply]
  rw [← exp_add]
  congr 1
  unfold finLogLikelihood Ged.logDensity
  simp only [Prod.fst,Prod.snd,Finset.sum_sub_distrib,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul]
  have hG : 0<Gamma (1+1/((n:ℝ)/τ)) := Gamma_pos_of_pos (by positivity)
  rw [log_mul (by positivity : 2*a≠0) hG.ne']
  have he : 1/((n:ℝ)/τ)=τ/n := by field_simp [hτ.ne',Nat.cast_ne_zero.mpr hn.ne']
  rw [he]
  ring


theorem sged_loss_eq {m a b v : ℝ} (ha : 0<a) (hb : 0<b) (hv : 1≤v) (x : ℝ) :
    markedLoss m a b v 1 1 x=SgedKernel.loss x (v,m,a,b) := by
  have hd : (v,m,a,b)∈SgedKernel.domain := ⟨hv,ha,hb⟩
  by_cases hx : x<m
  · rw [markedLoss,ite_eq_left hx,SgedKernel.loss_left hd hx.le]
    simp
  · rw [markedLoss,ite_eq_right hx,SgedKernel.loss_right hd (le_of_not_gt hx)]
    simp

theorem sged_likelihood_transform {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {m a b τ l : ℝ} (ha : 0<a) (hb : 0<b) (hτ : 0<τ) (hl : 0≤l)
    (sample : IIDSample P (uniformLaw (m-a) (m+b))) :
    Tendsto (fun n : ℕ ↦ ∫ w,exp (l*(finLogLikelihood SgedKernel.logDensity
      (fun i : Fin n ↦ sample.obs i w) ((n:ℝ)/τ,m,a,b)+(n:ℝ)*log (a+b))) ∂P)
      atTop (𝓝 (exp (l*eulerMascheroniConstant*τ-edgeExponent τ l))) := by
  have h := two_side_laplace ha hb hτ hl hl sample
  have hs : a/(a+b)*edgeExponent τ l+b/(a+b)*edgeExponent τ l=edgeExponent τ l := by
    field_simp [(add_pos ha hb).ne'] <;> ring
  rw [hs] at h
  have hN := continuous_exp.continuousAt.tendsto.comp ((normalizer_limit τ).const_mul l)
  have hh := hN.mul h
  rw [← exp_add,show l*(eulerMascheroniConstant*τ)+ -edgeExponent τ l=
    l*eulerMascheroniConstant*τ-edgeExponent τ l by ring] at hh
  apply hh.congr'
  filter_upwards [eventually_gt_atTop (0:ℕ),eventually_ge_atTop (Nat.ceil τ)] with n hn hnv
  have hv : 1≤(n:ℝ)/τ := (le_div_iff₀ hτ).2 (by
    simpa using (Nat.le_ceil τ).trans (Nat.cast_le.mpr hnv))
  rw [← integral_const_mul]
  apply integral_congr_ae
  filter_upwards [] with w
  simp only [Function.comp_apply]
  rw [← exp_add]
  congr 1
  have hsum : (∑ i : Fin n, markedLoss m a b ((n:ℝ)/τ) l l (sample.obs i w))=
      l*∑ i : Fin n,SgedKernel.loss (sample.obs i w) ((n:ℝ)/τ,m,a,b) := by
    rw [Finset.mul_sum]
    apply Finset.sum_congr rfl
    intro i _
    rw [← sged_loss_eq ha hb hv]
    unfold markedLoss
    split <;> ring
  rw [hsum]
  unfold finLogLikelihood SgedKernel.logDensity SgedKernel.width
  simp only [Finset.sum_sub_distrib,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul]
  have he : 1/((n:ℝ)/τ)=τ/n := by field_simp [hτ.ne',Nat.cast_ne_zero.mpr hn.ne']
  rw [he]
  ring

end Asymptotics.GedUniformExperiment
