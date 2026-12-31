module

public import Asymptotics.Families.FKMLGlobalDistinct
public import Asymptotics.Confine.Strong
public import Asymptotics.Families.FKMLSupport
public import Asymptotics.Families.FKMLGlobalSelector

public import Asymptotics.Families.FKMLGlobalConsistency
import all Asymptotics.Families.FKMLGlobalCompact
import all Asymptotics.Families.FKMLGlobalNuisance
import all Asymptotics.Confine.AffinityWindow
import Mathlib.Analysis.SpecialFunctions.JapaneseBracket
import Mathlib.Analysis.SpecialFunctions.ImproperIntegrals
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Strong consistency on the closed FKML shape square

A common integrable radial majorant controls affinity on compact sets.
Its three-quarter power still integrates and controls the true log likelihood.

## Deviations
Pointwise in the true parameter. The comparison is with the ideal extended
log likelihood in physical coordinates.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory ProbabilityTheory Filter Topology Asymptotics.Face
open Asymptotics.FKMLFractional
namespace Asymptotics.FKMLGlobal.Strong

variable {p q : Chart}

theorem probability (hp : p ∈ domain) : IsProbabilityMeasure (law p) := by
  constructor
  rw [law,withDensity_apply _ MeasurableSet.univ,setLIntegral_univ,
    ← ofReal_integral_eq_lintegral_ofReal (density_integrable hp)
      (ae_of_all _ (density_nonneg hp)),density_integral hp,ENNReal.ofReal_one]

theorem positive (hp : p ∈ domain) : ∀ᵐ x ∂law p, 0 < density x p := by
  rw [law,ae_withDensity_iff (density_measurable hp).ennreal_ofReal]
  filter_upwards [] with x hx
  exact lt_of_not_ge fun h ↦ hx (ENNReal.ofReal_eq_zero.mpr h)

private def coeff (q : Chart) := 33 * (1 + 2*q.1.1^2 + 2*q.1.2^2) / q.1.2

private theorem radial (hq : q ∈ domain) (x : ℝ) :
    density x q ≤ coeff q * (1 + x^2)⁻¹ := by
  have hs := hq.1
  let y := (x-q.1.1)/q.1.2
  have he : x = q.1.1 + q.1.2*y := by unfold y; field_simp; ring
  have hb : 1+x^2 ≤ (1+2*q.1.1^2+2*q.1.2^2)*(1+y^2) := by
    conv_lhs => rw [he]
    nlinarith only [sq_nonneg (q.1.1-q.1.2*y),sq_nonneg y,sq_nonneg q.1.2,
      sq_nonneg (q.1.1*y)]
  apply (density_radial hq x).trans
  change 33 / (q.1.2 * (1+y^2)) ≤ _
  unfold coeff
  rw [← div_eq_mul_inv]
  field_simp
  nlinarith

private theorem log_bound {d C : ℝ} (hd : 0 ≤ d) (hc : d ≤ C) :
    d * |log d| ≤ d * C + 4 * d ^ (3/4 : ℝ) := by
  rcases hd.eq_or_lt with h|h
  · subst d; simp
  rcases le_total 0 (log d) with hl|hl
  · rw [abs_of_nonneg hl]
    exact (mul_le_mul_of_nonneg_left ((log_le_sub_one_of_pos h).trans
      (by linarith : d-1 ≤ C)) hd).trans (le_add_of_nonneg_right (by positivity))
  rw [abs_of_nonpos hl]
  have hh := log_le_sub_one_of_pos (rpow_pos_of_pos h (-1/4 : ℝ))
  rw [log_rpow h] at hh
  have he : d * d ^ (-1/4 : ℝ) = d ^ (3/4 : ℝ) := by
    rw [show (3/4:ℝ) = 1 + -1/4 by norm_num,rpow_add h,rpow_one]
  nlinarith only [mul_le_mul_of_nonneg_left hh hd,he,hd,mul_nonneg hd (hd.trans hc)]

theorem log_integrable (hp : p ∈ domain) :
    Integrable (fun x ↦ log (density x p)) (law p) := by
  have hm := density_measurable hp
  rw [law,integrable_withDensity_iff_integrable_smul' hm.ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  have hi : Integrable (fun x : ℝ ↦ (1 + x^2) ^ (-(3/4) : ℝ)) := by
    simpa [Real.norm_eq_abs,show (-(3/2)/2:ℝ) = -(3/4) by norm_num] using
      (integrable_rpow_neg_one_add_norm_sq (E := ℝ) (μ := volume) (r := 3/2) (by simp; norm_num))
  refine (((density_integrable hp).mul_const p.1.2⁻¹).add
    (hi.const_mul (4 * coeff p ^ (3/4:ℝ)))).mono'
      (hm.ennreal_ofReal.ennreal_toReal.smul hm.log).aestronglyMeasurable ?_
  filter_upwards [] with x
  have hd := density_nonneg hp x
  simp only [ENNReal.toReal_ofReal hd,smul_eq_mul,Real.norm_eq_abs,abs_mul,abs_of_nonneg hd]
  apply (log_bound hd (density_scale hp x)).trans
  have hc : 0 ≤ coeff p := by have := hp.1; unfold coeff; positivity
  have h := Real.rpow_le_rpow hd (radial hp x) (by norm_num : (0:ℝ) ≤ 3/4)
  rw [Real.mul_rpow hc (by positivity),Real.inv_rpow (by positivity),← Real.rpow_neg
    (by positivity : (0:ℝ) ≤ 1+x^2)] at h
  simp only [Pi.add_apply]
  linarith

private theorem interval (hp : p ∈ domain) (m d : ℝ) (hd : 0 < d) :
    (law p (Icc (m-2*d) (m+2*d))).toReal ≤ p.1.2⁻¹*(4*d) := by
  have hi := (density_integrable hp).restrict (s := Icc (m-2*d) (m+2*d))
  rw [law,withDensity_apply _ measurableSet_Icc,← ofReal_integral_eq_lintegral_ofReal hi
    (ae_of_all _ (density_nonneg hp)),ENNReal.toReal_ofReal
      (integral_nonneg (density_nonneg hp))]
  apply (integral_mono hi (integrableOn_const (by simp)) (density_scale hp)).trans
  rw [setIntegral_const,smul_eq_mul,Measure.real,Real.volume_Icc,
    show m+2*d-(m-2*d)=4*d by ring,ENNReal.toReal_ofReal (by positivity),mul_comm]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem nuisance_excludes (hp : p ∈ domain)
    (sample : IIDSample P (law p)) :
    ∃ M H : ℝ, 0 ≤ M ∧ 0 ≤ H ∧
      StrongExcludes P (extendedMeanGap sample (fun x ↦ log (density x p)) logE)
        (domain \ {q | |q.1.1| ≤ M ∧ |log q.1.2| ≤ H}) (1/2) := by
  let := probability hp
  have hm := density_measurable hp
  have hi := log_integrable hp
  have hbe : (3:ℝ)/4 + 1/8 < 1 := by norm_num
  obtain ⟨M,hM,hbulk⟩ := StudentNuisance.bulkWeight_mean (ν:=law p) hbe
  obtain ⟨d,hd,haway⟩ := StudentNuisance.awayWeight_mean (inv_pos.mpr hp.1) (interval hp) hbe
  let T := fun x ↦ log (density x p)
  let L := fun (x : ℝ) (q : Option Chart) ↦ q.elim (T x) (upper x)
  let proj := fun (q : Option Chart) ↦ q.elim (project p) project
  obtain ⟨m,H,hm',hH,G,_,hG,h⟩ := StudentNuisance.nuisance_exclusion_events sample L none
    (some '' domain) proj (Real.measurable_log.comp hm) hi (B:=log 33) one_pos
    (by rintro x _ ⟨q,hq,rfl⟩; rw [one_mul]; exact le_rfl)
    (b:=3/4) (e:=1/8) (by norm_num) (by norm_num) (by norm_num) hM hd hbulk haway
  have hex : StrongExcludes P (fun n ω q ↦ empiricalMean sample T n ω -
      empiricalMean sample (fun x ↦ upper x q) n ω)
      (domain \ {q | |q.1.1| ≤ m ∧ |log q.1.2| ≤ H}) 1 := by
    filter_upwards [hG] with w hw
    filter_upwards [hw] with n hn q hq
    exact h n w hn (some q) ⟨mem_image_of_mem _ hq.1,hq.2⟩
  have h' := hex.extended_of_dom sample (L:=logE)
    (ae_of_all _ fun x q hq ↦ logE_le_upper hq.1 x)
  rw [min_eq_right (by norm_num : (1:ℝ)/2 ≤ 1)] at h'
  exact ⟨m,H,hm',hH,h'⟩

theorem compact_exclusion (hp : p ∈ domain)
    (sample : IIDSample P (law p)) {A : Set Chart}
    (hA : IsCompact A) (hs : A ⊆ domain) (hne : p ∉ A) :
    ∃ δ > 0, StrongExcludes P (extendedMeanGap sample
      (fun x ↦ log (density x p)) logE) A δ := by
  let := probability hp
  have hm (q : Chart) (hq : q ∈ domain) : Measurable (ratio p q) :=
    ((density_measurable hq).div (density_measurable hp)).sqrt
  have ht' : ratio p p =ᵐ[law p] fun _ ↦ 1 := by
    filter_upwards [positive hp] with x hx
    simp [ratio,hx.ne']
  have hInt : (∫ x, ratio p p x ∂law p) = 1 := by
    rw [integral_congr_ae ht',integral_const,probReal_univ,one_smul]
  have hc : ContinuousOn coeff A := by
    unfold coeff
    exact ContinuousOn.div (by fun_prop) (by fun_prop) (fun q hq ↦ (hs hq).1.ne')
  obtain ⟨C,hC⟩ := hA.exists_bound_of_continuousOn hc
  let G := fun x : ℝ ↦ C * (1+x^2)⁻¹
  have hg : Measurable G := by unfold G; fun_prop
  have hi : Integrable G := integrable_inv_one_add_sq.const_mul C
  have hU : UpperSemicontinuousOn (Function.uncurry scaled) (univ ×ˢ A) :=
    scaled_usc.mono (fun _ hz ↦ ⟨trivial,hs hz.2⟩)
  obtain ⟨δ,hδ,hE⟩ := StrongExcludes.compact_excludes_of_usc sample (L := fun x q ↦ ratio p q x)
    hA Subset.rfl hne (hm p hp) (sqrtRatio_integrable hp hp)
    (fun q hq ↦ hm q (hs hq)) (fun q hq ↦ sqrtRatio_integrable hp (hs hq))
    (by
      intro x
      simp only [ratio_eq hp]
      exact hU.comp (g := fun q : Chart ↦ ((x,(density x p)⁻¹),q))
        (by fun_prop) (fun _ hq ↦ ⟨trivial,hq⟩))
    (by
      intro U ho
      simp only [ratio_eq hp]
      exact (measurable_sup_of_joint_usc hA hU U ho).comp
        (measurable_id.prodMk (density_measurable hp).inv))
    (by
      intro q _
      refine ⟨univ,_,isOpen_univ,mem_univ _,ratio_bound hp hg hi (ν := law p) rfl,?_⟩
      filter_upwards [] with x z hz
      have hq := hs hz.1
      have hb : density x z ≤ G x := by
        exact (radial hq x).trans (mul_le_mul_of_nonneg_right
          ((le_abs_self _).trans (hC z hz.1)) (by positivity))
      have h := div_le_div_of_nonneg_right hb (density_nonneg hp x)
      unfold ratio
      have hh := Real.sq_sqrt (div_nonneg (density_nonneg hq x) (density_nonneg hp x))
      nlinarith [sq_nonneg (√(density x z / density x p) - 1)])
    (fun q hq hn ↦ by rw [hInt]; exact strict_affinity hp (hs hq) hn)
  let T := fun x ↦ log (density x p)
  let L x q := T x+2*(ratio p q x-ratio p p x)
  have hLdom : ∀ᵐ x ∂law p,∀ q∈A,logE x q≤(L x q:EReal) := by
    filter_upwards [positive hp,
      ht'] with x hx hr q hq
    have hqfit := hs hq
    by_cases h : density x q=0
    · simp [logE,AffinityWindow.logL,h]
    · have hpos := lt_of_le_of_ne' (density_nonneg hqfit x) h
      have hratio : ratio p q x=Real.exp ((Real.log (density x q)-Real.log (density x p))/2) := by
        unfold ratio
        rw [sqrt_eq_rpow,rpow_def_of_pos (div_pos hpos hx),Real.log_div hpos.ne' hx.ne']
        congr 1; ring
      change ratio p p x=1 at hr
      rw [logE,AffinityWindow.logL,ite_eq_right h,EReal.coe_le_coe_iff]
      dsimp [L]
      rw [hr,hratio]
      unfold T
      linarith [Real.add_one_le_exp ((Real.log (density x q)-Real.log (density x p))/2)]
  have hF : StrongExcludes P (fun n ω q ↦ empiricalMean sample T n ω-
      empiricalMean sample (fun x ↦ L x q) n ω) A (2*δ) := by
    filter_upwards [hE] with ω hw
    filter_upwards [hw] with n hn q hq
    have h := hn q hq
    have he : empiricalMean sample (fun x ↦ L x q) n ω =
        empiricalMean sample T n ω+
        2*(empiricalMean sample (ratio p q) n ω-empiricalMean sample (ratio p p) n ω) := by
      simp only [empiricalMean,L,smul_eq_mul,Finset.sum_add_distrib,
        ← Finset.mul_sum,Finset.sum_sub_distrib]
      ring
    change 2*δ < empiricalMean sample T n ω-empiricalMean sample (fun x ↦ L x q) n ω
    rw [he]
    unfold meanGap at h
    linarith
  exact ⟨min (2*δ) (1/2),lt_min (by positivity) (by norm_num),
    hF.extended_of_dom sample hLdom⟩

/-- Strict uniform exterior gap in mean log likelihood. -/
theorem global_exclusion {S : Set Chart} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) (hS : IsOpen S) (hts : p ∈ S) :
    ∃ δ > 0, StrongExcludes P (extendedMeanGap sample
      (fun x ↦ log (density x p)) logE) (domain \ S) δ := by
  obtain ⟨M,H,_,_,hn⟩ := nuisance_excludes hp sample
  have hA : IsCompact (trap M H \ S) := (trap_compact M H).diff hS
  obtain ⟨δ,hδ,hc⟩ := compact_exclusion hp sample hA
    (fun _ h ↦ trap_domain M H h.1) (fun h ↦ h.2 hts)
  refine ⟨_,lt_min (by norm_num : (0:ℝ) < 1/2) hδ,(hn.union hc).mono ?_ le_rfl⟩
  intro q hq
  by_cases h : q ∈ trap M H
  · exact Or.inr ⟨h,hq.2⟩
  exact Or.inl ⟨hq.1,fun hb ↦ h (mem_trap hq.1 hb.1 hb.2)⟩

/-- A single event for all sequences whose total log likelihood falls
at most o(n) below truth. No selection measurability is required. -/
theorem consistent (hp : p ∈ domain) (s : IIDSample P (law p)) :
    ∀ᵐ w ∂P, ∀ (u : ℕ → Chart) (r : ℕ → ℝ), Tendsto r atTop (𝓝 0) →
      (∀ᶠ n in atTop, u n ∈ domain ∧ extendedTotal s logE n w p ≤
        extendedTotal s logE n w (u n) + ((n : ℝ) * r n : ℝ)) →
      Tendsto u atTop (𝓝 p) := by
  have h (k : ℕ) := global_exclusion hp s Metric.isOpen_ball
    (Metric.mem_ball_self (x := p) (by positivity : 0 < 1 / ((k : ℝ)+1)))
  choose d hd he using h
  have ha : ∀ᵐ w ∂P, ∀ k : ℕ, ∀ᶠ n in atTop,
      ∀ q ∈ domain \ Metric.ball p (1/((k:ℝ)+1)),
      d k < extendedMeanGap s (fun x ↦ log (density x p)) logE n w q :=
    ae_all_iff.mpr he
  filter_upwards [ha,StrongExcludes.observations s (positive hp)] with w hw hx u r hr hu
  apply Metric.tendsto_nhds.mpr
  intro ε hε
  obtain ⟨k,hk⟩ := exists_nat_one_div_lt hε
  filter_upwards [hw k,hu,hr.eventually (gt_mem_nhds (hd k)),eventually_gt_atTop (0:ℕ)]
    with n hn hf hs hn'
  apply lt_of_lt_of_le _ hk.le
  by_contra hbad
  have heq : extendedTotal s logE n w p =
      ((∑ i ∈ Finset.range n, log (density (s.obs i w) p) : ℝ) : EReal) := by
    have ht (i : ℕ) : logE (s.obs i w) p = (log (density (s.obs i w) p) : EReal) :=
      ite_eq_right (hx i).ne'
    unfold extendedTotal
    simp_rw [ht]
    exact (map_sum Real.toERealAddHom (fun i ↦ log (density (s.obs i w) p)) (Finset.range n)).symm
  apply (hn (u n) ⟨hf.1,hbad⟩).not_ge
  apply extendedMeanGap_le_of_competitive s hn' (hd k).le
  rw [← heq]
  exact hf.2.trans (add_le_add le_rfl (EReal.coe_le_coe_iff.mpr
    (mul_le_mul_of_nonneg_left hs.le (by positivity))))

/-- Every closed restriction containing truth admits a maximizer from
the third observation onward, on the same event. -/
theorem attained (hp : p ∈ domain) (s : IIDSample P (law p)) :
    ∀ᵐ w ∂P, ∀ n ≥ 3, ∀ C : Set Chart, IsClosed C → p ∈ C →
      ∃ q ∈ domain ∩ C, IsMaxOn (extendedTotal s logE n w) (domain ∩ C) q := by
  let := probability hp
  let : NullSingletonClass (law p) := by unfold law; infer_instance
  filter_upwards [distinct_of_atomless s,StrongExcludes.observations s (positive hp)]
    with w hw hx n hn C hc hpc
  let x := fun i : Fin n ↦ s.obs i w
  have hi : Function.Injective x := fun _ _ h ↦ Fin.ext (hw h)
  obtain ⟨q,hq,_,hm⟩ := subhalf_restricted (by omega : 0 < n) x
    (subhalf_of_injective hn hi) hc (z := p) ⟨hp,hpc⟩ (Finset.prod_pos fun i _ ↦ hx i)
  have hl : extendedTotal s logE n w = fun z ↦ ∑ i, logE (x i) z := by
    funext z
    exact (Fin.sum_univ_eq_sum_range (fun i ↦ logE (s.obs i w) z) n).symm
  rw [hl]
  exact ⟨q,hq,(max_log_iff inter_subset_left hq x).mpr hm⟩

/-- Simultaneous existence and strong consistency for all correctly held fits. -/
theorem held_mle (hp : p ∈ domain) (s : IIDSample P (law p)) :
    ∀ᵐ w ∂P, ∀ m σ a b, p ∈ holds m σ a b →
      let K := domain ∩ holds m σ a b
      (∀ n ≥ 3, ∃ q ∈ K, IsMaxOn (extendedTotal s logE n w) K q) ∧
      ∀ u : ℕ → Chart, (∀ᶠ n in atTop, u n ∈ K ∧
        IsMaxOn (extendedTotal s logE n w) K (u n)) → Tendsto u atTop (𝓝 p) := by
  filter_upwards [attained hp s,consistent hp s] with w ha hc m σ a b h
  refine ⟨fun n hn ↦ ha n hn _ (holds_closed m σ a b) h,fun u hu ↦
    hc u (fun _ ↦ 0) tendsto_const_nhds ?_⟩
  filter_upwards [hu] with n hn
  refine ⟨hn.1.1,?_⟩
  simpa using (isMaxOn_iff.mp hn.2 p ⟨hp,h⟩)

end Asymptotics.FKMLGlobal.Strong
