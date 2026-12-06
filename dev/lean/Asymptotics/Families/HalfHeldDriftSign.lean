module
public import Asymptotics.Families.HalfHeldPositiveMLE
import Mathlib.Analysis.SpecialFunctions.Gamma.Beta

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.HalfHeldDriftSign
open HalfHeldGlobalConfine HalfHeldPositiveMLE SgedHalfFaceExperiment

noncomputable def beta (a b : ℝ) := Gamma a*Gamma b/Gamma (a+b)
noncomputable def kern (a b x : ℝ) := x^(a-1)*(1-x)^(b-1)

theorem kern_cast (a b : ℝ) {x : ℝ} (hx : x∈Ioo (0:ℝ) 1) :
    (kern a b x:ℂ)=(x:ℂ)^((a:ℂ)-1)*(1-(x:ℂ))^((b:ℂ)-1) := by
  unfold kern
  rw [Complex.ofReal_mul,Complex.ofReal_cpow hx.1.le,Complex.ofReal_cpow (sub_nonneg.mpr hx.2.le)]
  push_cast
  rfl

theorem kern_integrable {a b : ℝ} (ha : 0<a) (hb : 0<b) : IntegrableOn (kern a b) (Ioo 0 1) := by
  have hi := (Complex.betaIntegral_convergent (show 0<(a:ℂ).re from ha) (show 0<(b:ℂ).re from hb)).1
  exact (Integrable.iff_ofReal (𝕜:=ℂ)).mpr
    ((hi.mono_set Ioo_subset_Ioc_self).congr ((ae_restrict_mem measurableSet_Ioo).mono fun _ hx ↦ (kern_cast a b hx).symm))

theorem beta_integral {a b : ℝ} (ha : 0<a) (hb : 0<b) :
    beta a b=∫ x in Ioo (0:ℝ) 1,kern a b x := by
  apply Complex.ofReal_injective
  rw [← integral_complex_ofReal,← integral_Ioc_eq_integral_Ioo,← intervalIntegral.integral_of_le zero_le_one]
  trans Complex.betaIntegral a b
  · rw [Complex.betaIntegral_eq_Gamma_mul_div _ _ (show 0<(a:ℂ).re from ha) (show 0<(b:ℂ).re from hb)]
    rw [← Complex.ofReal_add]
    simp only [beta,Complex.ofReal_div,Complex.ofReal_mul,Complex.Gamma_ofReal]
  · exact intervalIntegral.integral_congr_Ioo_of_le zero_le_one (fun _ hx ↦ (kern_cast a b hx).symm)

noncomputable def base (a x : ℝ) := x^(a-1)*(1-x^a)
noncomputable def diff (a x : ℝ) := base a x*(1-x)^(a-1)

theorem diff_eq {a x : ℝ} (hx : x∈Ioo (0:ℝ) 1) :
    diff a x=kern a a x-kern (2*a) a x := by
  unfold diff base kern
  rw [show 2*a-1=(a-1)+a by ring,rpow_add hx.1]
  ring

theorem base_eq {a x : ℝ} (hx : x∈Ioo (0:ℝ) 1) :
    base a x=x^(a-1)-x^(2*a-1) := by
  unfold base
  rw [show 2*a-1=(a-1)+a by ring,rpow_add hx.1]
  ring

theorem base_integrable {a : ℝ} (ha : 0<a) : IntegrableOn (base a) (Ioo 0 1) := by
  have h := (kern_integrable ha one_pos).sub (kern_integrable (show 0<2*a by positivity) one_pos)
  have he : (fun x ↦ kern a 1 x-kern (2*a) 1 x)=ᵐ[volume.restrict (Ioo 0 1)] base a := by
    filter_upwards [ae_restrict_mem measurableSet_Ioo] with x hx
    rw [base_eq hx]
    simp [kern]
  exact h.congr he

theorem diff_integrable {a : ℝ} (ha : 0<a) : IntegrableOn (diff a) (Ioo 0 1) :=
  ((kern_integrable ha ha).sub (kern_integrable (show 0<2*a by positivity) ha)).congr
    ((ae_restrict_mem measurableSet_Ioo).mono fun x hx ↦ (diff_eq hx).symm)

theorem integral_base {a : ℝ} (ha : 0<a) : (∫ x in Ioo (0:ℝ) 1,base a x)=1/(2*a) := by
  have he : base a=ᵐ[volume.restrict (Ioo 0 1)] (fun x ↦ kern a 1 x-kern (2*a) 1 x) := by
    filter_upwards [ae_restrict_mem measurableSet_Ioo] with x hx
    rw [base_eq hx]
    simp [kern]
  rw [integral_congr_ae he,integral_sub (kern_integrable ha one_pos) (kern_integrable (show 0<2*a by positivity) one_pos),
    ← beta_integral ha one_pos,← beta_integral (show 0<2*a by positivity) one_pos]
  unfold beta
  rw [Gamma_add_one ha.ne',Gamma_add_one (show 2*a≠0 by positivity),Gamma_one]
  field_simp [ha.ne',(Gamma_pos_of_pos ha).ne',(Gamma_pos_of_pos (show 0<2*a by positivity)).ne']
  <;> ring

theorem integral_diff {a : ℝ} (ha : 0<a) :
    (∫ x in Ioo (0:ℝ) 1,diff a x)=beta a a-beta (2*a) a := by
  rw [integral_congr_ae ((ae_restrict_mem measurableSet_Ioo).mono fun x hx ↦ diff_eq hx),
    integral_sub (kern_integrable ha ha) (kern_integrable (show 0<2*a by positivity) ha),
    ← beta_integral ha ha,← beta_integral (show 0<2*a by positivity) ha]

theorem base_pos {a x : ℝ} (ha : 0<a) (hx : x∈Ioo (0:ℝ) 1) : 0<base a x :=
  mul_pos (rpow_pos_of_pos hx.1 _) (sub_pos.mpr (rpow_lt_one hx.1.le hx.2 ha))

theorem integral_strict {f g : ℝ→ℝ} (hf : IntegrableOn f (Ioo (0:ℝ) 1))
    (hg : IntegrableOn g (Ioo (0:ℝ) 1)) (h : ∀ x∈Ioo (0:ℝ) 1,f x<g x) :
    (∫ x in Ioo (0:ℝ) 1,f x)<∫ x in Ioo (0:ℝ) 1,g x := by
  have hpos : 0<∫ x in Ioo (0:ℝ) 1,g x-f x := by
    rw [integral_pos_iff_support_of_nonneg_ae ((ae_restrict_mem measurableSet_Ioo).mono fun x hx ↦ sub_nonneg.mpr (h x hx).le) (hg.sub hf)]
    have hsub : Ioo (0:ℝ) 1⊆Function.support (fun x ↦ g x-f x) := fun x hx ↦ sub_ne_zero.mpr (h x hx).ne'
    have hm : 0<(volume.restrict (Ioo (0:ℝ) 1)) (Ioo 0 1) := by
      rw [Measure.restrict_apply measurableSet_Ioo,inter_self,Real.volume_Ioo]; simp
    exact hm.trans_le (measure_mono hsub)
  rw [integral_sub hg hf] at hpos
  linarith

theorem beta_difference_sign {a : ℝ} (ha : 0<a) :
    (1<a→0<1/(2*a)+beta (2*a) a-beta a a) ∧
    (a<1→1/(2*a)+beta (2*a) a-beta a a<0) := by
  constructor
  · intro h
    have H := integral_strict (diff_integrable ha) (base_integrable ha) (fun x hx ↦ by
      unfold diff
      have hp : (1-x)^(a-1)<1 := rpow_lt_one (by linarith [hx.2]) (by linarith [hx.1]) (sub_pos.mpr h)
      simpa using mul_lt_mul_of_pos_left hp (base_pos ha hx))
    rw [integral_diff ha,integral_base ha] at H
    linarith
  · intro h
    have H := integral_strict (base_integrable ha) (diff_integrable ha) (fun x hx ↦ by
      unfold diff
      have hp : 1<(1-x)^(a-1) := one_lt_rpow_of_pos_of_lt_one_of_neg (by linarith [hx.2]) (by linarith [hx.1]) (sub_neg.mpr h)
      simpa using mul_lt_mul_of_pos_left hp (base_pos ha hx))
    rw [integral_base ha,integral_diff ha] at H
    linarith

/-- The held shape separates exactly at the Laplace seam. This uses
the beta integral difference, not a numerical inequality for Gamma ratios. -/
theorem drift_sign {v b : ℝ} (hv : 0<v) (hb : 0<b) :
    (v<1→0<drift v b) ∧ (1<v→drift v b<0) := by
  let a := 1/v
  let A := Gamma a
  let B := Gamma (2*a)
  let C := Gamma (3*a)
  have ha : 0<a := div_pos one_pos hv
  have hA : 0<A := Gamma_pos_of_pos ha
  have hB : 0<B := Gamma_pos_of_pos (by dsimp [a]; positivity)
  have hC : 0<C := Gamma_pos_of_pos (by dsimp [a]; positivity)
  have hG := SgedHalfHeldChart.gap_pos hv
  have hh : SgedRegular.halfMoment v=B/A := by unfold SgedRegular.halfMoment UnivariateML.TwoPieceSGED.halfMoment A B a; congr 2 <;> ring
  have hs : SgedRegular.secondMoment v=C/A := by unfold SgedRegular.secondMoment A C a; congr 2 <;> ring
  have hgap : 0<A*C-B^2 := by
    unfold SgedHalfHeldChart.gap at hG
    rw [hh,hs] at hG
    have H := mul_pos hG (sq_pos_of_pos hA)
    field_simp [hA.ne'] at H
    nlinarith
  have hBeta1 : beta a a=A^2/B := by unfold beta A B; rw [show a+a=2*a by ring]; ring
  have hBeta2 : beta (2*a) a=B*A/C := by unfold beta A B C; rw [show 2*a+a=3*a by ring]
  have hDrift : drift v b=(1/(2*a)+beta (2*a) a-beta a a)*(B*C/(A*(A*C-B^2))) := by
    rw [hBeta1,hBeta2]
    unfold drift jPrime HalfFaceHeldGeometry.slope peak SgedHalfHeldChart.gap
    rw [hh,hs,show 1+1/v=a+1 by unfold a; ring,Gamma_add_one ha.ne']
    change b*((B/A)*(C/A)/(2*(C/A-(B/A)^2)))*(b*(a*A))⁻¹-1=_
    field_simp [hb.ne',ha.ne',hA.ne',hB.ne',hC.ne',hgap.ne',
      show C/A-(B/A)^2≠0 by unfold SgedHalfHeldChart.gap at hG; rw [hh,hs] at hG; exact hG.ne']
    <;> ring
  have hfactor : 0<B*C/(A*(A*C-B^2)) := by positivity
  rw [hDrift]
  obtain ⟨h1,h2⟩ := beta_difference_sign ha
  exact ⟨fun h ↦ mul_pos (h1 ((lt_div_iff₀ hv).mpr (by linarith))) hfactor,
    fun h ↦ mul_neg_of_neg_of_pos (h2 ((div_lt_iff₀ hv).mpr (by linarith))) hfactor⟩

#print axioms drift_sign
end Asymptotics.HalfHeldDriftSign
end
