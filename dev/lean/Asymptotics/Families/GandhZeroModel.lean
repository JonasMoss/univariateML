module

public import Asymptotics.Families.GQuantileTransport
public import Asymptotics.Families.GandhZeroWald
public import UnivariateML.Family.GandhZero
import all UnivariateML.Family.GandhZero
import Mathlib.MeasureTheory.Function.JacobianOneDim

/-!
# The one-sided Tukey distribution with fixed nonzero skew

At h = 0 we extend the density continuously by zero on the wrong side
of the endpoint. The sampling law is the actual Gaussian pushforward.

## Deviations

The standardized density omits the common Gaussian constant.
-/

@[expose] public section

open MeasureTheory ProbabilityTheory Set Filter Topology Real UnivariateML UnivariateML.GQuantile
open Asymptotics.GQuantileTransport Asymptotics.GQuantileWald Asymptotics.GandhZeroWald

namespace Asymptotics.GandhZeroModel

noncomputable section

variable {g : ℝ} {p q : V}

def core (g u : ℝ) := if 0 < u then exp (-((log u/g)^2)/2 - log u) else 0

def pdf (g x : ℝ) (p : V) := core g (1 + g * ((x - p 0) / p 1)) / p 1

theorem core_cont (hg : g ≠ 0) : Continuous (core g) := by
  refine continuous_iff_continuousAt.mpr fun u ↦ ?_
  rcases lt_trichotomy u 0 with hn|rfl|hp
  · apply (continuousAt_const (y := (0:ℝ))).congr
    filter_upwards [gt_mem_nhds hn] with x hx
    simp [core,not_lt.mpr hx.le]
  · have hu : Continuous (fun x : ℝ ↦ exp (2*g^2) * max 0 x) := by fun_prop
    have hc : core g 0 = 0 := by simp [core]
    rw [ContinuousAt,hc]
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds
      (show Tendsto (fun x : ℝ ↦ exp (2*g^2) * max 0 x) (𝓝 0) (𝓝 0) by
        simpa [ContinuousAt] using hu.continuousAt (x := 0))
    · intro x
      unfold core
      split <;> positivity
    intro x
    by_cases hx : 0 < x
    · simp only [core,hx,↓reduceIte,max_eq_right hx.le]
      conv_rhs => rhs; rw [← exp_log hx]
      rw [← exp_add,exp_le_exp]
      have he : log x / g * g = log x := div_mul_cancel₀ _ hg
      linarith [sq_nonneg (log x/g + 2*g)]
    · simp [core,hx,max_eq_left (le_of_not_gt hx)]
  · have hh : ContinuousAt (fun x : ℝ ↦ exp (-((log x/g)^2)/2 - log x)) u :=
      ((((continuousAt_id.log hp.ne').div_const g).pow 2).neg.div_const 2 |>.sub
        (continuousAt_id.log hp.ne')).rexp
    apply hh.congr
    filter_upwards [lt_mem_nhds hp] with x hx
    simp [core,show 0 < x from hx]

theorem cont (hg : g ≠ 0) (x : ℝ) : ContinuousOn (pdf g x) D := by
  have pr (i : Fin 2) : Continuous (fun p : V ↦ p i) :=
    PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) i
  have hs : ∀ p ∈ D, p 1 ≠ 0 := fun p hp ↦ (show 0 < p 1 from hp).ne'
  exact ((core_cont hg).comp_continuousOn (continuousOn_const.add (continuousOn_const.mul
    ((continuous_const.sub (pr 0)).continuousOn.div (pr 1).continuousOn hs)))).div
      (pr 1).continuousOn hs

theorem cont_x (hg : g ≠ 0) (p : V) : Continuous (fun x ↦ pdf g x p) :=
  ((core_cont hg).comp (continuous_const.add (continuous_const.mul
    ((continuous_id.sub continuous_const).div_const _)))).div_const _

theorem nn (g x : ℝ) (hp : p ∈ D) : 0 ≤ pdf g x p := by
  have hs : 0 < p 1 := hp
  unfold pdf core
  split <;> positivity

theorem pdf_eq (hg : g ≠ 0) (hp : p ∈ D) (z : ℝ) :
    pdf g (tform (Gandh.shape g) 0 p z) p =
      exp (score (Gandh.shape g) (p 1) 0 z) := by
  have hs : 0 < p 1 := hp
  have he : 1 + g * ((tform (Gandh.shape g) 0 p z - p 0) / p 1) = exp (g*z) := by
    simp only [tform,forward,Gandh.shape,Gandh.base,hg,↓reduceIte,zero_mul,
      exp_zero,mul_one]
    field_simp
    ring
  rw [pdf,he,core,ite_eq_left (exp_pos _),log_exp,mul_div_cancel_left₀ _ hg]
  simp only [score,jac,Gandh.shape,zero_mul,exp_zero,mul_one,add_zero,
    log_mul hs.ne' (exp_pos _).ne',log_exp]
  rw [show -(z^2)/2 - (log (p 1) + g*z) = -(z^2)/2 - g*z - log (p 1) by ring,
    exp_sub _ (log (p 1)), exp_log hs]

private abbrev T (g : ℝ) (p : V) := tform (Gandh.shape g) 0 p

private theorem derivT (g : ℝ) (p : V) (z : ℝ) :
    HasDerivAt (T g p) (jac (Gandh.shape g) (p 1) 0 z) z :=
  derivative _ _ _ _ (Gandh.deriv_B g z) (Gandh.deriv_L g z)

private theorem contT (g : ℝ) (p : V) : Continuous (T g p) :=
  continuous_iff_continuousAt.mpr fun z ↦ (derivT g p z).continuousAt

private theorem injT (g : ℝ) (hp : p ∈ D) : Function.Injective (T g p) :=
  (Gandh.increasing g (p 0) (show 0 < p 1 from hp) le_rfl).injective

private def density (g : ℝ) (p : V) (x : ℝ) := (sqrt (2*π))⁻¹ * pdf g x p

private theorem change (hg : g ≠ 0) (hp : p ∈ D)
    (u : ℝ → ℝ) (hu : Measurable u) :
    (∫ x, u x ∂law (Gandh.shape g) 0 p) =
      ∫ x in range (T g p), density g p x * u x := by
  have he := integral_image_eq_integral_abs_deriv_smul MeasurableSet.univ
    (fun z _ ↦ (derivT g p z).hasDerivWithinAt) (injT g hp).injOn
    (fun x ↦ density g p x * u x)
  rw [image_univ,setIntegral_univ] at he
  rw [he,law,integral_map (contT g p).measurable.aemeasurable hu.aestronglyMeasurable,
    integral_gaussianReal_eq_integral_smul (by norm_num)]
  apply integral_congr_ae
  refine ae_of_all _ fun z ↦ ?_
  have hj := (Gandh.regular g).positive (show 0 < p 1 from hp) (le_refl (0:ℝ)) z
  simp only [T,density,abs_of_pos hj,pdf_eq hg hp,score,exp_sub,exp_log hj,
    smul_eq_mul,gaussianPDFReal_def,NNReal.coe_one,mul_one,sub_zero]
  field_simp

private theorem normal (hg : g ≠ 0) (hp : p ∈ D) : (∫ x, density g p x) = 1 := by
  have h := change hg hp (fun _ ↦ 1) measurable_const
  have hpr : IsProbabilityMeasure (law (Gandh.shape g) 0 p) :=
    (Measure.isProbabilityMeasure_map_iff (contT g p).measurable.aemeasurable).mpr inferInstance
  simp only [integral_const,probReal_univ,one_smul,mul_one] at h
  refine Eq.trans ?_ h.symm
  symm
  apply setIntegral_eq_integral_of_forall_compl_eq_zero
  intro x hx
  have hs : 0 < p 1 := hp
  have hn : ¬ 0 < 1 + g * ((x - p 0) / p 1) := by
    intro hh
    apply hx
    apply GandhZero.inverse hs
    have hu := mul_pos hh hs
    rw [add_mul,mul_assoc,div_mul_cancel₀ _ hs.ne',one_mul] at hu
    exact hu
  simp [density,pdf,core,hn]

private theorem mass (hg : g ≠ 0) (hp : p ∈ D) (hq : q ∈ D) :
    Integrable (fun x ↦ ratio (pdf g) p x q) (law (Gandh.shape g) 0 p) ∧
      (∫ x, ratio (pdf g) p x q ∂law (Gandh.shape g) 0 p) ≤ 1 := by
  let ν := law (Gandh.shape g) 0 p
  let r := fun x ↦ ratio (pdf g) p x q
  have hpr : IsProbabilityMeasure ν :=
    (Measure.isProbabilityMeasure_map_iff (contT g p).measurable.aemeasurable).mpr inferInstance
  have hi (a : V) (ha : a ∈ D) : Integrable (density g a) := by
    by_contra hn
    exact zero_ne_one ((integral_undef hn).symm.trans (normal hg ha))
  have hr : Measurable r := Measurable.ite
    (measurableSet_lt measurable_const (cont_x hg p).measurable)
    ((cont_x hg q).measurable.div (cont_x hg p).measurable) measurable_const
  have hh (x : ℝ) (hx : x ∈ range (T g p)) : density g p x * r x = density g q x := by
    obtain ⟨z,rfl⟩ := hx
    have hpos : 0 < pdf g (T g p z) p := by rw [T,pdf_eq hg hp]; positivity
    unfold density r ratio
    rw [ite_eq_left hpos,mul_assoc,mul_div_cancel₀ _ hpos.ne']
  have hm : MeasurableSet (range (T g p)) :=
    by
      have he : range (T g p) = {x | 0 < p 1 + g * (x - p 0)} := by
        ext x
        exact ⟨fun ⟨_,hz⟩ ↦ GandhZero.support hp hz,GandhZero.inverse hp⟩
      rw [he]
      exact measurableSet_lt measurable_const (by fun_prop)
  have hn : 0 ≤ᵐ[volume] density g q :=
    ae_of_all _ fun x ↦ mul_nonneg (by positivity) (nn g x hq)
  constructor
  · have hpos : 0 < ∫ x, r x + 1 ∂ν := by
      rw [change hg hp _ (hr.add_const _)]
      have he : (∫ x in range (T g p), density g p x) = 1 := by
        have h := change hg hp (fun _ ↦ 1) measurable_const
        change (∫ _ : ℝ, (1:ℝ) ∂ν) = _ at h
        simpa using h.symm
      have hh' : ∀ x ∈ range (T g p), density g p x * (r x + 1) =
          density g q x + density g p x :=
        fun x hx ↦ by rw [mul_add,hh x hx,mul_one]
      rw [setIntegral_congr_fun hm (fun _ hx ↦ hh' _ hx),integral_add (hi q hq).integrableOn
        (hi p hp).integrableOn,he]
      exact add_pos_of_nonneg_of_pos (integral_nonneg_of_ae (ae_restrict_of_ae hn)) zero_lt_one
    have hri : Integrable (fun x ↦ r x + 1) ν := by
      by_contra hne
      exact hpos.ne' (integral_undef hne)
    exact (hri.sub (integrable_const (1:ℝ))).congr (ae_of_all _ fun x ↦ add_sub_cancel_right _ _)
  · rw [change hg hp _ hr,setIntegral_congr_fun hm (fun _ hx ↦ hh _ hx)]
    exact (setIntegral_le_integral (hi q hq) hn).trans_eq (normal hg hq)

theorem positive_iff (_hg : g ≠ 0) (hp : p ∈ D) (x : ℝ) :
    0 < pdf g x p ↔ g * p 0 - p 1 < g * x := by
  have hs : 0 < p 1 := hp
  rw [pdf,lt_div_iff₀ hs,zero_mul]
  unfold core
  split
  · rename_i h
    have hu := mul_pos h hs
    rw [add_mul,mul_assoc,div_mul_cancel₀ _ hs.ne',one_mul] at hu
    exact iff_of_true (exp_pos _) (by linarith)
  · rename_i h
    refine iff_of_false (lt_irrefl _) (fun he ↦ h ?_)
    apply pos_of_mul_pos_left _ hs.le
    rw [add_mul,mul_assoc,div_mul_cancel₀ _ hs.ne',one_mul]
    linarith

private theorem unique (hg : g ≠ 0) (hp : p ∈ D) (hq : q ∈ D)
    (he : ∀ᵐ x ∂law (Gandh.shape g) 0 p, pdf g x q = pdf g x p) : q = p := by
  have ha := ae_of_ae_map (contT g p).measurable.aemeasurable he
  have hh : (fun z ↦ pdf g (T g p z) q) =ᵐ[volume] (fun z ↦ pdf g (T g p z) p) :=
    (gaussianReal_absolutelyContinuous' 0 one_ne_zero).ae_eq ha
  have hc (a : V) : Continuous (fun z ↦ pdf g (T g p z) a) :=
    (cont_x hg a).comp (contT g p)
  have eq := Measure.eq_of_ae_eq hh (hc q) (hc p)
  let A := g*p 0 - p 1
  let B := g*q 0 - q 1
  have hi (x : ℝ) (hx : A < g*x) : pdf g x q = pdf g x p := by
    obtain ⟨z,hz⟩ := GandhZero.inverse (g := g) (μ := p 0) (σ := p 1) hp
      (x := x) (by unfold A at hx; linarith)
    rw [← hz]
    exact congrFun eq z
  have hm (u : ℝ) (hu : A ≤ u) : pdf g (u/g) q = pdf g (u/g) p := by
    have ht : Continuous (fun u : ℝ ↦ u/g) := continuous_id.div_const _
    have hs : IsClosed {u : ℝ | pdf g (u/g) q = pdf g (u/g) p} :=
      isClosed_eq ((cont_x hg q).comp ht) ((cont_x hg p).comp ht)
    apply closure_minimal (s := Ioi A) _ hs
    · rwa [closure_Ioi,mem_Ici]
    · intro v hv
      exact hi _ (by rwa [mul_div_cancel₀ _ hg])
  have hb : A = B := by
    have hu (u : ℝ) (hu : A ≤ u) : B < u ↔ A < u := by
      have e := (positive_iff hg hq (u/g)).symm
      rw [hm u hu,positive_iff hg hp,mul_div_cancel₀ _ hg] at e
      exact e
    rcases lt_trichotomy A B with h|h|h
    · exact False.elim ((lt_irrefl _) ((hu B h.le).mpr h))
    · exact h
    · exact False.elim ((lt_irrefl _) ((hu A le_rfl).mp h))
  have hs : 0 < p 1 := hp
  obtain ⟨z,hz⟩ := GandhZero.inverse (g := g) (μ := q 0) (σ := q 1) hq
    (x := p 0) (by unfold A B at hb; linarith)
  have hj : jac (Gandh.shape g) (q 1) 0 z = p 1 := by
    simp only [forward,Gandh.shape,Gandh.base,hg,↓reduceIte,zero_mul,exp_zero,mul_one] at hz
    field_simp at hz
    simp only [jac,Gandh.shape,zero_mul,exp_zero,mul_one,add_zero]
    unfold A B at hb
    linarith
  have heq := pdf_eq hg hq z
  change pdf g (forward _ _ _ _ z) q = _ at heq
  rw [hz,hi _ (by unfold A; linarith),score,hj] at heq
  have hc0 := pdf_eq hg hp 0
  have ht0 : tform (Gandh.shape g) 0 p 0 = p 0 := by
    simp [tform,forward,(Gandh.regular g).center]
  rw [ht0,score,jac,(Gandh.regular g).center,(Gandh.regular g).slope] at hc0
  rw [hc0,exp_eq_exp] at heq
  simp only [zero_mul,exp_zero,mul_one,add_zero] at heq
  have h0 : z = 0 := by nlinarith
  rw [h0] at hz
  simp only [forward,(Gandh.regular g).center,mul_zero,add_zero] at hz
  ext i
  fin_cases i
  · exact hz
  · change q 1 = p 1
    unfold A B at hb
    rw [hz] at hb
    linarith

def constantC (g : ℝ) := 2 * log 2 + (2 + 3*|g|)^2/2

private theorem bound (hg : g ≠ 0) (x : ℝ) (hq : q ∈ D) :
    pdf g x q ≤ exp (L (fun y ↦ constantC g - 2 * log (1 + |y|)) x q) := by
  by_cases hx : 0 < pdf g x q
  · have hx' := (positive_iff hg hq x).mp hx
    obtain ⟨z,rfl⟩ := GandhZero.inverse (g := g) (μ := q 0) (σ := q 1) hq
      (x := x) (by linarith)
    have hs : 0 < q 1 := hq
    have he : (forward (Gandh.shape g) (q 0) (q 1) 0 z - q 0) / q 1 = Gandh.base g z := by
      simp [forward,Gandh.shape,hs.ne']
    have hl : log (1 + |Gandh.base g z|) ≤ log 2 + (1+|g|)*|z| := by
      rw [log_le_iff_le_exp (by positivity),exp_add,exp_log (by norm_num : (0:ℝ) < 2)]
      linarith [GandhZero.growth g z,one_le_exp_iff.mpr
        (by positivity : (0:ℝ) ≤ (1+|g|)*|z|)]
    change pdf g (tform (Gandh.shape g) 0 q z) q ≤ _
    rw [pdf_eq hg hq,exp_le_exp,L,he]
    simp only [score,jac,Gandh.shape,zero_mul,exp_zero,mul_one,add_zero,
      log_mul hs.ne' (exp_pos _).ne',log_exp,constantC]
    have hu := neg_le_abs (g*z)
    rw [abs_mul] at hu
    linarith [sq_nonneg (|z| - (2 + 3*|g|)),sq_abs z]
  · exact (le_of_not_gt hx).trans (exp_pos _).le

private theorem entropy (hg : g ≠ 0) (hp : p ∈ D) :
    Integrable (fun x ↦ log (pdf g x p)) (law (Gandh.shape g) 0 p) := by
  have hs : 0 < p 1 := hp
  have hm := (cont_x hg p).measurable.log
  rw [law,integrable_map_measure hm.aestronglyMeasurable
    (contT g p).measurable.aemeasurable]
  have hi : Integrable (fun z : ℝ ↦ z ^ 2) (gaussianReal 0 1) :=
    (memLp_two_iff_integrable_sq (measurable_id.aestronglyMeasurable)).mp
      (memLp_id_gaussianReal' 2 (by norm_num))
  refine ((integrable_const (|log (p 1)| + g^2)).add hi).mono'
    (hm.comp (contT g p).measurable).aestronglyMeasurable ?_
  refine ae_of_all _ fun z ↦ ?_
  change ‖log (pdf g (tform (Gandh.shape g) 0 p z) p)‖ ≤ |log (p 1)| + g^2 + z^2
  rw [pdf_eq hg hp,log_exp,norm_eq_abs]
  simp only [score,jac,Gandh.shape,zero_mul,exp_zero,mul_one,add_zero,
    log_mul hs.ne' (exp_pos _).ne',log_exp]
  exact abs_le.mpr ⟨by linarith [sq_nonneg (g-z),sq_nonneg g,le_abs_self (log (p 1))],
    by linarith [sq_nonneg (g+z),sq_nonneg g,sq_nonneg z,neg_le_abs (log (p 1))]⟩

theorem model (hg : g ≠ 0) (hp : p ∈ D) :
    Model (pdf g) p (law (Gandh.shape g) 0 p) (constantC g) := by
  refine ⟨?_,?_,entropy hg hp,cont hg,fun q ↦ (cont_x hg q).measurable,
    fun x _ hq ↦ bound hg x hq,fun x _ hq ↦ nn g x hq,fun _ hq ↦ mass hg hp hq,
    fun _ hq ↦ unique hg hp hq⟩
  · intro x
    rw [law,Measure.map_apply (contT g p).measurable (measurableSet_singleton _)]
    by_cases hx : x ∈ range (T g p)
    · obtain ⟨z,rfl⟩ := hx
      rw [show (T g p) ⁻¹' {T g p z} = {z} by ext y; exact (injT g hp).eq_iff]
      exact gaussianReal_absolutelyContinuous 0 one_ne_zero (measure_singleton _)
    · have he : T g p ⁻¹' {x} = ∅ := by
        ext z
        exact iff_of_false (fun h ↦ hx ⟨z,h⟩) (notMem_empty _)
      rw [he,measure_empty]
  · rw [law,ae_map_iff (contT g p).measurable.aemeasurable
      (measurableSet_lt measurable_const (cont_x hg p).measurable)]
    exact ae_of_all _ fun z ↦ by rw [pdf_eq hg hp]; positivity

end
end Asymptotics.GandhZeroModel
end
