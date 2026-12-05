module
public import Asymptotics.Families.Twopiece4GedMarkProfile
public import Asymptotics.Families.Twopiece3SgedUniformChart
public import Mathlib.Probability.Distributions.Bernoulli
public import Asymptotics.Threshold.Uniform
import TauCeti.Probability.Distributions.Exponential.Basic
import all Asymptotics.Threshold.Uniform

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.Twopiece4SgedMarkedUniform
open Threshold TauCeti.Probability

/-- A one-sided uniform radius gives exactly exponential logarithmic
marks. This works for the surviving portion on either side of an
arbitrary fixed skew join. -/
theorem oneSide_mark_law {a b N : ℝ} (hab : a<b) (hN : 0<N) :
    (uniformLaw a b).map (fun x ↦ -N*log ((x-a)/(b-a)))=expMeasure (1/N) := by
  let U := uniformLaw a b
  let f (x : ℝ) := -N*log ((x-a)/(b-a))
  have hf : Measurable f := by unfold f; fun_prop
  let _ : IsProbabilityMeasure U := uniformLaw_probability hab
  let _ : IsProbabilityMeasure (expMeasure (1/N)) := isProbabilityMeasure_expMeasure (one_div_pos.mpr hN)
  let _ : IsProbabilityMeasure (U.map f) := (Measure.isProbabilityMeasure_map_iff hf.aemeasurable).2 inferInstance
  have hs : ∀ᵐ x ∂U,x∈Ioo a b := by
    rw [ae_iff]
    change U (Ioo a b)ᶜ=0
    unfold U uniformLaw
    rw [smul_apply,Measure.restrict_apply measurableSet_Ioo.compl,compl_inter_self,measure_empty,smul_zero]
  have htail (t : ℝ) : (U.map f) (Ioi t)=(expMeasure (1/N)) (Ioi t) := by
    rw [Measure.map_apply hf measurableSet_Ioi,measure_Ioi_expMeasure (one_div_pos.mpr hN)]
    let r := (b-a)*exp (-t/N)
    have hr : 0<r := mul_pos (sub_pos.mpr hab) (exp_pos _)
    have he : f ⁻¹' Ioi t =ᵐ[U] Ioo a (a+r) := by
      filter_upwards [hs] with x hx
      have hpos : 0<(x-a)/(b-a) := div_pos (sub_pos.mpr hx.1) (sub_pos.mpr hab)
      change t< -N*log ((x-a)/(b-a)) ↔ a<x ∧ x<a+r
      have hlog : log ((x-a)/(b-a))< -t/N ↔ (x-a)/(b-a)<exp (-t/N) := by
        rw [← log_lt_log_iff hpos (exp_pos _),log_exp]
      constructor
      · intro h
        have h1 := (div_lt_iff₀ (sub_pos.mpr hab)).1 (hlog.mp ((lt_div_iff₀ hN).2 (by nlinarith)))
        exact ⟨hx.1,by dsimp [r]; linarith only [h1,show exp (-t/N)*(b-a)=(b-a)*exp (-t/N) by ring]⟩
      · intro h
        have hh := hlog.mpr ((div_lt_iff₀ (sub_pos.mpr hab)).2 (by
          dsimp [r] at h
          linarith only [h.2,show exp (-t/N)*(b-a)=(b-a)*exp (-t/N) by ring]))
        nlinarith only [(lt_div_iff₀ hN).mp hh]
    rw [measure_congr he]
    by_cases ht : 0≤t
    · rw [ite_eq_left ht]
      have hle : r≤b-a := by
        dsimp [r]
        simpa using mul_le_mul_of_nonneg_left
          (exp_le_one_iff.mpr (div_nonpos_of_nonpos_of_nonneg (neg_nonpos.mpr ht) hN.le)) (sub_nonneg.mpr hab.le)
      unfold U uniformLaw
      rw [smul_apply,Measure.restrict_apply measurableSet_Ioo,
        inter_eq_self_of_subset_left (Ioo_subset_Ioo le_rfl (by linarith)),Real.volume_Ioo,
        add_sub_cancel_left,smul_eq_mul,mul_comm,← div_eq_mul_inv,
        ← ENNReal.ofReal_div_of_pos (sub_pos.mpr hab)]
      congr 1
      dsimp [r]
      field_simp [(sub_ne_zero.mpr hab.ne.symm),hN.ne']
    · rw [ite_eq_right ht,ENNReal.ofReal_one]
      have hle : b-a≤r := by
        dsimp [r]
        simpa using mul_le_mul_of_nonneg_left
          (one_le_exp_iff.mpr (div_nonneg (by linarith) hN.le)) (sub_nonneg.mpr hab.le)
      unfold U uniformLaw
      rw [smul_apply,Measure.restrict_apply measurableSet_Ioo,
        inter_eq_self_of_subset_right (Ioo_subset_Ioo le_rfl (by linarith)),Real.volume_Ioo,smul_eq_mul]
      exact ENNReal.inv_mul_cancel (by simp [hab]) ENNReal.ofReal_ne_top
  apply Measure.ext_of_Iic
  intro t
  rw [← compl_Ioi,measure_compl measurableSet_Ioi (measure_ne_top _ _),
    measure_compl measurableSet_Ioi (measure_ne_top _ _),htail]
  change (U.map f) univ - (expMeasure (1/N)) (Ioi t) = (expMeasure (1/N)) univ - (expMeasure (1/N)) (Ioi t)
  rw [measure_univ,measure_univ]

theorem reflected_uniform {a b : ℝ} (_hab : a<b) :
    (uniformLaw a b).map (fun x ↦ a+b-x)=uniformLaw a b := by
  have hm : Measurable (fun x : ℝ ↦ a+b-x) := by fun_prop
  have hP : MeasurePreserving (fun x : ℝ ↦ a+b-x) volume volume :=
    (volume:Measure ℝ).measurePreserving_sub_left (a+b)
  unfold uniformLaw
  rw [Measure.map_smul _ hm.aemeasurable]
  congr 1
  ext S hS
  rw [Measure.map_apply hm hS,Measure.restrict_apply (hm hS),Measure.restrict_apply hS]
  have he : (fun x : ℝ ↦ a+b-x) ⁻¹' (S∩Ioo a b)=
      (fun x : ℝ ↦ a+b-x) ⁻¹' S∩Ioo a b := by
    ext x
    simp only [Set.mem_preimage,Set.mem_inter_iff,Set.mem_Ioo]
    constructor <;> intro h <;> exact ⟨h.1,by constructor <;> linarith [h.2.1,h.2.2]⟩
  rw [← he,← Measure.map_apply hm (hS.inter measurableSet_Ioo),hP.map_eq]

theorem reflected_mark_law {a b N : ℝ} (hab : a<b) (hN : 0<N) :
    (uniformLaw a b).map (fun x ↦ -N*log ((b-x)/(b-a)))=expMeasure (1/N) := by
  have hm : Measurable (fun x : ℝ ↦ -N*log ((x-a)/(b-a))) := by fun_prop
  have he : (fun x : ℝ ↦ -N*log ((b-x)/(b-a)))=
      (fun x : ℝ ↦ -N*log ((x-a)/(b-a))) ∘ (fun x : ℝ ↦ a+b-x) := by
    ext x
    simp only [Function.comp_apply]
    congr 3
    ring
  rw [he,← Measure.map_map hm (by fun_prop),reflected_uniform hab,oneSide_mark_law hab hN]


theorem uniform_on_support {a b : ℝ} (_hab : a<b) :
    ∀ᵐ x ∂uniformLaw a b,x∈Ioo a b := by
  rw [ae_iff]
  change uniformLaw a b (Ioo a b)ᶜ=0
  unfold uniformLaw
  rw [smul_apply,Measure.restrict_apply measurableSet_Ioo.compl,compl_inter_self,measure_empty,smul_zero]

theorem uniform_split {a c b : ℝ} (hac : a<c) (hcb : c<b) :
    uniformLaw a b=ENNReal.ofReal ((c-a)/(b-a)) • uniformLaw a c+
      ENNReal.ofReal ((b-c)/(b-a)) • uniformLaw c b := by
  have hab := hac.trans hcb
  have hL : ENNReal.ofReal ((c-a)/(b-a))*(ENNReal.ofReal (c-a))⁻¹=(ENNReal.ofReal (b-a))⁻¹ := by
    rw [ENNReal.ofReal_div_of_pos (sub_pos.mpr hab),div_eq_mul_inv,mul_comm (ENNReal.ofReal (c-a)),
      mul_assoc,ENNReal.mul_inv_cancel (by simp [hac]) ENNReal.ofReal_ne_top,mul_one]
  have hR : ENNReal.ofReal ((b-c)/(b-a))*(ENNReal.ofReal (b-c))⁻¹=(ENNReal.ofReal (b-a))⁻¹ := by
    rw [ENNReal.ofReal_div_of_pos (sub_pos.mpr hab),div_eq_mul_inv,mul_comm (ENNReal.ofReal (b-c)),
      mul_assoc,ENNReal.mul_inv_cancel (by simp [hcb]) ENNReal.ofReal_ne_top,mul_one]
  unfold uniformLaw
  rw [smul_smul,smul_smul,hL,hR,← smul_add]
  congr 1
  have he : Ioo a b=ᵐ[(volume:Measure ℝ)] Ioo a c∪Ioo c b := by
    filter_upwards [(volume:Measure ℝ).ae_ne c] with x hx
    change (a<x ∧ x<b) ↔ (a<x ∧ x<c) ∨ (c<x ∧ x<b)
    constructor
    · intro h
      rcases lt_or_gt_of_ne hx with h'|h'
      · exact Or.inl ⟨h.1,h'⟩
      · exact Or.inr ⟨h',h.2⟩
    · rintro (h|h)
      · exact ⟨h.1,h.2.trans hcb⟩
      · exact ⟨hac.trans h.1,h.2⟩
  have hd : Disjoint (Ioo a c) (Ioo c b) := Set.disjoint_left.mpr fun x hx hy ↦ hx.2.not_ge hy.1.le
  rw [Measure.restrict_congr_set he,Measure.restrict_union hd measurableSet_Ioo]

/-- Positive skew-width split, with true meaning left edge. -/
noncomputable def signLaw (w : ℝ) : Measure Bool :=
  ENNReal.ofReal w • Measure.dirac true+ENNReal.ofReal (1-w) • Measure.dirac false

theorem signLaw_probability {w : ℝ} (hw : w∈Icc (0:ℝ) 1) :
    IsProbabilityMeasure (signLaw w) := by
  constructor
  rw [signLaw,add_apply,smul_apply,smul_apply,Measure.dirac_apply_of_mem (mem_univ true),
    Measure.dirac_apply_of_mem (mem_univ false),smul_eq_mul,smul_eq_mul,mul_one,mul_one,
    ← ENNReal.ofReal_add hw.1 (sub_nonneg.mpr hw.2)]
  simp

noncomputable def signedMark (a c b N x : ℝ) : Bool×ℝ := by
  classical
  exact if x<c then (true,-N*log ((c-x)/(c-a))) else (false,-N*log ((x-c)/(b-c)))

theorem signedMark_measurable (a c b N : ℝ) : Measurable (signedMark a c b N) := by
  unfold signedMark
  apply Measurable.ite (measurableSet_lt measurable_id measurable_const)
  · exact measurable_const.prodMk (by fun_prop)
  · exact measurable_const.prodMk (by fun_prop)

/-- Exact product law of side labels and logarithmic radial marks
under the uniform truth. The rare-arrival representation therefore
does not discard the skew-width ratio, even in a moving-join fit. -/
theorem signedMark_law {a c b N : ℝ} (hac : a<c) (hcb : c<b) (hN : 0<N) :
    (uniformLaw a b).map (signedMark a c b N)=
      (signLaw ((c-a)/(b-a))).prod (expMeasure (1/N)) := by
  have hab := hac.trans hcb
  let w := (c-a)/(b-a)
  have hw : w∈Icc (0:ℝ) 1 :=
    ⟨div_nonneg (sub_nonneg.mpr hac.le) (sub_nonneg.mpr hab.le),(div_le_one (sub_pos.mpr hab)).2 (by linarith)⟩
  let _ := isProbabilityMeasure_expMeasure (one_div_pos.mpr hN)
  have hL : (uniformLaw a c).map (signedMark a c b N)=(Measure.dirac true).prod (expMeasure (1/N)) := by
    have he : signedMark a c b N=ᵐ[uniformLaw a c] fun x ↦ (true,-N*log ((c-x)/(c-a))) := by
      filter_upwards [uniform_on_support hac] with x hx
      simp [signedMark,hx.2]
    rw [Measure.map_congr he,Measure.dirac_prod,← reflected_mark_law hac hN]
    rw [Measure.map_map measurable_prodMk_left (by fun_prop)]
    rfl
  have hR : (uniformLaw c b).map (signedMark a c b N)=(Measure.dirac false).prod (expMeasure (1/N)) := by
    have he : signedMark a c b N=ᵐ[uniformLaw c b] fun x ↦ (false,-N*log ((x-c)/(b-c))) := by
      filter_upwards [uniform_on_support hcb] with x hx
      simp [signedMark,not_lt_of_ge hx.1.le]
    rw [Measure.map_congr he,Measure.dirac_prod,← oneSide_mark_law hcb hN]
    rw [Measure.map_map measurable_prodMk_left (by fun_prop)]
    rfl
  rw [uniform_split hac hcb,Measure.map_add _ _ (signedMark_measurable _ _ _ _),
    Measure.map_smul _ (signedMark_measurable _ _ _ _).aemeasurable,
    Measure.map_smul _ (signedMark_measurable _ _ _ _).aemeasurable,hL,hR,signLaw,Measure.add_prod,
    Measure.prod_smul_left,Measure.prod_smul_left]
  have he : (b-c)/(b-a)=1-(c-a)/(b-a) := by field_simp [(sub_pos.mpr hab).ne']; ring
  rw [he]

#print axioms signedMark_law
#print axioms oneSide_mark_law
#print axioms reflected_mark_law
end Asymptotics.Twopiece4SgedMarkedUniform
