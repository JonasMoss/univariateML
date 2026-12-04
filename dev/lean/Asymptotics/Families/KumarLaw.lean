module

public import Asymptotics.Families.LocalDensity
public import Asymptotics.Families.KumarProfile
public import Asymptotics.Families.BetaPrimeCommon
import Mathlib.MeasureTheory.Function.JacobianOneDim
import Mathlib.Analysis.SpecialFunctions.Pow.Deriv
import Mathlib.Analysis.SpecialFunctions.ImproperIntegrals
import Mathlib.Probability.Moments.IntegrableExpMul

set_option linter.style.header false

@[expose] public section

open Set Real MeasureTheory Filter Topology ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.Kumar

noncomputable section

abbrev Parameter := EuclideanSpace ℝ (Fin 2)

def domain : Set Parameter := {p | 0 < p 0 ∧ 0 < p 1}

def base (a z : ℝ) : ℝ := 1 - exp (-(a * exp z))

def logDensity (z : ℝ) (p : Parameter) : ℝ :=
  log (p 0) + log (p 1) - p 0 * exp z + (p 1 - 1)*log (base (p 0) z) + z

abbrev law (p : Parameter) := LocalDensity.law logDensity p

theorem base_pos {a : ℝ} (ha : 0 < a) (z : ℝ) : 0 < base a z :=
  sub_pos.mpr (exp_lt_one_iff.mpr (neg_neg_of_pos (mul_pos ha (exp_pos z))))

theorem base_lt_one (a z : ℝ) : base a z < 1 := sub_lt_self _ (exp_pos _)

theorem continuous_logDensity (p : Parameter) : Continuous (logDensity · p) := by
  unfold logDensity base
  by_cases ha : p 0 = 0
  · simp [ha]; fun_prop
  · fun_prop (disch := intro z; exact sub_ne_zero.mpr (fun h ↦
      ha ((mul_eq_zero.mp (neg_eq_zero.mp (exp_injective (h.symm.trans exp_zero.symm)))).resolve_right (exp_ne_zero _))))

theorem density_normalized {p : Parameter} (hp : p ∈ domain) :
    (∫⁻ z, ENNReal.ofReal (exp (logDensity z p))) = 1 := by
  let u (z : ℝ) := (base (p 0) z) ^ (p 1)
  have hu (z : ℝ) : 0 < u z := rpow_pos_of_pos (base_pos hp.1 z) _
  have hv (z : ℝ) : u z < 1 :=
    rpow_lt_one (base_pos hp.1 z).le (base_lt_one _ _) hp.2
  have hder (z : ℝ) : HasDerivWithinAt u (exp (logDensity z p)) univ z := by
    have h := (((hasDerivAt_exp z).const_mul (p 0)).neg.exp.const_sub 1)
    have h' := h.rpow_const (p := p 1) (Or.inl (base_pos hp.1 z).ne')
    apply HasDerivAt.hasDerivWithinAt
    refine h'.congr_deriv ?_
    unfold logDensity
    rw [exp_add,exp_add,exp_sub,exp_add,exp_log hp.1,exp_log hp.2,
      ← mul_comm (log (base (p 0) z)) (p 1-1)]
    rw [← rpow_def_of_pos (base_pos hp.1 z)]
    change -(exp (-(p 0*exp z)) * -(p 0*exp z))*p 1*(base (p 0) z)^(p 1-1) = _
    rw [exp_neg]
    ring
  have hi : InjOn u univ := by
    intro x _ y _ h
    have h1 := rpow_left_injOn hp.2.ne' (show 0 ≤ base (p 0) x from (base_pos hp.1 x).le)
      (show 0 ≤ base (p 0) y from (base_pos hp.1 y).le) h
    unfold base at h1
    have hn := exp_injective (sub_right_inj.mp h1)
    exact exp_injective (mul_left_cancel₀ hp.1.ne' (neg_inj.mp hn))
  have hr : u '' univ = Ioo 0 1 := by
    ext w
    constructor
    · rintro ⟨z,_,rfl⟩
      exact ⟨hu z,hv z⟩
    · intro hw
      let v := w ^ (p 1)⁻¹
      have hv0 : 0 < v := rpow_pos_of_pos hw.1 _
      have hv1 : v < 1 := rpow_lt_one hw.1.le hw.2 (inv_pos.mpr hp.2)
      have hq : 0 < -log (1-v) / p 0 :=
        div_pos (neg_pos.mpr (log_neg (sub_pos.mpr hv1) (sub_lt_self _ hv0))) hp.1
      refine ⟨log (-log (1-v) / p 0),mem_univ _,?_⟩
      change (1-exp (-(p 0 * exp (log (-log (1-v)/p 0))))) ^ p 1 = w
      rw [exp_log hq, mul_div_cancel₀ _ hp.1.ne',neg_neg,exp_log (sub_pos.mpr hv1),
        sub_sub_cancel, show v ^ p 1 = w by
          dsimp [v]; rw [← rpow_mul hw.1.le,inv_mul_cancel₀ hp.2.ne',rpow_one]]
  have h := lintegral_image_eq_lintegral_abs_deriv_mul MeasurableSet.univ
    (fun z _ ↦ hder z) hi (fun _ ↦ 1)
  rw [hr,Measure.restrict_univ] at h
  simpa [abs_of_pos (exp_pos _), Real.volume_Ioo] using h.symm

theorem law_isProbabilityMeasure {p : Parameter} (hp : p ∈ domain) :
    IsProbabilityMeasure (law p) := by
  constructor
  change (volume.withDensity (fun z ↦ ENNReal.ofReal (exp (logDensity z p)))) univ = 1
  rw [withDensity_apply _ MeasurableSet.univ,Measure.restrict_univ]
  exact density_normalized hp

theorem base_comparison {a : ℝ} (ha : 0 < a) (z : ℝ) :
    a*exp z/(1+a*exp z) ≤ base a z ∧ base a z ≤ a*exp z := by
  let r := a*exp z
  have hr : 0 < r := mul_pos ha (exp_pos z)
  change r/(1+r) ≤ 1-exp (-r) ∧ 1-exp (-r) ≤ r
  constructor
  · rw [exp_neg]
    have h := add_one_le_exp r
    have hh := one_div_le_one_div_of_le (show 0 < 1+r by positivity)
      (show 1+r ≤ exp r by linarith)
    rw [← one_div] at *
    have he : r/(1+r) = 1-1/(1+r) := by field_simp <;> ring
    rw [he]
    linarith
  · linarith [add_one_le_exp (-r)]

theorem log_base_bounds {a : ℝ} (ha : 0 < a) (z : ℝ) :
    0 ≤ -log (base a z) ∧ -log (base a z) ≤
      |z| + log (1+a⁻¹) := by
  have h1 := base_pos ha z
  have h2 := base_lt_one a z
  have hb := (base_comparison ha z).1
  have hc : 0 < a*exp z/(1+a*exp z) := by positivity
  have he := log_le_log hc hb
  have hh : -(log (a*exp z/(1+a*exp z))) = log (1+a⁻¹*exp (-z)) := by
    rw [← log_inv]
    congr 1
    rw [exp_neg]
    field_simp <;> ring
  rw [← neg_le_neg_iff,hh] at he
  have h3 : 1 + a⁻¹*exp (-z) ≤ exp |z| *(1+a⁻¹) := by
    have h4 := exp_le_exp.mpr (neg_le_abs z)
    have h5 := one_le_exp_iff.mpr (abs_nonneg z)
    nlinarith [mul_le_mul_of_nonneg_left h4 (inv_pos.mpr ha).le]
  have h4 := log_le_log (show 0 < 1+a⁻¹*exp (-z) by positivity) h3
  rw [log_mul (exp_ne_zero _) (by positivity : 1+a⁻¹ ≠ 0),log_exp] at h4
  exact ⟨neg_nonneg.mpr (log_nonpos h1.le h2.le),he.trans h4⟩


theorem log_base_left {a : ℝ} (ha : 0 < a) {z : ℝ} (hz : z ≤ 0) :
    log a + z - log (1+a) ≤ log (base a z) ∧
      log (base a z) ≤ log a + z := by
  have h := base_comparison ha z
  have h1 := log_le_log (show 0 < a*exp z/(1+a*exp z) by positivity) h.1
  have h2 := log_le_log (base_pos ha z) h.2
  rw [log_div (by positivity) (by positivity),log_mul ha.ne' (exp_ne_zero _),log_exp] at h1
  rw [log_mul ha.ne' (exp_ne_zero _),log_exp] at h2
  have h3 := log_le_log (show 0 < 1+a*exp z by positivity)
    (show 1+a*exp z ≤ 1+a by nlinarith [mul_le_mul_of_nonneg_left (exp_le_one_iff.mpr hz) ha.le])
  exact ⟨by linarith,h2⟩

theorem log_base_right {a : ℝ} (ha : 0 < a) {z : ℝ} (hz : 0 ≤ z) :
    -log (1+a⁻¹) ≤ log (base a z) ∧ log (base a z) ≤ 0 := by
  have h := base_comparison ha z
  have he : a/(1+a) ≤ a*exp z/(1+a*exp z) := by
    apply (div_le_div_iff₀ (by positivity) (by positivity)).mpr
    nlinarith [mul_le_mul_of_nonneg_left (one_le_exp_iff.mpr hz) ha.le]
  have hlog := log_le_log (show 0 < a/(1+a) by positivity) (he.trans h.1)
  have hEq : a/(1+a) = (1+a⁻¹)⁻¹ := by field_simp <;> ring
  rw [hEq,log_inv] at hlog
  exact ⟨hlog,log_nonpos (base_pos ha z).le (base_lt_one _ _).le⟩

theorem tilted_volume_integrable {p : Parameter} (hp : p ∈ domain) {t : ℝ}
    (ht : -p 1 < t) :
    Integrable (fun z ↦ exp (logDensity z p + t*z)) := by
  let a := p 0
  let b := p 1
  have ha : 0 < a := hp.1
  have hb : 0 < b := hp.2
  have hc : 0 ≤ log (1+a) := log_nonneg (by linarith)
  have hd : 0 ≤ log (1+a⁻¹) := log_nonneg (by have := inv_pos.mpr ha; linarith)
  let C := log a+log b+(b-1)*log a+|b-1| *log (1+a)
  let D := log a+log b+|b-1| *log (1+a⁻¹)
  have hleft (z : ℝ) (hz : z ≤ 0) :
      logDensity z p + t*z ≤ C+(b+t)*z := by
    have h := log_base_left ha hz
    have hab : |log (base a z) - (log a+z)| ≤ log (1+a) :=
      abs_le.mpr ⟨by linarith [h.1],by linarith [h.2]⟩
    have hm := mul_le_mul_of_nonneg_left hab (abs_nonneg (b-1))
    have hh := le_abs_self ((b-1)*(log (base a z)-(log a+z)))
    rw [abs_mul] at hh
    unfold logDensity
    change log a+log b-a*exp z+(b-1)*log (base a z)+z+t*z ≤ _
    dsimp [C]
    nlinarith only [hm,hh,mul_pos ha (exp_pos z)]
  have hright (z : ℝ) (hz : 0 ≤ z) :
      logDensity z p+t*z ≤ D-a*exp z+(1+t)*z := by
    have h := log_base_right ha hz
    have hab : |log (base a z)| ≤ log (1+a⁻¹) :=
      abs_le.mpr ⟨h.1, h.2.trans hd⟩
    have hh := le_abs_self ((b-1)*log (base a z))
    rw [abs_mul] at hh
    have hm := mul_le_mul_of_nonneg_left hab (abs_nonneg (b-1))
    unfold logDensity
    change log a+log b-a*exp z+(b-1)*log (base a z)+z+t*z ≤ _
    dsimp [D]
    linarith
  have htail (z : ℝ) (hz : 0 ≤ z) :
      -a*exp z+(1+t)*z ≤ (t+2)^2/(2*a)-z := by
    have hE : z^2/2 ≤ exp z := by
      have h := Real.quadratic_le_exp_of_nonneg hz
      linarith
    have hsq := sq_nonneg (a*z-(t+2))
    have h := mul_le_mul_of_nonneg_left hE ha.le
    have hquad : (t+2)*z - a*exp z ≤ (t+2)^2/(2*a) := by
      apply (le_div_iff₀ (show 0 < 2*a by positivity)).mpr
      nlinarith [mul_nonneg ha.le (show 0 ≤ a*exp z-a*z^2/2 by linarith)]
    linarith
  rw [← integrableOn_univ,← Iic_union_Ioi (a := (0:ℝ)),integrableOn_union]
  constructor
  · apply ((integrableOn_exp_mul_Iic (show 0 < b+t by linarith) 0).const_mul (exp C)).mono'
    · exact (continuous_exp.comp ((continuous_logDensity p).add (continuous_id.const_mul t))).measurable.aestronglyMeasurable
    · filter_upwards [ae_restrict_mem measurableSet_Iic] with z hz
      rw [norm_of_nonneg (exp_pos _).le,← exp_add]
      exact exp_le_exp.mpr (hleft z hz)
  · apply ((integrableOn_exp_mul_Ioi (show (-1:ℝ) < 0 by norm_num) 0).const_mul
      (exp (D+(t+2)^2/(2*a)))).mono'
    · exact (continuous_exp.comp ((continuous_logDensity p).add (continuous_id.const_mul t))).measurable.aestronglyMeasurable
    · filter_upwards [ae_restrict_mem measurableSet_Ioi] with z hz
      rw [norm_of_nonneg (exp_pos _).le,← exp_add]
      apply exp_le_exp.mpr
      have h := hright z hz.le
      linarith [htail z hz.le]


theorem integrable_exp {p : Parameter} (hp : p ∈ domain) {t : ℝ}
    (ht : -p 1 < t) : Integrable (fun z ↦ exp (t*z)) (law p) := by
  change Integrable _ (volume.withDensity (fun z ↦ ENNReal.ofReal (exp (logDensity z p))))
  have hm : Measurable (fun z ↦ ENNReal.ofReal (exp (logDensity z p))) :=
    (continuous_exp.comp (continuous_logDensity p)).measurable.ennreal_ofReal
  rw [integrable_withDensity_iff hm
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp_rw [ENNReal.toReal_ofReal (exp_pos _).le,← exp_add,add_comm (t*_)]
  exact tilted_volume_integrable hp ht

theorem expSet_interior {p : Parameter} (hp : p ∈ domain) :
    (0:ℝ) ∈ interior (integrableExpSet (fun z : ℝ ↦ z) (law p)) := by
  apply interior_mono (s := Ioi (-p 1))
  · intro t ht
    exact integrable_exp hp ht
  · rw [isOpen_Ioi.interior_eq]
    exact neg_lt_zero.mpr hp.2

theorem integrable_obs {p : Parameter} (hp : p ∈ domain) :
    Integrable (fun z : ℝ ↦ z) (law p) :=
  integrable_of_mem_interior_integrableExpSet (expSet_interior hp)

theorem integrable_log_base {p : Parameter} (hp : p ∈ domain) {a : ℝ} (ha : 0 < a) :
    Integrable (fun z ↦ log (base a z)) (law p) := by
  let := law_isProbabilityMeasure hp
  apply ((integrable_obs hp).abs.add (integrable_const (log (1+a⁻¹)))).mono'
  · exact (show Continuous (fun z ↦ log (base a z)) from by
      unfold base; fun_prop (disch := intro z; exact (base_pos ha z).ne')).measurable.aestronglyMeasurable
  · exact ae_of_all _ fun z ↦ by
      rw [Real.norm_eq_abs,abs_of_nonpos (log_nonpos (base_pos ha z).le (base_lt_one _ _).le)]
      exact (log_base_bounds ha z).2

theorem integrable_logDensity {p q : Parameter} (hp : p ∈ domain) (hq : q ∈ domain) :
    Integrable (fun z ↦ logDensity z q) (law p) := by
  let := law_isProbabilityMeasure hp
  have he : Integrable (fun z : ℝ ↦ exp z) (law p) := by
    simpa using integrable_exp hp (t := 1) (by linarith [hp.2])
  exact (((integrable_const (log (q 0)+log (q 1))).sub (he.const_mul (q 0))).add
    ((integrable_log_base hp hq.1).const_mul (q 1-1))).add (integrable_obs hp)


theorem law_volume_ac (p : Parameter) : (volume : Measure ℝ) ≪ law p := by
  apply withDensity_absolutelyContinuous'
    ((continuous_exp.comp (continuous_logDensity p)).measurable.ennreal_ofReal.aemeasurable)
  exact ae_of_all _ fun z ↦ (ENNReal.ofReal_pos.mpr (exp_pos _)).ne'

theorem identifiable {p q : Parameter} (hp : p ∈ domain) (hq : q ∈ domain)
    (he : ∀ z, logDensity z p = logDensity z q) : p = q := by
  have ha : p 0 = q 0 := by
    let C := |log (p 0)+log (p 1)-(log (q 0)+log (q 1))|+
      |p 1-1| * log (1+(p 0)⁻¹)+|q 1-1| * log (1+(q 0)⁻¹)
    by_contra hn
    have hpos : 0 < |p 0-q 0| := abs_pos.mpr (sub_ne_zero.mpr hn)
    obtain ⟨z,hz,hbig⟩ : ∃ z : ℝ, 0 ≤ z ∧ C < |p 0-q 0| * exp z := by
      let z := max 0 (C/|p 0-q 0|+1)
      refine ⟨z,le_max_left _ _,?_⟩
      have hh := mul_le_mul_of_nonneg_left (add_one_le_exp z) hpos.le
      have hzz := le_max_right 0 (C/|p 0-q 0|+1)
      have hm := mul_le_mul_of_nonneg_left hzz hpos.le
      rw [mul_add,mul_div_cancel₀ _ hpos.ne'] at hm
      linarith
    have hlog {r : Parameter} (hr : r ∈ domain) :
        |log (base (r 0) z)| ≤ log (1+(r 0)⁻¹) := by
      have h := log_base_right hr.1 hz
      rw [abs_of_nonpos h.2]
      linarith [h.1]
    have hh := he z
    unfold logDensity at hh
    have hEq : (p 0-q 0)*exp z =
        (log (p 0)+log (p 1)-(log (q 0)+log (q 1))) +
          ((p 1-1)*log (base (p 0) z) - (q 1-1)*log (base (q 0) z)) := by linarith
    have hB := abs_add_le (log (p 0)+log (p 1)-(log (q 0)+log (q 1)))
        ((p 1-1)*log (base (p 0) z) - (q 1-1)*log (base (q 0) z))
    rw [← hEq,abs_mul,abs_of_pos (exp_pos _)] at hB
    have hB2 := abs_add_le ((p 1-1)*log (base (p 0) z)) (-((q 1-1)*log (base (q 0) z)))
    rw [← sub_eq_add_neg,abs_neg,abs_mul,abs_mul] at hB2
    dsimp [C] at hbig
    linarith [mul_le_mul_of_nonneg_left (hlog hp) (abs_nonneg (p 1-1)),
      mul_le_mul_of_nonneg_left (hlog hq) (abs_nonneg (q 1-1))]
  have hb : p 1 = q 1 := by
    have h (z : ℝ) := he z
    simp only [logDensity,ha] at h
    have hconst (z : ℝ) : (p 1-q 1)*log (base (q 0) z) = log (q 1)-log (p 1) := by
      linarith [h z]
    have hne : log (base (q 0) 0) ≠ log (base (q 0) 1) := by
      apply ne_of_lt
      apply log_lt_log (base_pos hq.1 0)
      unfold base
      have hex : exp (0:ℝ) < exp 1 := exp_lt_exp.mpr zero_lt_one
      have hm := mul_lt_mul_of_pos_left hex hq.1
      have he := exp_lt_exp.mpr (neg_lt_neg hm)
      linarith
    have hz : (p 1-q 1)*(log (base (q 0) 0)-log (base (q 0) 1)) = 0 := by
      rw [mul_sub,hconst,hconst,sub_self]
    exact sub_eq_zero.mp ((mul_eq_zero.mp hz).resolve_right (sub_ne_zero.mpr hne))
  ext i
  fin_cases i
  · exact ha
  · exact hb

theorem ratio_normalized {p q : Parameter} (hq : q ∈ domain) :
    Integrable (fun z ↦ exp (logDensity z q-logDensity z p)) (law p) ∧
      (∫ z, exp (logDensity z q-logDensity z p) ∂law p) = 1 := by
  have hm : Measurable (fun z ↦ exp (logDensity z q-logDensity z p)) :=
    (continuous_exp.comp ((continuous_logDensity q).sub (continuous_logDensity p))).measurable
  have hdm : Measurable (fun z ↦ ENNReal.ofReal (exp (logDensity z p))) :=
    (continuous_exp.comp (continuous_logDensity p)).measurable.ennreal_ofReal
  have hn : (∫⁻ z, ENNReal.ofReal (exp (logDensity z q-logDensity z p)) ∂law p) = 1 := by
    change (∫⁻ z, ENNReal.ofReal (exp (logDensity z q-logDensity z p))
      ∂volume.withDensity (fun z ↦ ENNReal.ofReal (exp (logDensity z p)))) = 1
    rw [lintegral_withDensity_eq_lintegral_mul _ hdm hm.ennreal_ofReal]
    rw [← density_normalized hq]
    apply lintegral_congr
    intro z
    change ENNReal.ofReal (exp (logDensity z p))*ENNReal.ofReal (exp (logDensity z q-logDensity z p)) = _
    rw [← ENNReal.ofReal_mul (exp_pos _).le,← exp_add]
    congr 2
    ring
  have hi := (lintegral_ofReal_ne_top_iff_integrable hm.aestronglyMeasurable
    (ae_of_all _ fun _ ↦ (exp_pos _).le)).mp (by rw [hn]; exact ENNReal.one_ne_top)
  refine ⟨hi,?_⟩
  rw [integral_eq_lintegral_of_nonneg_ae (ae_of_all _ fun _ ↦ (exp_pos _).le)
    hm.aestronglyMeasurable,hn]
  simp

theorem strict_population {p q : Parameter} (hp : p ∈ domain) (hq : q ∈ domain)
    (hne : q ≠ p) : (∫ z, logDensity z q ∂law p) < ∫ z, logDensity z p ∂law p := by
  let := law_isProbabilityMeasure hp
  let r := BetaPrimeCommon.rootRatio logDensity p q
  have hm : Measurable r := (continuous_exp.comp
    (((continuous_logDensity q).sub (continuous_logDensity p)).div_const 2)).measurable
  have he (z : ℝ) : r z ^ 2 = exp (logDensity z q-logDensity z p) := by
    unfold r BetaPrimeCommon.rootRatio
    rw [← exp_nat_mul]
    congr 1
    push_cast
    ring
  have hi2 : Integrable (fun z ↦ r z^2) (law p) := by
    simp_rw [he]; exact (ratio_normalized hq).1
  have hi : Integrable r (law p) := by
    apply (hi2.add (integrable_const 1)).mono' hm.aestronglyMeasurable
    exact ae_of_all _ fun z ↦ by
      rw [Real.norm_eq_abs,abs_of_pos (show 0 < r z from exp_pos _)]
      change r z ≤ r z^2+1
      nlinarith [sq_nonneg (r z-1)]
  have hn : (∫ z, r z^2 ∂law p) = 1 := by
    simp_rw [he]; exact (ratio_normalized hq).2
  have hneae : ¬ (fun z ↦ logDensity z q) =ᵐ[law p] fun z ↦ logDensity z p := by
    intro h
    have hh := Measure.eq_of_ae_eq ((law_volume_ac p).ae_eq h)
      (continuous_logDensity q) (continuous_logDensity p)
    exact hne (identifiable hq hp (congrFun hh))
  have hroot := BetaPrimeCommon.rootRatio_integral_lt_one hi hi2 hn hneae
  have hs := integral_mono (integrable_logDensity hp hq)
    ((integrable_logDensity hp hp).add ((hi.sub (integrable_const 1)).const_mul 2))
    (fun z ↦ BetaPrimeCommon.log_le_surrogate logDensity p q z)
  change (∫ x, logDensity x q ∂law p) ≤ (∫ x, logDensity x p + 2*(r x-1) ∂law p) at hs
  have hri : Integrable (fun z ↦ 2*(r z-1)) (law p) := (hi.sub (integrable_const 1)).const_mul 2
  rw [integral_add (integrable_logDensity hp hp) hri,
    integral_const_mul,integral_sub hi (integrable_const (1:ℝ)),integral_const] at hs
  change (∫ z, r z ∂law p) < 1 at hroot
  simp only [probReal_univ,smul_eq_mul,mul_one] at hs
  linarith


def g (a z : ℝ) : ℝ := -log (base a z)

theorem g_pos {a : ℝ} (ha : 0 < a) (z : ℝ) : 0 < g a z :=
  neg_pos.mpr (log_neg (base_pos ha z) (base_lt_one _ _))

theorem g_antitone {a b : ℝ} (ha : 0 < a) (hab : a ≤ b) (z : ℝ) :
    g b z ≤ g a z := by
  have h := exp_le_exp.mpr (neg_le_neg (mul_le_mul_of_nonneg_right hab (exp_pos z).le))
  exact neg_le_neg (log_le_log (base_pos ha z) (by unfold base; linarith))

theorem integral_g_pos {p : Parameter} (hp : p ∈ domain) {a : ℝ} (ha : 0 < a) :
    0 < ∫ z, g a z ∂law p := by
  let := law_isProbabilityMeasure hp
  have hi : Integrable (g a) (law p) := (integrable_log_base hp ha).neg
  have hnn : ∀ z, 0 ≤ g a z := fun z ↦ (g_pos ha z).le
  apply lt_of_le_of_ne' (integral_nonneg hnn)
  intro he
  have h := (integral_eq_zero_iff_of_nonneg_ae (ae_of_all _ hnn) hi).mp he
  have hfalse : ∀ᵐ z ∂law p, False := h.mono fun z hz ↦ (g_pos ha z).ne' hz
  exact MeasureTheory.IsProbabilityMeasure.ne_zero (law p) (by simpa using hfalse)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {ν : Measure ℝ}

def param (a b : ℝ) : Parameter := WithLp.toLp 2 ![a,b]

theorem param_mem {a b : ℝ} (ha : 0 < a) (hb : 0 < b) : param a b ∈ domain := ⟨ha,hb⟩

theorem param_eta (p : Parameter) : param (p 0) (p 1) = p := by
  ext i
  fin_cases i <;> rfl

theorem empirical_log_eq (s : IIDSample P ν) (n : ℕ) (hn : 0 < n) (ω : Ω) (a b : ℝ) :
    empiricalMean s (fun z ↦ logDensity z (param a b)) n ω =
      log a+log b-a*empiricalMean s exp n ω -
        (b-1)*empiricalMean s (g a) n ω + empiricalMean s id n ω := by
  unfold empiricalMean logDensity g
  change (n:ℝ)⁻¹ * (∑ i ∈ Finset.range n,
    (log a+log b-a*exp (s.obs i ω)+(b-1)*log (base a (s.obs i ω))+s.obs i ω)) = _
  simp only [Finset.sum_add_distrib,Finset.sum_sub_distrib,Finset.sum_const,Finset.card_range,
    nsmul_eq_mul, ← Finset.mul_sum,Finset.sum_neg_distrib,id_eq,smul_eq_mul]
  have hn' : (n:ℝ) ≠ 0 := by exact_mod_cast hn.ne'
  field_simp
  ring

theorem mean_g_pos (s : IIDSample P ν) {n : ℕ} (hn : 0 < n) (ω : Ω)
    {a : ℝ} (ha : 0 < a) : 0 < empiricalMean s (g a) n ω := by
  unfold empiricalMean
  rw [smul_eq_mul]
  exact mul_pos (inv_pos.mpr (by exact_mod_cast hn))
    (Finset.sum_pos (fun i _ ↦ g_pos ha _) (Finset.nonempty_range_iff.mpr hn.ne'))

theorem mean_g_antitone (s : IIDSample P ν) (n : ℕ) (ω : Ω)
    {a b : ℝ} (ha : 0 < a) (hab : a ≤ b) :
    empiricalMean s (g b) n ω ≤ empiricalMean s (g a) n ω :=
  mul_le_mul_of_nonneg_left (Finset.sum_le_sum fun i _ ↦ g_antitone ha hab _) (by positivity)

def profMean (s : IIDSample P ν) (n : ℕ) (ω : Ω) (a : ℝ) : ℝ :=
  log a - log (empiricalMean s (g a) n ω) -
    a*empiricalMean s exp n ω - 1 + empiricalMean s (g a) n ω + empiricalMean s id n ω

theorem profMean_eq (s : IIDSample P ν) {n : ℕ} (hn : 0 < n) (ω : Ω)
    {a : ℝ} (ha : 0 < a) :
    profMean s n ω a =
      empiricalMean s (fun z ↦ logDensity z (param a (empiricalMean s (g a) n ω)⁻¹)) n ω := by
  rw [empirical_log_eq s n hn,log_inv]
  unfold profMean
  have hg := mean_g_pos s hn ω ha
  field_simp
  ring

theorem finite_log_eq (s : IIDSample P ν) {n : ℕ} (hn : 0 < n) (ω : Ω) (a b : ℝ) :
    let x : Fin n → ℝ := fun i ↦ exp (-exp (s.obs i ω))
    UnivariateML.Kumaraswamy.logLik x a b =
      (n:ℝ)*(empiricalMean s (fun z ↦ logDensity z (param a b)) n ω +
        empiricalMean s exp n ω - empiricalMean s id n ω) := by
  rw [empirical_log_eq s n hn]
  simp only [UnivariateML.Kumaraswamy.logLik,UnivariateML.Kumaraswamy.G,
    UnivariateML.Kumaraswamy.t,log_exp,neg_neg,← Fin.sum_univ_eq_sum_range, empiricalMean,smul_eq_mul,g,base,id_eq]
  have hn' : (n:ℝ) ≠ 0 := by exact_mod_cast hn.ne'
  field_simp
  ring

theorem finite_shape_eq (s : IIDSample P ν) {n : ℕ} (hn : 0 < n) (ω : Ω) (a : ℝ) :
    UnivariateML.Kumaraswamy.shape (fun i : Fin n ↦ exp (-exp (s.obs i ω))) a =
      (empiricalMean s (g a) n ω)⁻¹ := by
  unfold UnivariateML.Kumaraswamy.shape UnivariateML.Kumaraswamy.G UnivariateML.Kumaraswamy.t
  simp only [log_exp,neg_neg,← Fin.sum_univ_eq_sum_range,empiricalMean,smul_eq_mul,g,base,mul_inv_rev,inv_inv,div_eq_mul_inv,mul_comm]


theorem measurable_g {a : ℝ} (ha : 0 < a) : Measurable (g a) := by
  apply Continuous.measurable
  unfold g base
  fun_prop (disch := intro z; exact (base_pos ha z).ne')

theorem empirical_measurable (s : IIDSample P ν) {f : ℝ → ℝ} (hf : Measurable f) (n : ℕ) :
    AEMeasurable (empiricalMean s f n) P := by
  unfold empiricalMean
  exact (Finset.aemeasurable_fun_sum _ fun i _ ↦ hf.comp_aemeasurable
    (s.law i).aemeasurable).const_smul (n : ℝ)⁻¹

theorem profMean_tendsto [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (s : IIDSample P (law p)) {a : ℝ} (ha : 0 < a) :
    ∀ᵐ ω ∂P, Tendsto (fun n ↦ profMean s n ω a) atTop
      (𝓝 (∫ z, logDensity z (param a (∫ z, g a z ∂law p)⁻¹) ∂law p)) := by
  let := law_isProbabilityMeasure hp
  let G := ∫ z, g a z ∂law p
  have hG : 0 < G := integral_g_pos hp ha
  have hgi : Integrable (g a) (law p) := (integrable_log_base hp ha).neg
  have hei : Integrable exp (law p) := by
    simpa using integrable_exp hp (t := 1) (by linarith [hp.2])
  have hzi := integrable_obs hp
  filter_upwards [s.empiricalMean_tendsto_ae (measurable_g ha) hgi,
    s.empiricalMean_tendsto_ae continuous_exp.measurable hei,
    s.empiricalMean_tendsto_ae measurable_id hzi] with ω h1 h2 h3
  have hlog := (continuousAt_log hG.ne').tendsto.comp h1
  have hlim := (((((tendsto_const_nhds (x := log a)).sub hlog).sub
    (h2.const_mul a)).sub_const 1).add h1).add h3
  have he : (∫ z, logDensity z (param a G⁻¹) ∂law p) =
      log a-log G-a*(∫ z, exp z ∂law p)-1+G+(∫ z, z ∂law p) := by
    have heq (z : ℝ) : logDensity z (param a G⁻¹) =
        log a+log G⁻¹-a*exp z-(G⁻¹-1)*g a z+z := by
      unfold logDensity g param
      change log a + log G⁻¹ - a*exp z + (G⁻¹-1)*log (base a z)+z = _
      ring
    simp_rw [heq]
    have hA : Integrable (fun z ↦ log a + log G⁻¹ - a*exp z) (law p) :=
      (integrable_const _).sub (hei.const_mul a)
    have hB : Integrable (fun z ↦ (G⁻¹-1)*g a z) (law p) := hgi.const_mul _
    have hAB : Integrable (fun z ↦ log a+log G⁻¹-a*exp z-(G⁻¹-1)*g a z) (law p) := hA.sub hB
    rw [integral_add hAB hzi,integral_sub hA hB,
      integral_sub (integrable_const _) (hei.const_mul a),integral_const_mul,
      integral_const_mul,integral_const,probReal_univ,one_smul,log_inv]
    change _ - (G⁻¹-1)*G + _ = _
    field_simp
    ring
  rw [he]
  exact hlim

theorem profMean_event [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (s : IIDSample P (law p)) {L U : ℝ} (hL : 0 < L) (hLa : L < p 0) (haU : p 0 < U) :
    ∃ δ > 0, ∃ H : ℕ → Set Ω, Tendsto (fun n ↦ P (H n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω, ω ∈ H n → 0 < n ∧
        profMean s n ω L + 2*δ < empiricalMean s (fun z ↦ logDensity z p) n ω ∧
        profMean s n ω U + 2*δ < empiricalMean s (fun z ↦ logDensity z p) n ω := by
  let := law_isProbabilityMeasure hp
  let T := ∫ z, logDensity z p ∂law p
  let FL := ∫ z, logDensity z (param L (∫ z, g L z ∂law p)⁻¹) ∂law p
  let FU := ∫ z, logDensity z (param U (∫ z, g U z ∂law p)⁻¹) ∂law p
  have hU : 0 < U := (hL.trans hLa).trans haU
  have hl : FL < T := strict_population hp
    (param_mem hL (inv_pos.mpr (integral_g_pos hp hL))) (fun h ↦ by
      have he := congrArg (fun r : Parameter ↦ r 0) h
      change L = p 0 at he
      exact hLa.ne he)
  have hu : FU < T := strict_population hp
    (param_mem hU (inv_pos.mpr (integral_g_pos hp hU))) (fun h ↦ by
      have he := congrArg (fun r : Parameter ↦ r 0) h
      change U = p 0 at he
      exact haU.ne' he)
  let δ := min (T-FL) (T-FU)/4
  have hd : 0 < δ := div_pos (lt_min (sub_pos.mpr hl) (sub_pos.mpr hu)) (by norm_num)
  let H (n : ℕ) : Set Ω := {ω | 0 < n ∧
    profMean s n ω L + 2*δ < empiricalMean s (fun z ↦ logDensity z p) n ω ∧
    profMean s n ω U + 2*δ < empiricalMean s (fun z ↦ logDensity z p) n ω}
  refine ⟨δ,hd,H,?_,fun _ _ h ↦ h⟩
  have hmeas (a : ℝ) (ha : 0 < a) (n : ℕ) : AEMeasurable (profMean s n · a) P := by
    have h1 := empirical_measurable s (measurable_g ha) n
    have h2 := empirical_measurable s continuous_exp.measurable n
    have h3 := empirical_measurable s measurable_id n
    exact (((((aemeasurable_const.sub (measurable_log.comp_aemeasurable h1)).sub
      (h2.const_mul a)).sub_const 1).add h1).add h3)
  apply nullEvent_failure
  · intro n
    by_cases hn : 0 < n
    · have ht := empirical_measurable s (continuous_logDensity p).measurable n
      exact (show NullMeasurableSet ({ω | profMean s n ω L + 2*δ <
        empiricalMean s (fun z ↦ logDensity z p) n ω} ∩
        {ω | profMean s n ω U + 2*δ < empiricalMean s (fun z ↦ logDensity z p) n ω}) P from
        (nullMeasurableSet_lt ((hmeas L hL n).add_const _) ht).inter
          (nullMeasurableSet_lt ((hmeas U hU n).add_const _) ht)) |>.congr
          (by simp [H,hn]; rfl)
    · simp [H,hn]
  · filter_upwards [profMean_tendsto hp s hL,profMean_tendsto hp s hU,
      s.empiricalMean_tendsto_ae (continuous_logDensity p).measurable
        (integrable_logDensity hp hp)] with ω h1 h2 h3
    have hh1 : FL+2*δ < T := by dsimp [δ]; linarith [min_le_left (T-FL) (T-FU)]
    have hh2 : FU+2*δ < T := by dsimp [δ]; linarith [min_le_right (T-FL) (T-FU)]
    filter_upwards [eventually_gt_atTop (0:ℕ),(h1.add_const (2*δ)).eventually_lt h3 hh1,
      (h2.add_const (2*δ)).eventually_lt h3 hh2] with n hn hL hU
    exact ⟨hn,hL,hU⟩


theorem excludes_first_shape [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (s : IIDSample P (law p)) {L U : ℝ} (hL : 0 < L) (hLa : L < p 0) (haU : p 0 < U) :
    ∃ δ > 0, Excludes P (meanGap s logDensity p)
      {q ∈ domain | q 0 ≤ L ∨ U ≤ q 0} δ := by
  obtain ⟨δ,hδ,H,hH,hB⟩ := profMean_event hp s hL hLa haU
  refine ⟨δ,hδ,H,hH,?_⟩
  intro n ω hw q hq
  obtain ⟨hn,hleft,hright⟩ := hB n ω hw
  let x : Fin n → ℝ := fun i ↦ exp (-exp (s.obs i ω))
  have hx : ∀ i, x i ∈ Ioo 0 1 := fun i ↦
    ⟨exp_pos _,exp_lt_one_iff.mpr (neg_neg_of_pos (exp_pos _))⟩
  have hn' : 0 < (n:ℝ) := by exact_mod_cast hn
  have htruth : UnivariateML.Kumaraswamy.logLik x (p 0) (p 1) =
      n*(empiricalMean s (fun z ↦ logDensity z p) n ω+
        empiricalMean s exp n ω-empiricalMean s id n ω) := by
    rw [finite_log_eq s hn ω,param_eta]
  have hprof (a : ℝ) (ha : 0 < a) : UnivariateML.Kumaraswamy.profile x a =
      n*(profMean s n ω a+empiricalMean s exp n ω-empiricalMean s id n ω) := by
    unfold UnivariateML.Kumaraswamy.profile
    rw [show UnivariateML.Kumaraswamy.shape x a =
      (empiricalMean s (g a) n ω)⁻¹ from finite_shape_eq s hn ω a,
      finite_log_eq s hn ω,← profMean_eq s hn ω ha]
  have hU := (hL.trans hLa).trans haU
  have hL' : UnivariateML.Kumaraswamy.profile x L ≤
      UnivariateML.Kumaraswamy.logLik x (p 0) (p 1) - 2*δ*n := by
    rw [hprof _ hL,htruth]
    nlinarith only [mul_lt_mul_of_pos_left hleft hn']
  have hU' : UnivariateML.Kumaraswamy.profile x U ≤
      UnivariateML.Kumaraswamy.logLik x (p 0) (p 1) - 2*δ*n := by
    rw [hprof _ hU,htruth]
    nlinarith only [mul_lt_mul_of_pos_left hright hn']
  have h := KumarProfile.outside_profile hn hx hL hLa haU
    (mul_pos (mul_pos two_pos hδ) hn') hL' hU' hp.2 hq.1.1 hq.1.2 hq.2
  rw [finite_log_eq s hn ω,param_eta,htruth] at h
  unfold meanGap
  have hres : 2*δ ≤ empiricalMean s (fun z ↦ logDensity z p) n ω-
      empiricalMean s (fun z ↦ logDensity z q) n ω := by
    apply (mul_le_mul_iff_right₀ hn').mp
    nlinarith only [h]
  linarith

theorem excludes_second_shape [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (s : IIDSample P (law p)) {L U : ℝ} (hL : 0 < L) (hLU : L ≤ U) :
    ∃ l > 0, ∃ u > 0, l < p 1 ∧ p 1 < u ∧
      Excludes P (meanGap s logDensity p)
        {q ∈ domain | q 0 ∈ Icc L U ∧ (q 1 ≤ l ∨ u ≤ q 1)} 1 := by
  let := law_isProbabilityMeasure hp
  have hU : 0 < U := hL.trans_le hLU
  let c := (∫ z, g U z ∂law p)/2
  have hc : 0 < c := half_pos (integral_g_pos hp hU)
  let C := (∫ z, g L z ∂law p)+1
  let M := (∫ z, z ∂law p)+1
  let T := (∫ z, logDensity z p ∂law p)-1
  let D := log U+C+M
  let l := min (p 1/2) (exp (T-D-2))
  let u := max (p 1+1) (2/c*(D+log (2/c)-T+2))
  have hl : 0 < l := lt_min (half_pos hp.2) (exp_pos _)
  have hlt : l < p 1 := (min_le_left _ _).trans_lt (half_lt_self hp.2)
  have hut : p 1 < u := (lt_add_one _).trans_le (le_max_left _ _)
  let H (n : ℕ) : Set Ω := {ω | 0 < n ∧ c < empiricalMean s (g U) n ω ∧
    empiricalMean s (g L) n ω < C ∧ empiricalMean s id n ω < M ∧
      T < empiricalMean s (fun z ↦ logDensity z p) n ω}
  refine ⟨l,hl,u,hp.2.trans hut,hlt,hut,H,?_,?_⟩
  · apply nullEvent_failure
    · intro n
      by_cases hn : 0 < n
      · have hm1 := nullMeasurableSet_lt (aemeasurable_const (b := c))
          (empirical_measurable s (measurable_g hU) n)
        have hm2 := nullMeasurableSet_lt (empirical_measurable s (measurable_g hL) n)
          (aemeasurable_const (b := C))
        have hm3 := nullMeasurableSet_lt (empirical_measurable s measurable_id n)
          (aemeasurable_const (b := M))
        have hm4 := nullMeasurableSet_lt (aemeasurable_const (b := T))
          (empirical_measurable s (continuous_logDensity p).measurable n)
        exact (hm1.inter (hm2.inter (hm3.inter hm4))).congr
          (by simp [H,hn]; rfl)
      · simp [H,hn]
    · filter_upwards [s.empiricalMean_tendsto_ae (measurable_g hU)
          (integrable_log_base hp hU).neg,
        s.empiricalMean_tendsto_ae (measurable_g hL) (integrable_log_base hp hL).neg,
        s.empiricalMean_tendsto_ae measurable_id (integrable_obs hp),
        s.empiricalMean_tendsto_ae (continuous_logDensity p).measurable
          (integrable_logDensity hp hp)] with ω h1 h2 h3 h4
      filter_upwards [eventually_gt_atTop (0:ℕ),
        h1.eventually (Ioi_mem_nhds (half_lt_self (integral_g_pos hp hU))),
        h2.eventually (Iio_mem_nhds (lt_add_one _)),
        h3.eventually (Iio_mem_nhds (lt_add_one _)),
        h4.eventually (Ioi_mem_nhds (sub_lt_self _ zero_lt_one))] with n hn h1 h2 h3 h4
      exact ⟨hn,h1,h2,h3,h4⟩
  · intro n ω hw q hq
    obtain ⟨hn,hc',hC',hM',hT⟩ := hw
    have ha := hq.1.1
    have hb := hq.1.2
    have hGlo := hc'.le.trans (mean_g_antitone s n ω ha hq.2.1.2)
    have hGhi := (mean_g_antitone s n ω hL hq.2.1.1).trans hC'.le
    have hE : 0 ≤ empiricalMean s exp n ω :=
      mul_nonneg (by positivity) (Finset.sum_nonneg fun i _ ↦ (exp_pos _).le)
    have hlog := log_le_log ha hq.2.1.2
    have hbnd : empiricalMean s (fun z ↦ logDensity z q) n ω ≤ D+log (q 1)-c*q 1 := by
      rw [← param_eta q,empirical_log_eq s n hn]
      rw [param_eta] -- only needed if the coordinate wrapper was unfolded
      dsimp [D]
      nlinarith only [hGhi,hM',hlog,mul_nonneg ha.le hE,mul_le_mul_of_nonneg_left hGlo hb.le]
    have hsmall : D+log (q 1)-c*q 1 ≤ T-1 := by
      rcases hq.2.2 with hs | hs
      · have hl' := hs.trans (min_le_right (p 1/2) (exp (T-D-2)))
        have hh := log_le_log hb hl'
        rw [log_exp] at hh
        linarith [mul_pos hc hb]
      · have hlogb := log_le_sub_one_of_pos (div_pos hb (div_pos two_pos hc))
        rw [log_div hb.ne' (div_pos two_pos hc).ne'] at hlogb
        have he : q 1/(2/c) = c*q 1/2 := by field_simp <;> ring
        rw [he] at hlogb
        have hu' := (le_max_right (p 1+1) (2/c*(D+log (2/c)-T+2))).trans hs
        have hh := mul_le_mul_of_nonneg_left hu' hc.le
        rw [← mul_assoc,show c*(2/c) = 2 by field_simp] at hh
        linarith
    unfold meanGap
    linarith


theorem continuousOn_logDensity (z : ℝ) : ContinuousOn (logDensity z) domain := by
  have h (i : Fin 2) : Continuous (fun p : Parameter ↦ p i) := PiLp.continuous_apply 2 _ i
  have hbase : Continuous (fun p : Parameter ↦ base (p 0) z) := by
    unfold base
    fun_prop
  have hlog := hbase.continuousOn.log (s := domain) (fun p hp ↦ (base_pos hp.1 z).ne')
  exact ((((((h 0).continuousOn (s := domain)).log (fun p hp ↦ hp.1.ne')).add
    (((h 1).continuousOn (s := domain)).log (fun p hp ↦ hp.2.ne'))).sub
      ((h 0).continuousOn.mul continuousOn_const)).add
      (((h 1).continuousOn.sub continuousOn_const).mul hlog)).add continuousOn_const

theorem isOpen_domain : IsOpen domain := by
  have h (i : Fin 2) : IsOpen {p : Parameter | 0 < p i} :=
    isOpen_lt continuous_const (PiLp.continuous_apply 2 _ i)
  exact (h 0).inter (h 1)

theorem confine [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (s : IIDSample P (law p)) :
    ∃ K : Set Parameter, IsCompact K ∧ K ⊆ domain ∧ p ∈ K ∧
      ∃ δ > 0, Excludes P (meanGap s logDensity p) (domain \ K) δ := by
  let L := p 0/2
  let U := 2*p 0
  have hL : 0 < L := half_pos hp.1
  have hLa : L < p 0 := half_lt_self hp.1
  have haU : p 0 < U := by dsimp [U]; linarith [hp.1]
  obtain ⟨δ,hδ,hE⟩ := excludes_first_shape hp s hL hLa haU
  obtain ⟨l,hl,u,hu,hlt,hut,hF⟩ := excludes_second_shape hp s hL (hLa.trans haU).le
  let K := (fun x : ℝ × ℝ ↦ param x.1 x.2) '' (Icc L U ×ˢ Icc l u)
  have hC : Continuous (fun x : ℝ × ℝ ↦ param x.1 x.2) := by
    unfold param
    apply (PiLp.continuous_toLp 2 (fun _ : Fin 2 ↦ ℝ)).comp
    fun_prop
  have hK : IsCompact K := (isCompact_Icc.prod isCompact_Icc).image hC
  refine ⟨K,hK,?_,?_,min δ 1,lt_min hδ one_pos,(hE.union hF).mono ?_ le_rfl⟩
  · rintro q ⟨⟨a,b⟩,hq,rfl⟩
    exact param_mem (hL.trans_le hq.1.1) (hl.trans_le hq.2.1)
  · exact ⟨(p 0,p 1),⟨⟨hLa.le,haU.le⟩,⟨hlt.le,hut.le⟩⟩,param_eta p⟩
  · intro q hq
    by_cases h : q 0 ≤ L ∨ U ≤ q 0
    · exact Or.inl ⟨hq.1,h⟩
    · push_neg at h
      apply Or.inr
      refine ⟨hq.1,⟨h.1.le,h.2.le⟩,?_⟩
      by_contra! hh
      exact hq.2 ⟨(q 0,q 1),⟨⟨h.1.le,h.2.le⟩,⟨hh.1.le,hh.2.le⟩⟩,param_eta q⟩

theorem compact_excludes [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (s : IIDSample P (law p)) {K : Set Parameter} (hK : IsCompact K) (hKD : K ⊆ domain)
    (ht : p ∈ K) {A : Set Parameter} (hA : IsCompact A) (hAK : A ⊆ K) (hpA : p ∉ A) :
    ∃ δ > 0, Excludes P (meanGap s logDensity p) A δ := by
  let := law_isProbabilityMeasure hp
  have hne : K.Nonempty := ⟨p,ht⟩
  have hc (i : Fin 2) : Continuous (fun p : Parameter ↦ p i) := PiLp.continuous_apply 2 _ i
  obtain ⟨a,haK,ha⟩ := hK.exists_isMinOn hne (hc 0).continuousOn
  obtain ⟨b,hbK,hb⟩ := hK.exists_isMaxOn hne (hc 1).continuousOn
  obtain ⟨c,hcK,hc'⟩ := hK.exists_isMaxOn hne (hc 0).continuousOn
  have hapos := (hKD haK).1
  have hbpos := (hKD hbK).2
  have hcpos := (hKD hcK).1
  let G (z : ℝ) := log (c 0)+log (b 1)+(b 1+1)*(|z|+log (1+(a 0)⁻¹))+|z|
  have hGi : Integrable G (law p) := by
    exact ((integrable_const _).add (((integrable_obs hp).abs.add
      (integrable_const _)).const_mul _)).add (integrable_obs hp).abs
  apply compact_excludes_of_continuous s hA hAK hpA (continuous_logDensity p).measurable
    (integrable_logDensity hp hp) (fun q _ ↦ (continuous_logDensity q).measurable)
    (fun q hq ↦ integrable_logDensity hp (hKD hq))
    (fun z ↦ (continuousOn_logDensity z).mono hKD) ?_
    (fun q hq hneq ↦ strict_population hp (hKD hq) hneq)
  intro q hq
  refine ⟨univ,G,isOpen_univ,mem_univ _,hGi,ae_of_all _ fun z r hr ↦ ?_⟩
  have hrd := hKD hr.1
  have hA' : a 0 ≤ r 0 := ha hr.1
  have hB' : r 1 ≤ b 1 := hb hr.1
  have hC' : r 0 ≤ c 0 := hc' hr.1
  have hlog₁ := log_le_log hrd.1 hC'
  have hlog₂ := log_le_log hrd.2 hB'
  have hbase := log_base_bounds hrd.1 z
  have hlog₃ := log_le_log (show 0 < 1+(r 0)⁻¹ by have := inv_pos.mpr hrd.1; linarith)
    (add_le_add_right (inv_anti₀ hapos hA') 1)
  have hbase' : -log (base (r 0) z) ≤ |z|+log (1+(a 0)⁻¹) :=
    hbase.2.trans (add_le_add_right hlog₃ _)
  have hb' : -(r 1-1) ≤ b 1+1 := by linarith [hrd.2]
  have hc' := mul_le_mul_of_nonneg_right hb' hbase.1
  have hd' := mul_le_mul_of_nonneg_left hbase' (by linarith : 0 ≤ b 1+1)
  unfold logDensity
  dsimp [G]
  nlinarith only [hlog₁,hlog₂,hc',hd',le_abs_self z,mul_pos hrd.1 (exp_pos z)]

theorem consistent_near [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω Parameter)
    {slack : ℕ → Ω → ℝ} (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hfit : Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ domain ∧
      meanGap sample logDensity p n ω (m.estimate n ω) ≤ slack n ω)}) atTop (𝓝 0)) :
    Consistent P m.estimate p := by
  obtain ⟨K,hK,hKD,ht,hE⟩ := confine hp sample
  apply consistent_of_positive_excludes m hE _ hs hfit
  intro ε hε
  apply compact_excludes hp sample hK hKD ht
    (hK.inter_right (isClosed_le continuous_const (continuous_id.dist continuous_const)))
    inter_subset_left
  intro h
  have hh := h.2
  change ε ≤ dist p p at hh
  rw [dist_self] at hh
  exact hε.not_ge hh

theorem consistent [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate p := by
  apply consistent_near hp sample m (slack := fun _ _ ↦ 0)
    (by rw [tendstoInMeasure_iff_dist]; intro ε hε; simp [hε.not_ge])
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
    (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  apply measure_mono
  intro ω hw hf
  apply hw
  refine ⟨hf.1,?_⟩
  have h := hf.2 hp
  unfold sampleLogLikelihood at h
  unfold meanGap empiricalMean
  simpa [smul_eq_mul,sub_nonpos] using
    mul_le_mul_of_nonneg_left h (by positivity : 0 ≤ (n:ℝ)⁻¹)


end
end Asymptotics.Kumar
