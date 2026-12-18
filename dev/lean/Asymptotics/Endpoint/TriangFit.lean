module

public import Asymptotics.Endpoint.TriangLimit
import all Asymptotics.Endpoint.TriangLimit
public import Asymptotics.Endpoint.TriangCDF
import all Asymptotics.Edge.General
import Asymptotics.Endpoint.GPDJointLimit
import Asymptotics.Endpoint.PowerBetaGaussian
import Mathlib.Analysis.Calculus.LocalExtr.Basic

set_option linter.style.header false

public section
open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal BigOperators

namespace Asymptotics.Endpoint.Triang

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {p : Param}

/-- Bounded, continuous part of the endpoint score; the inverse
distance carrying the critical singularity is kept separate. -/
@[expose] noncomputable def leftRem (q : Param) (x : ℝ) :=
  (q.2.1-q.1)⁻¹ + if x ≤ q.2.2 then (q.2.2-q.1)⁻¹ else (x-q.1)⁻¹

@[expose] noncomputable def rightRem (q : Param) (x : ℝ) :=
  (q.2.1-q.1)⁻¹ + if q.2.2 ≤ x then (q.2.1-q.2.2)⁻¹ else (q.2.1-x)⁻¹

theorem leftRem_measurable (q : Param) : Measurable (leftRem q) := by
  unfold leftRem
  exact measurable_const.add (Measurable.ite measurableSet_Iic measurable_const (by fun_prop))

theorem rightRem_measurable (q : Param) : Measurable (rightRem q) := by
  unfold rightRem
  exact measurable_const.add (Measurable.ite measurableSet_Ici measurable_const (by fun_prop))

theorem leftRem_max (q : Param) (x : ℝ) :
    leftRem q x = (q.2.1-q.1)⁻¹+(max x q.2.2-q.1)⁻¹ := by
  unfold leftRem
  by_cases hx : x≤q.2.2
  · rw [ite_eq_left hx,max_eq_right hx]
  · rw [ite_eq_right hx,max_eq_left (le_of_not_ge hx)]

theorem rightRem_min (q : Param) (x : ℝ) :
    rightRem q x = (q.2.1-q.1)⁻¹+(q.2.1-min x q.2.2)⁻¹ := by
  unfold rightRem
  by_cases hx : q.2.2≤x
  · rw [ite_eq_left hx,min_eq_right hx]
  · rw [ite_eq_right hx,min_eq_left (le_of_not_ge hx)]

private theorem endpoint_log_derivative {a b c x : ℝ}
    (ha : a<c) (hb : c<b) (hx : a<x) (hy : x<b) :
    HasDerivAt (fun t ↦ Real.log (density (t,b,c) x))
      (leftRem (a,b,c) x-(x-a)⁻¹) a := by
  have hw : 0 < b-a := sub_pos.mpr (ha.trans hb)
  have hca : 0 < c-a := sub_pos.mpr ha
  have hxa : 0 < x-a := sub_pos.mpr hx
  have hbx : 0 < b-x := sub_pos.mpr hy
  have hbc : 0 < b-c := sub_pos.mpr hb
  have h1 := ((hasDerivAt_const a b).sub (hasDerivAt_id a)).log hw.ne'
  have h2 := ((hasDerivAt_const a x).sub (hasDerivAt_id a)).log hxa.ne'
  have h3 := ((hasDerivAt_const a c).sub (hasDerivAt_id a)).log hca.ne'
  by_cases hc : x ≤ c
  · have hd : HasDerivAt (fun t : ℝ ↦ Real.log 2-Real.log (b-t)+Real.log (x-t)-Real.log (c-t))
        ((b-a)⁻¹-(x-a)⁻¹+(c-a)⁻¹) a := by
      convert (((hasDerivAt_const a (Real.log 2)).sub h1).add h2).sub h3 using 1
      · rfl
      · simp [div_eq_mul_inv]; ring
    have he : (b-a)⁻¹-(x-a)⁻¹+(c-a)⁻¹ = leftRem (a,b,c) x-(x-a)⁻¹ := by
      unfold leftRem
      rw [ite_eq_left hc]
      ring
    rw [← he]
    apply hd.congr_of_eventuallyEq
    filter_upwards [Iio_mem_nhds ha,Iio_mem_nhds hx] with t htc htx
    have ht : t<x := htx
    have ht' : t<c := htc
    rw [density_left (p := (t,b,c)) ht' hb ht.le hc]
    unfold leftSlope
    change Real.log (2/((b-t)*(c-t))*(x-t)) = _
    have hw' : b-t ≠ 0 := sub_ne_zero.mpr (ht'.trans hb).ne'
    have hc' : c-t ≠ 0 := sub_ne_zero.mpr ht'.ne'
    have hx' : x-t ≠ 0 := sub_ne_zero.mpr ht.ne'
    rw [Real.log_mul (div_ne_zero (by norm_num : (2:ℝ)≠0) (mul_ne_zero hw' hc')) hx',
      Real.log_div (by norm_num : (2:ℝ)≠0) (mul_ne_zero hw' hc'),Real.log_mul hw' hc']
    ring
  · have hd : HasDerivAt (fun t : ℝ ↦ Real.log 2-Real.log (b-t)+Real.log (b-x)-Real.log (b-c))
        (b-a)⁻¹ a := by
      convert (((hasDerivAt_const a (Real.log 2)).sub h1).add_const (Real.log (b-x))).sub_const (Real.log (b-c)) using 1
      · rfl
      · simp [div_eq_mul_inv]
    have he : (b-a)⁻¹=leftRem (a,b,c) x-(x-a)⁻¹ := by unfold leftRem; rw [ite_eq_right hc]; ring
    rw [← he]
    apply hd.congr_of_eventuallyEq
    filter_upwards [Iio_mem_nhds ha] with t ht
    have ht' : t<c := ht
    rw [density_right (p := (t,b,c)) ht' hb (le_of_not_ge hc) hy.le]
    unfold rightSlope
    change Real.log (2/((b-t)*(b-c))*(b-x)) = _
    have hw' : b-t ≠ 0 := sub_ne_zero.mpr (ht'.trans hb).ne'
    rw [Real.log_mul (div_ne_zero (by norm_num : (2:ℝ)≠0) (mul_ne_zero hw' hbc.ne')) hbx.ne',
      Real.log_div (by norm_num : (2:ℝ)≠0) (mul_ne_zero hw' hbc.ne'),Real.log_mul hw' hbc.ne']
    ring

/-- First-order condition at any interior global maximizer. -/
theorem left_score_zero {n : ℕ} {a b c : ℝ} (ha : a<c) (hb : c<b)
    (x : Fin n → ℝ) (hx : ∀ i, a < x i ∧ x i < b)
    (hm : IsMaxOn (likelihood x) domain (a,b,c)) :
    (∑ i,leftRem (a,b,c) (x i)) = ∑ i,(x i-a)⁻¹ := by
  let f : ℝ → ℝ := fun t ↦ ∑ i, Real.log (density (t,b,c) (x i))
  have hD : HasDerivAt f (∑ i,(leftRem (a,b,c) (x i)-(x i-a)⁻¹)) a := by
    have h := HasDerivAt.sum (u := Finset.univ) fun i _ ↦ endpoint_log_derivative ha hb (hx i).1 (hx i).2
    convert h using 1
    funext t
    simp [f,Finset.sum_apply]
  have hloc : IsLocalMax f a := by
    have hnear : ∀ᶠ t : ℝ in 𝓝 a, ∀ i : Fin n, t<x i :=
      eventually_all.mpr fun i ↦ Iio_mem_nhds (hx i).1
    filter_upwards [Iio_mem_nhds ha,hnear] with t ht htx
    have ht' : t<c := ht
    have hcmp : likelihood x (t,b,c) ≤ likelihood x (a,b,c) :=
      hm (show (t,b,c)∈domain from ⟨ht'.trans hb,ht'.le,hb.le⟩)
    have hpos (i : Fin n) := interior_density_positive (p := (t,b,c)) ht' hb (htx i) (hx i).2
    have hcpos (i : Fin n) := interior_density_positive (p := (a,b,c)) ha hb (hx i).1 (hx i).2
    have hlog := Real.log_le_log (Finset.prod_pos fun i _ ↦ hpos i) hcmp
    unfold likelihood at hlog
    rw [Real.log_prod (fun i _ ↦ (hpos i).ne'),Real.log_prod (fun i _ ↦ (hcpos i).ne')] at hlog
    exact hlog
  have h := hloc.hasDerivAt_eq_zero hD
  rw [Finset.sum_sub_distrib,sub_eq_zero] at h
  exact h

theorem density_neg (a b c x : ℝ) : density (-b,-a,-c) (-x) = density (a,b,c) x := by
  have h := density_translate (-b) (-a) (-c) (-x)
  have he : -a- -b=b-a := by ring
  have he' : -c- -b=b-c := by ring
  have he'' : -x- -b=b-x := by ring
  rw [he,he',he'',density_reflect] at h
  exact h.symm

theorem right_score_zero {n : ℕ} {a b c : ℝ} (ha : a<c) (hb : c<b)
    (x : Fin n → ℝ) (hx : ∀ i, a < x i ∧ x i < b)
    (hm : IsMaxOn (likelihood x) domain (a,b,c)) :
    (∑ i,rightRem (a,b,c) (x i)) = ∑ i,(b-x i)⁻¹ := by
  let y := fun i : Fin n ↦ -x i
  have hy (i : Fin n) : -b < y i ∧ y i < -a := by dsimp [y]; constructor <;> linarith [(hx i).1,(hx i).2]
  have hmax : IsMaxOn (likelihood y) domain (-b,-a,-c) := by
    intro q hq
    rcases q with ⟨A,B,C⟩
    change A<B ∧ A≤C ∧ C≤B at hq
    have hd : (-B,-A,-C) ∈ domain := ⟨by linarith [hq.1],by linarith [hq.2.2],by linarith [hq.2.1]⟩
    have he : likelihood y (A,B,C)=likelihood x (-B,-A,-C) := by
      unfold likelihood y
      apply Finset.prod_congr rfl
      intro i _
      simpa using density_neg (-B) (-A) (-C) (x i)
    have he' : likelihood y (-b,-a,-c)=likelihood x (a,b,c) := by
      unfold likelihood y
      exact Finset.prod_congr rfl fun i _ ↦ density_neg a b c (x i)
    change likelihood y (A,B,C) ≤ likelihood y (-b,-a,-c)
    rw [he,he']
    exact hm hd
  have hh := left_score_zero (a:=-b) (b:=-a) (c:=-c)
    (by linarith) (by linarith) y hy hmax
  have hrem (i : Fin n) : leftRem (-b,-a,-c) (y i)=rightRem (a,b,c) (x i) := by
    unfold leftRem rightRem y
    have h : -a- -b=b-a := by ring
    have h' : -c- -b=b-c := by ring
    have h'' : -x i- -b=b-x i := by ring
    rw [h,h',h'']
    by_cases hc : c≤x i
    · rw [ite_eq_left (by linarith),ite_eq_left hc]
    · rw [ite_eq_right (by linarith),ite_eq_right hc]
  simp_rw [hrem] at hh
  convert hh using 1
  apply Finset.sum_congr rfl
  intro i _
  dsimp [y]
  congr 1
  ring

theorem leftRem_bounded {a b c : ℝ} (ha : a<c) (hb : c<b) (x : ℝ) :
    0 ≤ leftRem (a,b,c) x ∧ leftRem (a,b,c) x ≤ (b-a)⁻¹+(c-a)⁻¹ := by
  have h1 : 0 < b-a := sub_pos.mpr (ha.trans hb)
  have h2 : 0 < c-a := sub_pos.mpr ha
  have h3 : c-a ≤ max x c-a := by linarith [le_max_right x c]
  rw [leftRem_max]
  change 0 ≤ (b-a)⁻¹+(max x c-a)⁻¹ ∧
    (b-a)⁻¹+(max x c-a)⁻¹ ≤ (b-a)⁻¹+(c-a)⁻¹
  exact ⟨add_nonneg (inv_nonneg.mpr h1.le) (inv_nonneg.mpr (h2.le.trans h3)),
    add_le_add_right ((inv_le_inv₀ (h2.trans_le h3) h2).mpr h3) _⟩

theorem rightRem_bounded {a b c : ℝ} (ha : a<c) (hb : c<b) (x : ℝ) :
    0 ≤ rightRem (a,b,c) x ∧ rightRem (a,b,c) x ≤ (b-a)⁻¹+(b-c)⁻¹ := by
  have h1 : 0 < b-a := sub_pos.mpr (ha.trans hb)
  have h2 : 0 < b-c := sub_pos.mpr hb
  have h3 : b-c ≤ b-min x c := by linarith [min_le_right x c]
  rw [rightRem_min]
  change 0 ≤ (b-a)⁻¹+(b-min x c)⁻¹ ∧
    (b-a)⁻¹+(b-min x c)⁻¹ ≤ (b-a)⁻¹+(b-c)⁻¹
  exact ⟨add_nonneg (inv_nonneg.mpr h1.le) (inv_nonneg.mpr (h2.le.trans h3)),
    add_le_add_right ((inv_le_inv₀ (h2.trans_le h3) h2).mpr h3) _⟩

theorem leftRem_memLp {a b c : ℝ} (ha : a<c) (hb : c<b) :
    MemLp (leftRem (a,b,c)) 2 (law (a,b,c)) := by
  let := law_probability (p := (a,b,c)) ha hb
  exact memLp_of_bounded (a:=0) (b:=(b-a)⁻¹+(c-a)⁻¹)
    (ae_of_all _ fun x ↦ leftRem_bounded ha hb x) (leftRem_measurable _).aestronglyMeasurable 2

theorem rightRem_memLp {a b c : ℝ} (ha : a<c) (hb : c<b) :
    MemLp (rightRem (a,b,c)) 2 (law (a,b,c)) := by
  let := law_probability (p := (a,b,c)) ha hb
  exact memLp_of_bounded (a:=0) (b:=(b-a)⁻¹+(b-c)⁻¹)
    (ae_of_all _ fun x ↦ rightRem_bounded ha hb x) (rightRem_measurable _).aestronglyMeasurable 2

theorem left_branch_inverse_mean {a b c : ℝ} (ha : a<c) (hb : c<b) :
    (∫ x in Iic c,(x-a)⁻¹ ∂law (a,b,c))=2/(b-a) := by
  have hR : (law (a,b,c)).restrict (Iic c) = (law (a,b,c)).restrict (Ioc a c) := by
    apply Measure.restrict_congr_set
    filter_upwards [law_support (p := (a,b,c)) ha hb] with x hx
    exact ⟨fun h ↦ ⟨hx.1,h⟩,fun h ↦ h.2⟩
  rw [hR,law,restrict_withDensity measurableSet_Ioc,
    integral_withDensity_eq_integral_toReal_smul (density_measurable _).ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  have hEq : (fun x ↦ (ENNReal.ofReal (density (a,b,c) x)).toReal • (x-a)⁻¹)
      =ᵐ[volume.restrict (Ioc a c)] fun _ ↦ leftSlope (a,b,c) := by
    filter_upwards [ae_restrict_mem (μ:=volume) (measurableSet_Ioc : MeasurableSet (Ioc a c))] with x hx
    rw [ENNReal.toReal_ofReal (density_bounds (p := (a,b,c)) ⟨ha.trans hb,ha.le,hb.le⟩ x).1,
      smul_eq_mul,density_left (p := (a,b,c)) ha hb hx.1.le hx.2,
      mul_assoc,mul_inv_cancel₀ (sub_ne_zero.mpr hx.1.ne'),mul_one]
  rw [integral_congr_ae hEq,integral_const,smul_eq_mul,Measure.real,
    Measure.restrict_apply_univ,Real.volume_Ioc,ENNReal.toReal_ofReal (sub_nonneg.mpr ha.le)]
  unfold leftSlope
  change (c-a)*(2/((b-a)*(c-a)))=_
  field_simp [sub_ne_zero.mpr ha.ne']

theorem right_branch_inverse_mean {a b c : ℝ} (ha : a<c) (hb : c<b) :
    (∫ x in Ioi c,(b-x)⁻¹ ∂law (a,b,c))=2/(b-a) := by
  have hR : (law (a,b,c)).restrict (Ioi c) = (law (a,b,c)).restrict (Ioc c b) := by
    apply Measure.restrict_congr_set
    filter_upwards [law_support (p := (a,b,c)) ha hb] with x hx
    exact ⟨fun h ↦ ⟨h,hx.2.le⟩,fun h ↦ h.1⟩
  rw [hR,law,restrict_withDensity measurableSet_Ioc,
    integral_withDensity_eq_integral_toReal_smul (density_measurable _).ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  have hEq : (fun x ↦ (ENNReal.ofReal (density (a,b,c) x)).toReal • (b-x)⁻¹)
      =ᵐ[volume.restrict (Ioc c b)] fun _ ↦ rightSlope (a,b,c) := by
    have hne : ∀ᵐ x ∂(volume : Measure ℝ), x ≠ b := by rw [ae_iff]; simp
    filter_upwards [ae_restrict_mem (μ:=volume) (measurableSet_Ioc : MeasurableSet (Ioc c b)),
      ae_restrict_of_ae hne] with x hx hxb
    rw [ENNReal.toReal_ofReal (density_bounds (p := (a,b,c)) ⟨ha.trans hb,ha.le,hb.le⟩ x).1,
      smul_eq_mul,density_right (p := (a,b,c)) ha hb hx.1.le hx.2,
      mul_assoc,mul_inv_cancel₀ (sub_ne_zero.mpr hxb.symm),mul_one]
  rw [integral_congr_ae hEq,integral_const,smul_eq_mul,Measure.real,
    Measure.restrict_apply_univ,Real.volume_Ioc,ENNReal.toReal_ofReal (sub_nonneg.mpr hb.le)]
  unfold rightSlope
  change (b-c)*(2/((b-a)*(b-c)))=_
  field_simp [sub_ne_zero.mpr hb.ne']

theorem leftRem_mean {a b c : ℝ} (ha : a<c) (hb : c<b) :
    (∫ x,leftRem (a,b,c) x ∂law (a,b,c)) =
      ∫ x,x⁻¹ ∂law (0,b-a,c-a) := by
  let ν := law (a,b,c)
  let := law_probability (p := (a,b,c)) ha hb
  have hI := left_inverse_integrable ha hb
  have hR := (leftRem_memLp ha hb).integrable one_le_two
  have he : (fun x ↦ leftRem (a,b,c) x-(x-a)⁻¹) =
      fun x ↦ (b-a)⁻¹ + (Iic c).indicator (fun _ ↦ (c-a)⁻¹) x -
        (Iic c).indicator (fun x ↦ (x-a)⁻¹) x := by
    funext x
    by_cases hx : x≤c <;> simp [leftRem,hx]
  have hC : ν.real (Iic c)=(c-a)/(b-a) := by
    rw [cdf_eq_formula (p := (a,b,c)) ha hb ha.le hb.le]
    unfold cdfFormula
    simp only [ite_eq_left (le_refl c)]
    field_simp [sub_ne_zero.mpr ha.ne']
    <;> ring
  have hzero : (∫ x,leftRem (a,b,c) x-(x-a)⁻¹ ∂ν)=0 := by
    rw [he,integral_sub (f := fun x ↦ (b-a)⁻¹+(Iic c).indicator (fun _ ↦ (c-a)⁻¹) x)
      (g := (Iic c).indicator (fun x ↦ (x-a)⁻¹)) ((integrable_const _).add ((integrable_const _).indicator measurableSet_Iic))
      (hI.indicator measurableSet_Iic)]
    change (∫ x,(b-a)⁻¹+(Iic c).indicator (fun _ ↦ (c-a)⁻¹) x ∂ν) -
      (∫ x,(Iic c).indicator (fun x ↦ (x-a)⁻¹) x ∂ν) = _
    rw [integral_add (f := fun _ ↦ (b-a)⁻¹) (g := (Iic c).indicator (fun _ ↦ (c-a)⁻¹))
      (integrable_const _) ((integrable_const _).indicator measurableSet_Iic),
      integral_const,integral_indicator measurableSet_Iic,integral_const,integral_indicator measurableSet_Iic]
    simp only [smul_eq_mul,measureReal_def,Measure.restrict_apply_univ]
    rw [show ν univ = 1 from measure_univ,ENNReal.toReal_one,one_mul]
    change (b-a)⁻¹+ν.real (Iic c)*(c-a)⁻¹-
      (∫ x in Iic c,(x-a)⁻¹ ∂ν)=0
    rw [hC,left_branch_inverse_mean ha hb]
    field_simp [sub_ne_zero.mpr ha.ne',sub_ne_zero.mpr (ha.trans hb).ne']
    <;> ring
  have h := hzero
  rw [integral_sub hR hI,sub_eq_zero] at h
  have hmap : HasLaw (fun x ↦ x-a) (law (0,b-a,c-a)) ν := ⟨by fun_prop,law_translate a b c⟩
  exact h.trans (hmap.integral_comp (by fun_prop : Measurable (fun x : ℝ ↦ x⁻¹)).aestronglyMeasurable)

theorem rightRem_mean {a b c : ℝ} (ha : a<c) (hb : c<b) :
    (∫ x,rightRem (a,b,c) x ∂law (a,b,c)) =
      ∫ x,x⁻¹ ∂law (0,b-a,b-c) := by
  let ν := law (a,b,c)
  let := law_probability (p := (a,b,c)) ha hb
  have hI := right_inverse_integrable ha hb
  have hR := (rightRem_memLp ha hb).integrable one_le_two
  have he : (fun x ↦ rightRem (a,b,c) x-(b-x)⁻¹) =
      fun x ↦ (b-a)⁻¹ + (Ioi c).indicator (fun _ ↦ (b-c)⁻¹) x -
        (Ioi c).indicator (fun x ↦ (b-x)⁻¹) x := by
    funext x
    rcases lt_trichotomy x c with hx|hx|hx
    · simp [rightRem,hx.not_ge,hx.not_gt]
    · subst x; simp [rightRem]
    · simp [rightRem,hx.le,hx]
  have hC : ν.real (Ioi c)=(b-c)/(b-a) := by
    have hS : ν (Ioi c)=ν (Ioc c b) := by
      apply measure_congr
      filter_upwards [law_support (p := (a,b,c)) ha hb] with x hx
      exact ⟨fun h ↦ ⟨h,hx.2.le⟩,fun h ↦ h.1⟩
    rw [Measure.real,hS,right_probability (p := (a,b,c)) ha hb,
      ENNReal.toReal_ofReal (div_nonneg (by linarith) (by linarith))]
  have hzero : (∫ x,rightRem (a,b,c) x-(b-x)⁻¹ ∂ν)=0 := by
    rw [he,integral_sub (f := fun x ↦ (b-a)⁻¹+(Ioi c).indicator (fun _ ↦ (b-c)⁻¹) x)
      (g := (Ioi c).indicator (fun x ↦ (b-x)⁻¹)) ((integrable_const _).add ((integrable_const _).indicator measurableSet_Ioi))
      (hI.indicator measurableSet_Ioi)]
    change (∫ x,(b-a)⁻¹+(Ioi c).indicator (fun _ ↦ (b-c)⁻¹) x ∂ν) -
      (∫ x,(Ioi c).indicator (fun x ↦ (b-x)⁻¹) x ∂ν) = _
    rw [integral_add (f := fun _ ↦ (b-a)⁻¹) (g := (Ioi c).indicator (fun _ ↦ (b-c)⁻¹))
      (integrable_const _) ((integrable_const _).indicator measurableSet_Ioi),
      integral_const,integral_indicator measurableSet_Ioi,integral_const,integral_indicator measurableSet_Ioi]
    simp only [smul_eq_mul,measureReal_def,Measure.restrict_apply_univ]
    rw [show ν univ = 1 from measure_univ,ENNReal.toReal_one,one_mul]
    change (b-a)⁻¹+ν.real (Ioi c)*(b-c)⁻¹-
      (∫ x in Ioi c,(b-x)⁻¹ ∂ν)=0
    rw [hC,right_branch_inverse_mean ha hb]
    field_simp [sub_ne_zero.mpr hb.ne',sub_ne_zero.mpr (ha.trans hb).ne']
    <;> ring
  have h := hzero
  rw [integral_sub hR hI,sub_eq_zero] at h
  have hmap : HasLaw (fun x ↦ b-x) (law (0,b-a,b-c)) ν := ⟨by fun_prop,law_reflect a b c⟩
  exact h.trans (hmap.integral_comp (by fun_prop : Measurable (fun x : ℝ ↦ x⁻¹)).aestronglyMeasurable)

private theorem inv_lipschitz {u v δ : ℝ} (hδ : 0<δ) (hu : δ≤u) (hv : δ≤v) :
    |u⁻¹-v⁻¹|≤|u-v|/δ^2 := by
  have hu' := hδ.trans_le hu
  have hv' := hδ.trans_le hv
  have he : u⁻¹-v⁻¹=(v-u)/(u*v) := by field_simp
  rw [he,abs_div,abs_of_pos (mul_pos hu' hv'),abs_sub_comm]
  apply div_le_div_of_nonneg_left (abs_nonneg _) (sq_pos_of_pos hδ)
  exact (pow_two δ ▸ mul_le_mul hu hv hδ.le hu'.le)

@[expose] noncomputable def totalError (q p : Param) :=
  |q.1-p.1|+|q.2.1-p.2.1|+|q.2.2-p.2.2|

theorem leftRem_lipschitz {p q : Param} {δ : ℝ} (hδ : 0<δ)
    (hp : δ≤p.2.2-p.1 ∧ δ≤p.2.1-p.2.2)
    (hq : δ≤q.2.2-q.1 ∧ δ≤q.2.1-q.2.2) (x : ℝ) :
    |leftRem q x-leftRem p x| ≤ 2*totalError q p/δ^2 := by
  rw [leftRem_max,leftRem_max]
  have h1 := inv_lipschitz hδ (show δ≤q.2.1-q.1 by linarith [hq.1,hq.2])
    (show δ≤p.2.1-p.1 by linarith [hp.1,hp.2])
  have h2 := inv_lipschitz hδ (show δ≤max x q.2.2-q.1 by linarith [hq.1,le_max_right x q.2.2])
    (show δ≤max x p.2.2-p.1 by linarith [hp.1,le_max_right x p.2.2])
  have hb : |(q.2.1-q.1)-(p.2.1-p.1)| ≤ totalError q p := by
    rw [show (q.2.1-q.1)-(p.2.1-p.1)=(q.2.1-p.2.1)-(q.1-p.1) by ring]
    exact (abs_sub _ _).trans (by unfold totalError; linarith [abs_nonneg (q.2.2-p.2.2)])
  have hc : |(max x q.2.2-q.1)-(max x p.2.2-p.1)| ≤ totalError q p := by
    rw [show (max x q.2.2-q.1)-(max x p.2.2-p.1)=
      (max x q.2.2-max x p.2.2)-(q.1-p.1) by ring]
    have h := abs_max_sub_max_le_max x q.2.2 x p.2.2
    rw [sub_self,abs_zero,show max (0:ℝ) |q.2.2-p.2.2|=|q.2.2-p.2.2| from max_eq_right (abs_nonneg _)] at h
    exact (abs_sub _ _).trans (by unfold totalError; linarith [abs_nonneg (q.2.1-p.2.1)])
  have h1' := h1.trans (div_le_div_of_nonneg_right hb (sq_nonneg δ))
  have h2' := h2.trans (div_le_div_of_nonneg_right hc (sq_nonneg δ))
  rw [show (q.2.1-q.1)⁻¹+(max x q.2.2-q.1)⁻¹-
      ((p.2.1-p.1)⁻¹+(max x p.2.2-p.1)⁻¹)=
      ((q.2.1-q.1)⁻¹-(p.2.1-p.1)⁻¹)+
        ((max x q.2.2-q.1)⁻¹-(max x p.2.2-p.1)⁻¹) by ring]
  exact (abs_add_le _ _).trans ((add_le_add h1' h2').trans_eq (by ring))

theorem rightRem_lipschitz {p q : Param} {δ : ℝ} (hδ : 0<δ)
    (hp : δ≤p.2.2-p.1 ∧ δ≤p.2.1-p.2.2)
    (hq : δ≤q.2.2-q.1 ∧ δ≤q.2.1-q.2.2) (x : ℝ) :
    |rightRem q x-rightRem p x| ≤ 2*totalError q p/δ^2 := by
  rw [rightRem_min,rightRem_min]
  have h1 := inv_lipschitz hδ (show δ≤q.2.1-q.1 by linarith [hq.1,hq.2])
    (show δ≤p.2.1-p.1 by linarith [hp.1,hp.2])
  have h2 := inv_lipschitz hδ (show δ≤q.2.1-min x q.2.2 by linarith [hq.2,min_le_right x q.2.2])
    (show δ≤p.2.1-min x p.2.2 by linarith [hp.2,min_le_right x p.2.2])
  have hb : |(q.2.1-q.1)-(p.2.1-p.1)| ≤ totalError q p := by
    rw [show (q.2.1-q.1)-(p.2.1-p.1)=(q.2.1-p.2.1)-(q.1-p.1) by ring]
    exact (abs_sub _ _).trans (by unfold totalError; linarith [abs_nonneg (q.2.2-p.2.2)])
  have hc : |(q.2.1-min x q.2.2)-(p.2.1-min x p.2.2)| ≤ totalError q p := by
    rw [show (q.2.1-min x q.2.2)-(p.2.1-min x p.2.2)=
      (q.2.1-p.2.1)-(min x q.2.2-min x p.2.2) by ring]
    have h := abs_min_sub_min_le_max x q.2.2 x p.2.2
    rw [sub_self,abs_zero,show max (0:ℝ) |q.2.2-p.2.2|=|q.2.2-p.2.2| from max_eq_right (abs_nonneg _)] at h
    exact (abs_sub _ _).trans (by unfold totalError; linarith [abs_nonneg (q.1-p.1)])
  have h1' := h1.trans (div_le_div_of_nonneg_right hb (sq_nonneg δ))
  have h2' := h2.trans (div_le_div_of_nonneg_right hc (sq_nonneg δ))
  rw [show (q.2.1-q.1)⁻¹+(q.2.1-min x q.2.2)⁻¹-
      ((p.2.1-p.1)⁻¹+(p.2.1-min x p.2.2)⁻¹)=
      ((q.2.1-q.1)⁻¹-(p.2.1-p.1)⁻¹)+
        ((q.2.1-min x q.2.2)⁻¹-(p.2.1-min x p.2.2)⁻¹) by ring]
  exact (abs_add_le _ _).trans ((add_le_add h1' h2').trans_eq (by ring))

/-- Fixed-cutoff empirical inverse squares can exceed any prescribed
multiple of n. The cutoff is selected using the existing critical
second-moment limit, not a finite inverse-square expectation. -/
theorem fixed_curvature_cutoff {ν : Measure ℝ} [IsProbabilityMeasure ν] {k : ℝ}
    (h : Edge.EdgeLaw ν k 2) {f : ℝ → ℝ} (hf : Edge.EdgeDensity ν k 2 f)
    (s : IIDSample P ν) (B : ℝ) (hB : 0<B) :
    ∃ δ > 0, Tendsto (fun n ↦ P {ω | ∑ i ∈ Finset.range n,
      (tailInverse δ (s.obs i ω))^2 < 4*B*(n:ℝ)}) atTop (𝓝 0) := by
  have hk := h.coefficient_pos
  have hl := Edge.Gaussian.critical_second_limit h hf
  have hlog := Real.tendsto_log_atTop.comp tendsto_natCast_atTop_atTop
  obtain ⟨m,hm⟩ := ((hl.eventually (Ioi_mem_nhds (show k/2<k by linarith))).and
    (hlog.eventually (eventually_gt_atTop (8*B/k)))).exists
  let δ := criticalCutoff m
  have hδ : 0<δ := criticalCutoff_pos m
  let g := fun x ↦ (tailInverse δ x)^2
  have hg : Measurable g := (measurable_tailInverse δ).pow_const 2
  have hgi : Integrable g ν :=
    (memLp_two_iff_integrable_sq (tailInverse_memLp hδ ν).aestronglyMeasurable).mp
      (tailInverse_memLp hδ ν)
  have hgap : 4*B < ∫ x,g x ∂ν := by
    have hn : 0<Real.log (m:ℝ) := (div_pos (by positivity) hk).trans hm.2
    have h1 := (lt_div_iff₀ hn).mp hm.1
    have h2 := (div_lt_iff₀ hk).mp hm.2
    change 8*B < Real.log (m:ℝ)*k at h2
    change (k/2)*Real.log (m:ℝ) < ∫ x,g x ∂ν at h1
    nlinarith
  refine ⟨δ,hδ,?_⟩
  let G (n : ℕ) := {ω | 4*B*(n:ℝ) ≤ ∑ i ∈ Finset.range n,g (s.obs i ω)}
  have hG : Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) := by
    apply nullEvent_failure
    · intro n
      exact nullMeasurableSet_le aemeasurable_const
        (Finset.aemeasurable_fun_sum _ fun i _ ↦ hg.comp_aemeasurable (s.law i).aemeasurable)
    · filter_upwards [s.empiricalMean_tendsto_ae hg hgi] with ω hw
      filter_upwards [hw.eventually (Ioi_mem_nhds hgap),eventually_gt_atTop (0:ℕ)] with n hn hn0
      have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn0
      change 4*B < (n:ℝ)⁻¹ * ∑ i ∈ Finset.range n,g (s.obs i ω) at hn
      change 4*B*(n:ℝ) ≤ _
      exact ((lt_div_iff₀ hn').mp (by simpa [div_eq_mul_inv,mul_comm] using hn :
        4*B < (∑ i ∈ Finset.range n,g (s.obs i ω))/(n:ℝ))).le
  simpa only [G,Set.compl_ofPred,not_le] using hG

/-- Uniform lower curvature of the bounded-away-from-zero part of the
inverse score throughout a fixed sufficiently small box. -/
theorem fixed_curvature_point {d : ℕ → ℝ} {n : ℕ} {δ B u v : ℝ}
    (hδ : 0<δ) (hd : ∀ i ∈ Finset.range n,0<d i)
    (hB : 4*B*(n:ℝ) ≤ ∑ i ∈ Finset.range n,(tailInverse δ (d i))^2)
    (hu : 0≤u ∧ u≤δ) (hv : 0≤v ∧ v≤δ) :
    B*(n:ℝ) ≤ ∑ i ∈ Finset.range n,((d i+u)*(d i+v))⁻¹ := by
  have hsum : ∑ i ∈ Finset.range n,(tailInverse δ (d i))^2 ≤
      4 * ∑ i ∈ Finset.range n,((d i+u)*(d i+v))⁻¹ := by
    rw [Finset.mul_sum]
    apply Finset.sum_le_sum
    intro i hi
    have h1 : 0<d i+u := by linarith [hd i hi,hu.1]
    have h2 : 0<d i+v := by linarith [hd i hi,hv.1]
    by_cases hh : δ<d i
    · rw [tailInverse,indicator_of_mem (show d i∈Ioi δ from hh)]
      have hprod : (d i+u)*(d i+v) ≤ (2*d i)*(2*d i) := by
        exact mul_le_mul (by linarith [hu.2]) (by linarith [hv.2]) h2.le (by linarith [hd i hi])
      have hInv := (inv_le_inv₀ (mul_pos (by linarith [hd i hi] : 0<2*d i) (by linarith [hd i hi] : 0<2*d i)) (mul_pos h1 h2)).mpr hprod
      have he : 4*((2*d i)*(2*d i))⁻¹=(d i)⁻¹^2 := by field_simp; norm_num
      rw [← he]
      exact mul_le_mul_of_nonneg_left hInv (by norm_num)
    · rw [tailInverse,indicator_of_notMem (show d i∉Ioi δ from hh),zero_pow (by norm_num : (2:ℕ)≠0)]
      positivity
  linarith

/-- Exact positive inverse-distance secant. It remains valid for
inward shifts as long as the fitted distances are feasible. -/
theorem inverse_change {d : ℕ → ℝ} {n : ℕ} {z : ℝ}
    (hd : ∀ i ∈ Finset.range n,0<d i) (hz : ∀ i ∈ Finset.range n,0<d i+z) :
    (∑ i ∈ Finset.range n,(d i+z)⁻¹)-(∑ i ∈ Finset.range n,(d i)⁻¹) =
      -z*∑ i ∈ Finset.range n,(d i*(d i+z))⁻¹ := by
  rw [← Finset.sum_sub_distrib,Finset.mul_sum]
  apply Finset.sum_congr rfl
  intro i hi
  field_simp [(hd i hi).ne',(hz i hi).ne']
  <;> ring

theorem two_scale_inverse_change {d : ℕ → ℝ} {n : ℕ} {z δ B H k : ℝ}
    (hd : ∀ i ∈ Finset.range n,0<d i) (hz : ∀ i ∈ Finset.range n,0<d i+z)
    (hδ : 0<δ) (hB : 0≤B) (hH : 0≤H) (hk : 0<k)
    (hnear : |z|≤δ) (hclear : ∀ i ∈ Finset.range n,k≤d i)
    (hfixed : 4*B*(n:ℝ) ≤ ∑ i ∈ Finset.range n,(tailInverse δ (d i))^2)
    (hcrit : 2*(B*(n:ℝ)+H) ≤ ∑ i ∈ Finset.range n,(d i)⁻¹^2) :
    B*(n:ℝ)*|z|+H*min |z| k ≤
      |(∑ i ∈ Finset.range n,(d i+z)⁻¹)-(∑ i ∈ Finset.range n,(d i)⁻¹)| := by
  let t := |z|
  let u := min t k
  have ht : 0≤t := abs_nonneg _
  have hu : 0≤u := le_min ht hk.le
  have hut : u≤t := min_le_left _ _
  have huk : u≤k := min_le_right _ _
  let F (v : ℝ) := ∑ i ∈ Finset.range n,((d i)⁻¹-(d i+v)⁻¹)
  have hF (v : ℝ) (hv : 0≤v) : F v = v*∑ i ∈ Finset.range n,(d i*(d i+v))⁻¹ := by
    unfold F
    rw [Finset.mul_sum]
    apply Finset.sum_congr rfl
    intro i hi
    have h : 0<d i+v := by linarith [hd i hi]
    field_simp [(hd i hi).ne',h.ne']
    <;> ring
  have hFdiff : F t-F u=(t-u)*∑ i ∈ Finset.range n,((d i+u)*(d i+t))⁻¹ := by
    unfold F
    rw [← Finset.sum_sub_distrib,Finset.mul_sum]
    apply Finset.sum_congr rfl
    intro i hi
    have h1 : 0<d i+u := by linarith [hd i hi]
    have h2 : 0<d i+t := by linarith [hd i hi]
    field_simp [(hd i hi).ne',h1.ne',h2.ne']
    <;> ring
  have hfixed' := fixed_curvature_point hδ hd hfixed ⟨hu,hut.trans hnear⟩ ⟨ht,hnear⟩
  have hFu : (B*(n:ℝ)+H)*u ≤ F u := by
    have hsum : (∑ i ∈ Finset.range n,(d i)⁻¹^2) ≤
        2*∑ i ∈ Finset.range n,(d i*(d i+u))⁻¹ := by
      rw [Finset.mul_sum]
      apply Finset.sum_le_sum
      intro i hi
      have hdu : 0<d i+u := by linarith [hd i hi]
      have hprod : d i*(d i+u) ≤ d i*(2*d i) :=
        mul_le_mul_of_nonneg_left (by linarith [huk.trans (hclear i hi)]) (hd i hi).le
      have hinv := (inv_le_inv₀ (mul_pos (hd i hi) (by linarith [hd i hi]))
        (mul_pos (hd i hi) hdu)).mpr hprod
      have he : 2*(d i*(2*d i))⁻¹=(d i)⁻¹^2 := by field_simp
      rw [← he]
      exact mul_le_mul_of_nonneg_left hinv (by norm_num)
    have hsum' : B*(n:ℝ)+H ≤ ∑ i ∈ Finset.range n,(d i*(d i+u))⁻¹ := by linarith
    rw [hF u hu]
    exact mul_le_mul_of_nonneg_right hsum' hu |>.trans_eq (by ring)
  have hFt : B*(n:ℝ)*t+H*u ≤ F t := by
    have h := mul_le_mul_of_nonneg_left hfixed' (sub_nonneg.mpr hut)
    rw [← hFdiff] at h
    nlinarith
  have hupper : F t ≤ |(∑ i ∈ Finset.range n,(d i+z)⁻¹)-(∑ i ∈ Finset.range n,(d i)⁻¹)| := by
    rw [inverse_change hd hz,abs_mul,abs_neg,abs_of_nonneg (Finset.sum_nonneg fun i hi ↦
      inv_nonneg.mpr (mul_nonneg (hd i hi).le (hz i hi).le)),hF t ht]
    apply mul_le_mul_of_nonneg_left _ ht
    apply Finset.sum_le_sum
    intro i hi
    apply (inv_le_inv₀ (mul_pos (hd i hi) (by linarith [hd i hi])) (mul_pos (hd i hi) (hz i hi))).mpr
    exact mul_le_mul_of_nonneg_left (by linarith [le_abs_self z]) (hd i hi).le
  exact hFt.trans hupper

theorem truth_cdf_lipschitz {a b c : ℝ} (ha : a<c) (hb : c<b)
    (x y : ℝ) (hxy : x≤y) :
    (law (a,b,c)).real (Iic y)-(law (a,b,c)).real (Iic x) ≤ 2/(b-a)*(y-x) := by
  let := law_probability (p := (a,b,c)) ha hb
  rw [cdf_diff_interval hxy,law,withDensity_real_apply _ measurableSet_Ioc]
  have hp : (a,b,c)∈domain := ⟨ha.trans hb,ha.le,hb.le⟩
  have h0 : 0≤2/(b-a) := div_nonneg (by norm_num) (sub_nonneg.mpr (ha.trans hb).le)
  have h : ∫⁻ z in Ioc x y, ENNReal.ofReal (density (a,b,c) z)
      ≤ ∫⁻ z in Ioc x y, ENNReal.ofReal (2/(b-a)) := by
    exact lintegral_mono fun z ↦ ENNReal.ofReal_le_ofReal (density_bounds hp z).2
  rw [lintegral_const,Measure.restrict_apply_univ,Real.volume_Ioc] at h
  have htop : ENNReal.ofReal (2/(b-a))*ENNReal.ofReal (y-x) ≠ ∞ :=
    ENNReal.mul_ne_top ENNReal.ofReal_ne_top ENNReal.ofReal_ne_top
  exact (ENNReal.toReal_mono htop h).trans_eq (by
    rw [ENNReal.toReal_mul,ENNReal.toReal_ofReal h0,ENNReal.toReal_ofReal (sub_nonneg.mpr hxy)])

theorem remainder_sum_negligible {ν : Measure ℝ} [IsProbabilityMeasure ν]
    (s : IIDSample P ν) {f : ℝ → ℝ} (hf : Measurable f) (hLp : MemLp f 2 ν) :
    TendstoInMeasure P (fun n ω ↦
      ((∑ i ∈ Finset.range n,f (s.obs i ω))-(n:ℝ)*(∫ x,f x ∂ν))/rate n)
      atTop (fun _ ↦ 0) := by
  let X (i : ℕ) := f ∘ s.obs i
  have hX (i : ℕ) := (s.law i).memLp_comp hLp
  have hI := hLp.integrable one_le_two
  have hInd := s.independent.comp (fun _ ↦ f) (fun _ ↦ hf)
  have hm (i : ℕ) : (∫ ω,X i ω ∂P) = ∫ x,f x ∂ν :=
    (s.law i).integral_comp hI.aestronglyMeasurable
  have hv (i : ℕ) : Var[X i;P]=Var[f;ν] := by
    rw [← (s.law i).map_eq,variance_map hf.aemeasurable (s.law i).aemeasurable]
  have hV (n : ℕ) : Var[(fun ω ↦ ∑ i ∈ Finset.range n,X i ω);P]=(n:ℝ)*Var[f;ν] := by
    rw [show (fun ω ↦ ∑ i ∈ Finset.range n,X i ω)=∑ i ∈ Finset.range n,X i by
      funext ω; simp only [Finset.sum_apply],
      IndepFun.variance_sum (fun i _ ↦ hX i) (fun i _ j _ hij ↦ hInd.indepFun hij)]
    change (∑ i ∈ Finset.range n,Var[X i;P]) = _
    simp_rw [hv,Finset.sum_const,Finset.card_range,nsmul_eq_mul]
  have hMean (n : ℕ) : (∫ ω,∑ i ∈ Finset.range n,X i ω ∂P)=(n:ℝ)*(∫ x,f x ∂ν) := by
    rw [integral_finsetSum _ (fun i _ ↦ (hX i).integrable one_le_two)]
    change (∑ i ∈ Finset.range n,∫ ω,X i ω ∂P) = _
    simp_rw [hm,Finset.sum_const,Finset.card_range,nsmul_eq_mul]
  have hRow (n : ℕ) : MemLp (fun ω ↦ ∑ i ∈ Finset.range n,X i ω) 2 P := by
    rw [show (fun ω ↦ ∑ i ∈ Finset.range n,X i ω)=∑ i ∈ Finset.range n,X i by
      funext ω; simp only [Finset.sum_apply]]
    exact memLp_finsetSum' _ (fun i _ ↦ hX i)
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  have hlog := (Real.tendsto_log_atTop.comp tendsto_natCast_atTop_atTop).inv_tendsto_atTop
  have hl : Tendsto (fun (n : ℕ) ↦ ENNReal.ofReal (Var[f;ν]/ε^2*(Real.log n)⁻¹)) atTop (𝓝 0) := by
    have ht := ENNReal.tendsto_ofReal (hlog.const_mul (Var[f;ν]/ε^2))
    simpa [Function.comp_def,mul_zero] using ht
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hl
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [eventually_ge_atTop (2:ℕ)] with n hn
  have hn0 : 0<(n:ℝ) := by positivity
  have hn1 : 1<(n:ℝ) := by exact_mod_cast (show 1<n by omega)
  have hln := Real.log_pos hn1
  have hr : 0<rate n := Real.sqrt_pos.mpr (mul_pos hn0 hln)
  have hbound := meas_ge_le_variance_div_sq (hRow n) (mul_pos hε hr)
  rw [hMean,hV] at hbound
  refine (measure_mono (show {ω | ε ≤ ‖((∑ i ∈ Finset.range n,f (s.obs i ω))-
      (n:ℝ)*(∫ x,f x ∂ν))/rate n-(0:ℝ)‖} ⊆
      {ω | ε*rate n ≤ |(∑ i ∈ Finset.range n,X i ω)-(n:ℝ)*(∫ x,f x ∂ν)|} from ?_)).trans ?_
  · intro ω hw
    change ε ≤ ‖((∑ i ∈ Finset.range n,f (s.obs i ω))-(n:ℝ)*(∫ x,f x ∂ν))/rate n-(0:ℝ)‖ at hw
    rw [sub_zero,Real.norm_eq_abs,abs_div,abs_of_pos hr] at hw
    exact (le_div_iff₀ hr).mp hw
  · refine hbound.trans_eq ?_
    congr 1
    rw [mul_pow,show rate n^2=(n:ℝ)*Real.log n from Real.sq_sqrt (mul_nonneg hn0.le hln.le)]
    field_simp

theorem fit_equations_ae (ha : p.1<p.2.2) (hb : p.2.2<p.2.1)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω Param) (hm : GlobalFits s m)
    {n : ℕ} (hn : 0<n) :
    ∀ᵐ ω ∂P, let q := m.estimate n ω
      q.1<q.2.2 ∧ q.2.2<q.2.1 →
      (∀ i ∈ Finset.range n, p.1<s.obs i ω ∧ s.obs i ω<p.2.1 ∧
          q.1<s.obs i ω ∧ s.obs i ω<q.2.1) ∧
      (∑ i ∈ Finset.range n,leftRem q (s.obs i ω)) =
        (∑ i ∈ Finset.range n,(s.obs i ω-q.1)⁻¹) ∧
      (∑ i ∈ Finset.range n,rightRem q (s.obs i ω)) =
        (∑ i ∈ Finset.range n,(q.2.1-s.obs i ω)⁻¹) ∧
      |ecdf s n ω q.2.2-(q.2.2-q.1)/(q.2.1-q.1)|≤(n:ℝ)⁻¹ := by
  have hsupp : ∀ᵐ ω ∂P, ∀ i, s.obs i ω ∈ Ioo p.1 p.2.1 := by
    apply ae_all_iff.mpr
    intro i
    exact ((s.law i).ae_iff (p := fun x ↦ p.1 < x ∧ x < p.2.1) (by fun_prop)).mpr
      (law_support ha hb)
  filter_upwards [hm n hn,hsupp,sample_no_ties ha hb s] with ω hfit hx hinj
  let q := m.estimate n ω
  dsimp only
  intro hq
  have hcompare : likelihood (fun i : Fin n ↦ s.obs i ω) p ≤
      likelihood (fun i : Fin n ↦ s.obs i ω) q :=
    hfit.2 (show p ∈ domain from ⟨ha.trans hb,ha.le,hb.le⟩)
  have hpos : 0 < likelihood (fun i : Fin n ↦ s.obs i ω) q :=
    (Finset.prod_pos fun (i : Fin n) (_ : i ∈ Finset.univ) ↦ interior_density_positive
      ha hb (hx i).1 (hx i).2).trans_le hcompare
  have hfeas (i : Fin n) : q.1 < s.obs i ω ∧ s.obs i ω < q.2.1 := by
    have h := feasible_of_positive hpos i
    have hne1 : s.obs i ω ≠ q.1 := by
      intro he
      have hz : density q (s.obs i ω) = 0 := by
        rw [he,density_left hq.1 hq.2 le_rfl hq.1.le,sub_self,mul_zero]
      exact hpos.ne' (Finset.prod_eq_zero (Finset.mem_univ i) hz)
    have hne2 : s.obs i ω ≠ q.2.1 := by
      intro he
      have hz : density q (s.obs i ω) = 0 := by
        rw [he,density_right hq.1 hq.2 hq.2.le le_rfl,sub_self,mul_zero]
      exact hpos.ne' (Finset.prod_eq_zero (Finset.mem_univ i) hz)
    exact ⟨lt_of_le_of_ne h.1 hne1.symm,lt_of_le_of_ne h.2 hne2⟩
  have hleft := left_score_zero hq.1 hq.2 (fun i : Fin n ↦ s.obs i ω) hfeas hfit.2
  have hright := right_score_zero hq.1 hq.2 (fun i : Fin n ↦ s.obs i ω) hfeas hfit.2
  have hmode := finite_mode_bound hn hq.1 hq.2 (fun i : Fin n ↦ s.obs i ω) hfeas
    (fun i j hij ↦ Fin.ext (hinj hij)) hfit.2
  rw [Fin.sum_univ_eq_sum_range (fun i ↦ leftRem q (s.obs i ω)),
    Fin.sum_univ_eq_sum_range (fun i ↦ (s.obs i ω-q.1)⁻¹)] at hleft
  rw [Fin.sum_univ_eq_sum_range (fun i ↦ rightRem q (s.obs i ω)),
    Fin.sum_univ_eq_sum_range (fun i ↦ (q.2.1-s.obs i ω)⁻¹)] at hright
  rw [Fin.sum_univ_eq_sum_range (fun i ↦ (if s.obs i ω ≤ q.2.2 then 1 else 0 : ℝ))] at hmode
  refine ⟨fun i hi ↦ ⟨(hx i).1,(hx i).2,hfeas ⟨i,Finset.mem_range.mp hi⟩⟩,hleft,hright,?_⟩
  simpa [ecdf,countSet,Set.indicator_apply,div_eq_mul_inv,mul_comm,q] using hmode

theorem rem_sum_difference {p q : Param} {δ : ℝ} (hδ : 0<δ)
    (hp : δ≤p.2.2-p.1 ∧ δ≤p.2.1-p.2.2)
    (hq : δ≤q.2.2-q.1 ∧ δ≤q.2.1-q.2.2) (n : ℕ) (x : ℕ → ℝ) :
    |(∑ i ∈ Finset.range n,leftRem q (x i))-(∑ i ∈ Finset.range n,leftRem p (x i))|
      ≤ (n:ℝ)*(2*totalError q p/δ^2) ∧
    |(∑ i ∈ Finset.range n,rightRem q (x i))-(∑ i ∈ Finset.range n,rightRem p (x i))|
      ≤ (n:ℝ)*(2*totalError q p/δ^2) := by
  constructor
  · rw [← Finset.sum_sub_distrib]
    refine (Finset.abs_sum_le_sum_abs _ _).trans ?_
    have h := Finset.sum_le_sum (fun i (_ : i∈Finset.range n) ↦ leftRem_lipschitz hδ hp hq (x i))
    simpa using h
  · rw [← Finset.sum_sub_distrib]
    refine (Finset.abs_sum_le_sum_abs _ _).trans ?_
    have h := Finset.sum_le_sum (fun i (_ : i∈Finset.range n) ↦ rightRem_lipschitz hδ hp hq (x i))
    simpa using h

set_option maxHeartbeats 800000 in
/-- A single local comparison at the critical radius, followed by the
fixed-cutoff secant bound outside that radius, avoids the preliminary
n^{-1/4} truncation stage. -/
theorem localization_point {a b c A B C : ℝ} {n : ℕ}
    (ha : a<c) (hb : c<b) (hA : A<C) (hB : C<B)
    (x : ℕ → ℝ) (F : ℝ)
    (hx : ∀ i ∈ Finset.range n,a<x i ∧ x i<b ∧ A<x i ∧ x i<B)
    {δ δa δb K U V J H r N : ℝ}
    (hδ : 0<δ) (hδa : 0<δa) (hδb : 0<δb)
    (hgap : δ≤c-a ∧ δ≤b-c ∧ δ≤C-A ∧ δ≤B-C)
    (hnear : |A-a|≤δa ∧ |B-b|≤δb ∧ (a+c)/2≤C ∧ C≤(b+c)/2)
    (hr : 0<r) (hN : 0<N) (hNr : N≤r)
    (hN2 : N^2=(n:ℝ)) (hK : 0<K) (hU : 0≤U) (hV : 0≤V)
    (hJ : 0<J) (hH : 0<H)
    (habsorb : 20/δ^2≤J)
    (hlarge : 2*V+8*U/δ^2 < H*K/r^2)
    (hCDF : |F-(law (a,b,c)).real (Iic C)|≤ U/(4*(b-a)*N)+|C-c|/(4*(b-a)))
    (hcount : |F-(C-A)/(B-A)|≤ U/(4*(b-a)*N))
    (hleft : (∑ i ∈ Finset.range n,leftRem (A,B,C) (x i)) =
      ∑ i ∈ Finset.range n,(x i-A)⁻¹)
    (hright : (∑ i ∈ Finset.range n,rightRem (A,B,C) (x i)) =
      ∑ i ∈ Finset.range n,(B-x i)⁻¹)
    (hscoreA : |(∑ i ∈ Finset.range n,leftRem (a,b,c) (x i))-
      (∑ i ∈ Finset.range n,(x i-a)⁻¹)|≤V*r)
    (hscoreB : |(∑ i ∈ Finset.range n,rightRem (a,b,c) (x i))-
      (∑ i ∈ Finset.range n,(b-x i)⁻¹)|≤V*r)
    (hclearA : ∀ i ∈ Finset.range n,K/r≤x i-a)
    (hclearB : ∀ i ∈ Finset.range n,K/r≤b-x i)
    (hfixedA : 4*J*(n:ℝ) ≤ ∑ i ∈ Finset.range n,(tailInverse δa (x i-a))^2)
    (hfixedB : 4*J*(n:ℝ) ≤ ∑ i ∈ Finset.range n,(tailInverse δb (b-x i))^2)
    (hcritA : 2*(J*(n:ℝ)+H) ≤ ∑ i ∈ Finset.range n,(x i-a)⁻¹^2)
    (hcritB : 2*(J*(n:ℝ)+H) ≤ ∑ i ∈ Finset.range n,(b-x i)⁻¹^2) :
    r*|A-a|≤K ∧ r*|B-b|≤K ∧ N*|C-c|≤8*K+2*U := by
  let E := |A-a|+|B-b|
  let M := |C-c|
  have hE : 0≤E := by dsimp [E]; positivity
  have hM : 0≤M := abs_nonneg _
  have hw : 0<b-a := sub_pos.mpr (ha.trans hb)
  have hmode := mode_error_bound ha hb (hA.trans hB) hA.le hB.le hnear.2.2.1 hnear.2.2.2 hCDF hcount
  change M≤2*E+2*(b-a)*(U/(4*(b-a)*N)+M/(4*(b-a))+U/(4*(b-a)*N)) at hmode
  have hmode' : M≤4*E+2*U/N := by
    have he : 2*(b-a)*(U/(4*(b-a)*N)+M/(4*(b-a))+U/(4*(b-a)*N)) =
        U/N+M/2 := by field_simp; ring
    rw [he] at hmode
    rw [show 2*U/N=2*(U/N) by ring]
    linarith only [hmode]
  have htot : totalError (A,B,C) (a,b,c) ≤ 5*E+2*U/N := by
    change E+M≤_
    linarith
  have hrems := rem_sum_difference hδ (p:=(a,b,c)) (q:=(A,B,C))
    ⟨hgap.1,hgap.2.1⟩ ⟨hgap.2.2.1,hgap.2.2.2⟩ n x
  have hL := two_scale_inverse_change (d:=fun i ↦ x i-a) (z:=a-A)
    (fun i hi ↦ sub_pos.mpr (hx i hi).1)
    (fun i hi ↦ by linarith [(hx i hi).2.2.1])
    hδa hJ.le hH.le (div_pos hK hr) (by simpa [abs_sub_comm] using hnear.1)
    hclearA hfixedA hcritA
  have hR := two_scale_inverse_change (d:=fun i ↦ b-x i) (z:=B-b)
    (fun i hi ↦ sub_pos.mpr (hx i hi).2.1)
    (fun i hi ↦ by linarith [(hx i hi).2.2.2])
    hδb hJ.le hH.le (div_pos hK hr) hnear.2.1 hclearB hfixedB hcritB
  have hLe : (fun i ↦ (x i-a+(a-A))⁻¹)=(fun i ↦ (x i-A)⁻¹) := by
    funext i; congr 1; ring
  have hRe : (fun i ↦ (b-x i+(B-b))⁻¹)=(fun i ↦ (B-x i)⁻¹) := by
    funext i; congr 1; ring
  rw [hLe,←hleft,abs_sub_comm a A] at hL
  rw [hRe,←hright] at hR
  have hLU : |(∑ i ∈ Finset.range n,leftRem (A,B,C) (x i))-
        (∑ i ∈ Finset.range n,(x i-a)⁻¹)| ≤ (n:ℝ)*(2*totalError (A,B,C) (a,b,c)/δ^2)+V*r := by
    rw [show (∑ i ∈ Finset.range n,leftRem (A,B,C) (x i))-
      (∑ i ∈ Finset.range n,(x i-a)⁻¹) =
      ((∑ i ∈ Finset.range n,leftRem (A,B,C) (x i))-(∑ i ∈ Finset.range n,leftRem (a,b,c) (x i)))+
      ((∑ i ∈ Finset.range n,leftRem (a,b,c) (x i))-(∑ i ∈ Finset.range n,(x i-a)⁻¹)) by ring]
    exact (abs_add_le _ _).trans (add_le_add hrems.1 hscoreA)
  have hRU : |(∑ i ∈ Finset.range n,rightRem (A,B,C) (x i))-
        (∑ i ∈ Finset.range n,(b-x i)⁻¹)| ≤ (n:ℝ)*(2*totalError (A,B,C) (a,b,c)/δ^2)+V*r := by
    rw [show (∑ i ∈ Finset.range n,rightRem (A,B,C) (x i))-
      (∑ i ∈ Finset.range n,(b-x i)⁻¹) =
      ((∑ i ∈ Finset.range n,rightRem (A,B,C) (x i))-(∑ i ∈ Finset.range n,rightRem (a,b,c) (x i)))+
      ((∑ i ∈ Finset.range n,rightRem (a,b,c) (x i))-(∑ i ∈ Finset.range n,(b-x i)⁻¹)) by ring]
    exact (abs_add_le _ _).trans (add_le_add hrems.2 hscoreB)
  have hLower := add_le_add (hL.trans hLU) (hR.trans hRU)
  have hcoeff : (n:ℝ)*4*totalError (A,B,C) (a,b,c)/δ^2 ≤ J*(n:ℝ)*E+8*U/δ^2*N := by
    have hh := mul_le_mul_of_nonneg_left htot (show 0≤(n:ℝ)*4/δ^2 by positivity)
    have he : (n:ℝ)*4/δ^2*(5*E+2*U/N) =
        (20/δ^2)*(n:ℝ)*E+8*U/δ^2*N := by rw [←hN2]; field_simp; ring
    rw [he] at hh
    have h := mul_le_mul_of_nonneg_right habsorb (mul_nonneg (Nat.cast_nonneg n) hE)
    ring_nf at hh h ⊢
    linarith only [hh,h]
  have hmin : H*(min |A-a| (K/r)+min |B-b| (K/r)) ≤ 2*V*r+8*U/δ^2*N := by
    change J*(n:ℝ)*|A-a|+H*min |A-a| (K/r)+
      (J*(n:ℝ)*|B-b|+H*min |B-b| (K/r)) ≤
      ((n:ℝ)*(2*totalError (A,B,C) (a,b,c)/δ^2)+V*r)+
      ((n:ℝ)*(2*totalError (A,B,C) (a,b,c)/δ^2)+V*r) at hLower
    dsimp [E] at hcoeff
    ring_nf at hLower hcoeff ⊢
    linarith only [hLower,hcoeff]
  have hlarge' : (2*V+8*U/δ^2)*r < H*(K/r) := by
    rw [show H*K/r^2=(H*(K/r))/r by ring] at hlarge
    exact (lt_div_iff₀ hr).mp hlarge
  have hsmallA : |A-a|≤K/r := by
    by_contra! hn
    rw [min_eq_right hn.le] at hmin
    have h0 := mul_nonneg hH.le (le_min (abs_nonneg (B-b)) (div_nonneg hK.le hr.le))
    have h1 := mul_le_mul_of_nonneg_left hNr (show 0≤8*U/δ^2 by positivity)
    nlinarith only [hmin,h0,h1,hlarge']
  have hsmallB : |B-b|≤K/r := by
    by_contra! hn
    rw [min_eq_right hn.le] at hmin
    have h0 := mul_nonneg hH.le (le_min (abs_nonneg (A-a)) (div_nonneg hK.le hr.le))
    have h1 := mul_le_mul_of_nonneg_left hNr (show 0≤8*U/δ^2 by positivity)
    nlinarith only [hmin,h0,h1,hlarge']
  have h1 := (le_div_iff₀ hr).mp hsmallA
  have h2 := (le_div_iff₀ hr).mp hsmallB
  refine ⟨by linarith [mul_comm r |A-a|],by linarith [mul_comm r |B-b|],?_⟩
  have hN1 := mul_le_mul_of_nonneg_left hmode' hN.le
  have hN2' := mul_le_mul_of_nonneg_right hNr hE
  have hEq : N*(2*U/N)=2*U := by field_simp
  dsimp [E,M] at hN1 hN2'
  nlinarith only [hN1,hN2',hEq,h1,h2]

private theorem vanishing_union {A B : ℕ → Set Ω}
    (ha : Tendsto (fun n ↦ P (A n)) atTop (𝓝 0))
    (hb : Tendsto (fun n ↦ P (B n)) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P (A n ∪ B n)) atTop (𝓝 0) :=
  tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds
    (by simpa only [zero_add] using ha.add hb) (fun _ ↦ bot_le) (fun n ↦ measure_union_le _ _)

private theorem vanishing_measure_of_real {A : ℕ → Set Ω}
    (ha : Tendsto (fun n ↦ P.real (A n)) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P (A n)) atTop (𝓝 0) := by
  have hh := ENNReal.tendsto_ofReal ha
  rw [ENNReal.ofReal_zero] at hh
  exact hh.congr fun n ↦ ENNReal.ofReal_toReal (measure_ne_top _ _)

private theorem relative_ecdf_radius {ν : Measure ℝ} [IsProbabilityMeasure ν]
    (s : IIDSample P ν) (c L ε : ℝ) (hL : 0≤L) (hε : 0<ε)
    (hF : ∀ x y : ℝ, x≤y → ν.real (Iic y)-ν.real (Iic x)≤L*(y-x))
    {η : ℝ≥0∞} (hη : 0<η) :
    ∃ D>0, ∀ n>0, P {ω | ¬ ∀ x : ℝ, |ecdf s n ω x-ν.real (Iic x)|≤
      (2*ε+L)*D/Real.sqrt (n:ℝ)+ε*|x-c|}<η := by
  let Z := ∑' j : ℕ, 1/((j:ℝ)+1)^2
  have h : Tendsto (fun D : ℝ ↦ 2*ENNReal.ofReal (Z/(ε*D)^2)) atTop (𝓝 0) := by
    have ht : Tendsto (fun D : ℝ ↦ (ε*D)^2) atTop atTop :=
      (tendsto_pow_atTop (by norm_num : (2:ℕ)≠0)).comp
        (tendsto_id.const_mul_atTop hε)
    have h' := ENNReal.tendsto_ofReal (ht.inv_tendsto_atTop.const_mul (2*Z))
    simp only [mul_zero,ENNReal.ofReal_zero] at h'
    refine h'.congr fun D ↦ ?_
    change ENNReal.ofReal (2*Z*((ε*D)^2)⁻¹)=_
    rw [show 2*Z*((ε*D)^2)⁻¹=2*(Z/(ε*D)^2) by ring,
      ENNReal.ofReal_mul (by norm_num : (0:ℝ)≤2)]
    norm_num
  obtain ⟨D,hD,hD'⟩ := ((eventually_gt_atTop (0:ℝ)).and
    (h.eventually (Iio_mem_nhds hη))).exists
  exact ⟨D,hD,fun n hn ↦ (relative_ecdf s hn c L ε D hL hε hD hF).trans_lt hD'⟩

private theorem normalized_truth_scores {a b c : ℝ} (ha : a<c) (hb : c<b)
    (s : IIDSample P (law (a,b,c))) :
    (TendstoInMeasure P (fun n ω ↦
      ((∑ i ∈ Finset.range n,leftRem (a,b,c) (s.obs i ω))-
        (∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹))/rate n +
      Edge.score (law (0,b-a,c-a)) 2 (rate n) n (fun i ↦ s.obs i ω-a) 0)
      atTop (fun _ ↦ 0)) ∧
    (TendstoInMeasure P (fun n ω ↦
      ((∑ i ∈ Finset.range n,rightRem (a,b,c) (s.obs i ω))-
        (∑ i ∈ Finset.range n,(b-s.obs i ω)⁻¹))/rate n +
      Edge.score (law (0,b-a,b-c)) 2 (rate n) n (fun i ↦ b-s.obs i ω) 0)
      atTop (fun _ ↦ 0)) := by
  let := law_probability (p := (a,b,c)) ha hb
  constructor
  · have hh := remainder_sum_negligible s (leftRem_measurable _) (leftRem_memLp ha hb)
    rw [leftRem_mean ha hb] at hh
    convert hh using 1
    funext n ω
    simp only [Edge.score,show (2:ℝ)-1=1 by norm_num,one_mul,add_zero,mul_inv,← Finset.mul_sum,
      div_eq_mul_inv]
    ring
  · have hh := remainder_sum_negligible s (rightRem_measurable _) (rightRem_memLp ha hb)
    rw [rightRem_mean ha hb] at hh
    convert hh using 1
    funext n ω
    simp only [Edge.score,show (2:ℝ)-1=1 by norm_num,one_mul,add_zero,mul_inv,← Finset.mul_sum,
      div_eq_mul_inv]
    ring

set_option maxHeartbeats 1200000 in
/-- Mixed-rate localization of every consistent sequence of global
fits, using a critical-radius secant comparison rather than
a preliminary intermediate-rate box. -/
theorem localization (ha : p.1 < p.2.2) (hb : p.2.2 < p.2.1)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω Param)
    (hm : GlobalFits s m) (hc : Consistent P m.estimate p) :
    BoundedInProbability P (scaledError m p) := by
  rcases p with ⟨a,b,c⟩
  change a<c at ha
  change c<b at hb
  let ν := law (a,b,c)
  let := law_probability (p := (a,b,c)) ha hb
  let := law_probability (p := (0,b-a,c-a)) (sub_pos.mpr ha) (show c-a<b-a by linarith)
  let := law_probability (p := (0,b-a,b-c)) (sub_pos.mpr hb) (show b-c<b-a by linarith)
  let r := rate
  let N (n : ℕ) := Real.sqrt (n:ℝ)
  let W := b-a
  have hW : 0<W := sub_pos.mpr (ha.trans hb)
  let δ := min (c-a) (b-c)/4
  have hδ : 0<δ := div_pos (lt_min (sub_pos.mpr ha) (sub_pos.mpr hb)) (by norm_num)
  have hδ1 : 4*δ≤c-a := by dsimp [δ]; linarith [min_le_left (c-a) (b-c)]
  have hδ2 : 4*δ≤b-c := by dsimp [δ]; linarith [min_le_right (c-a) (b-c)]
  let J := 20/δ^2+1
  have hJ : 0<J := by dsimp [J]; positivity
  let ka := 1/((b-a)*(c-a))
  let kb := 1/((b-a)*(b-c))
  have hka : 0<ka := div_pos (by norm_num) (mul_pos hW (sub_pos.mpr ha))
  have hkb : 0<kb := div_pos (by norm_num) (mul_pos hW (sub_pos.mpr hb))
  let κ := min ka kb
  have hκ : 0<κ := lt_min hka hkb
  have hEdgeA := zero_left_edge (w:=b-a) (sub_pos.mpr ha) (show c-a<b-a by linarith)
  have hEdgeB := zero_left_edge (w:=b-a) (sub_pos.mpr hb) (show b-c<b-a by linarith)
  have hDensityA := zero_left_density (w:=b-a) (sub_pos.mpr ha) (show c-a<b-a by linarith)
  have hDensityB := zero_left_density (w:=b-a) (sub_pos.mpr hb) (show b-c<b-a by linarith)
  obtain ⟨δa,hδa,hfixedA⟩ := fixed_curvature_cutoff hEdgeA hDensityA (leftSample s) J hJ
  obtain ⟨δb,hδb,hfixedB⟩ := fixed_curvature_cutoff hEdgeB hDensityB (rightSample s) J hJ
  let ρ := min δ (min δa δb)
  have hρ : 0<ρ := lt_min hδ (lt_min hδa hδb)
  have hρδ : ρ≤δ := min_le_left _ _
  have hρa : ρ≤δa := (min_le_right _ _).trans (min_le_left _ _)
  have hρb : ρ≤δb := (min_le_right _ _).trans (min_le_right _ _)
  let LA n ω := Edge.score (law (0,b-a,c-a)) 2 (r n) n (fun i ↦ s.obs i ω-a) 0
  let LB n ω := Edge.score (law (0,b-a,b-c)) 2 (r n) n (fun i ↦ b-s.obs i ω) 0
  have hLA : BoundedInProbability P LA := by
    apply boundedInProbability_of_limit (left_critical_score ha hb s 0)
  have hLB : BoundedInProbability P LB := by
    apply boundedInProbability_of_limit (right_critical_score ha hb s 0)
  let L := 2/W
  let ε := 1/(4*W)
  have hL : 0≤L := div_nonneg (by norm_num) hW.le
  have hε : 0<ε := div_pos (by norm_num) (mul_pos (by norm_num) hW)
  intro η hη
  have hη2 : 0<η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  have hη4 : 0<(η/2)/2 := ENNReal.div_pos_iff.mpr ⟨hη2.ne',by simp⟩
  have hη8 : 0<((η/2)/2)/2 := ENNReal.div_pos_iff.mpr ⟨hη4.ne',by simp⟩
  obtain ⟨Va,hVa,hVaTail⟩ := hLA (((η/2)/2)/2) hη8
  obtain ⟨Vb,hVb,hVbTail⟩ := hLB (((η/2)/2)/2) hη8
  let V := max Va Vb+1
  have hV : 0≤V := by dsimp [V]; linarith [le_max_left Va Vb]
  obtain ⟨D,hD,hCDF⟩ := relative_ecdf_radius s c L ε hL hε (truth_cdf_lipschitz ha hb) hη4
  let U := 4*W*((2*ε+L)*D+1)
  have hU : 0≤U := by dsimp [U]; positivity
  let K := (2*V+8*U/δ^2+1)/(κ/8)
  have hK : 0<K := by dsimp [K]; positivity
  let bound := 8*K+2*U
  refine ⟨bound,by dsimp [bound]; positivity,?_⟩
  let Anear n := {ω | ρ≤dist (m.estimate n ω) (a,b,c)}
  have hNear : Tendsto (fun n ↦ P (Anear n)) atTop (𝓝 0) :=
    (tendstoInMeasure_iff_dist.mp hc) ρ hρ
  let RA n ω := ((∑ i ∈ Finset.range n,leftRem (a,b,c) (s.obs i ω))-
        (∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹))/r n + LA n ω
  let RB n ω := ((∑ i ∈ Finset.range n,rightRem (a,b,c) (s.obs i ω))-
        (∑ i ∈ Finset.range n,(b-s.obs i ω)⁻¹))/r n + LB n ω
  let Arem n := {ω | 1≤|RA n ω|}
  let Brem n := {ω | 1≤|RB n ω|}
  have hremA : Tendsto (fun n ↦ P (Arem n)) atTop (𝓝 0) := by
    simpa only [Arem,RA,LA,r,Real.norm_eq_abs,sub_zero] using
      (tendstoInMeasure_iff_norm.mp (normalized_truth_scores ha hb s).1 1 (by norm_num))
  have hremB : Tendsto (fun n ↦ P (Brem n)) atTop (𝓝 0) := by
    simpa only [Brem,RB,LB,r,Real.norm_eq_abs,sub_zero] using
      (tendstoInMeasure_iff_norm.mp (normalized_truth_scores ha hb s).2 1 (by norm_num))
  let Afixed n := {ω | (∑ i ∈ Finset.range n,(tailInverse δa (s.obs i ω-a))^2)<4*J*(n:ℝ)}
  let Bfixed n := {ω | (∑ i ∈ Finset.range n,(tailInverse δb (b-s.obs i ω))^2)<4*J*(n:ℝ)}
  have hfixedA' : Tendsto (fun n ↦ P (Afixed n)) atTop (𝓝 0) := hfixedA
  have hfixedB' : Tendsto (fun n ↦ P (Bfixed n)) atTop (𝓝 0) := hfixedB
  let Acrit n := {ω | (∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹^2)/(r n)^2<κ/2}
  let Bcrit n := {ω | (∑ i ∈ Finset.range n,(b-s.obs i ω)⁻¹^2)/(r n)^2<κ/2}
  have hcritA : Tendsto (fun n ↦ P (Acrit n)) atTop (𝓝 0) := by
    have h := (tendstoInMeasure_iff_norm.mp (left_square_lln ha hb s) (κ/2) (by positivity))
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds h
      (fun _ ↦ bot_le) ?_
    intro n
    apply measure_mono
    intro ω hw
    change (∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹^2)/(r n)^2<κ/2 at hw
    change κ/2≤‖(∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹^2)/(r n)^2-ka‖
    rw [Real.norm_eq_abs,abs_of_nonpos (by linarith [min_le_left ka kb])]
    linarith [min_le_left ka kb]
  have hcritB : Tendsto (fun n ↦ P (Bcrit n)) atTop (𝓝 0) := by
    have h := (tendstoInMeasure_iff_norm.mp (right_square_lln ha hb s) (κ/2) (by positivity))
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds h
      (fun _ ↦ bot_le) ?_
    intro n
    apply measure_mono
    intro ω hw
    change (∑ i ∈ Finset.range n,(b-s.obs i ω)⁻¹^2)/(r n)^2<κ/2 at hw
    change κ/2≤‖(∑ i ∈ Finset.range n,(b-s.obs i ω)⁻¹^2)/(r n)^2-kb‖
    rw [Real.norm_eq_abs,abs_of_nonpos (by linarith [min_le_right ka kb])]
    linarith [min_le_right ka kb]
  let Aclear n := {ω | ∃ i : Fin n,s.obs i ω-a≤K/r n}
  let Bclear n := {ω | ∃ i : Fin n,b-s.obs i ω≤K/r n}
  have hclearA : Tendsto (fun n ↦ P (Aclear n)) atTop (𝓝 0) :=
    vanishing_measure_of_real (Edge.Gaussian.critical_clearance hEdgeA (leftSample s) K hK)
  have hclearB : Tendsto (fun n ↦ P (Bclear n)) atTop (𝓝 0) :=
    vanishing_measure_of_real (Edge.Gaussian.critical_clearance hEdgeB (rightSample s) K hK)
  let Bad n := Anear n ∪ (Arem n ∪ (Brem n ∪ (Afixed n ∪ (Bfixed n ∪
    (Acrit n ∪ (Bcrit n ∪ (Aclear n ∪ Bclear n)))))))
  have hBad : Tendsto (fun n ↦ P (Bad n)) atTop (𝓝 0) :=
    vanishing_union hNear (vanishing_union hremA (vanishing_union hremB
      (vanishing_union hfixedA' (vanishing_union hfixedB' (vanishing_union hcritA
        (vanishing_union hcritB (vanishing_union hclearA hclearB)))))))
  let Cbad n := {ω | ¬ ∀ x : ℝ,|ecdf s n ω x-ν.real (Iic x)|≤
    (2*ε+L)*D/N n+ε*|x-c|}
  let SbadA n := {ω | Va<‖LA n ω‖}
  let SbadB n := {ω | Vb<‖LB n ω‖}
  have hlog := Real.tendsto_log_atTop.comp tendsto_natCast_atTop_atTop
  filter_upwards [eventually_ge_atTop (2:ℕ),hVaTail,hVbTail,
    hBad.eventually (Iio_mem_nhds hη2),hlog.eventually (eventually_gt_atTop (max 1 (8*J/κ)))] with
      n hn hsa hsb hbad hlogn
  have hn0 : 0<n := by omega
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn0
  have hN : 0<N n := Real.sqrt_pos.mpr hn'
  have hlog1 : 1<Real.log (n:ℝ) := (le_max_left _ _).trans_lt hlogn
  have hr : 0<r n := Real.sqrt_pos.mpr (mul_pos hn' (by linarith))
  have hr2 : (r n)^2=(n:ℝ)*Real.log n := Real.sq_sqrt (mul_nonneg hn'.le (by linarith))
  have hN2 : (N n)^2=(n:ℝ) := Real.sq_sqrt hn'.le
  have hNr : N n≤r n := Real.sqrt_le_sqrt (by nlinarith)
  have hN1 : 1≤N n := by
    change 1≤Real.sqrt (n:ℝ)
    rw [← Real.sqrt_one]
    exact Real.sqrt_le_sqrt (by exact_mod_cast (show 1≤n by omega))
  have hsub : {ω | bound<‖scaledError m (a,b,c) n ω‖} ≤ᵐ[P]
      ((SbadA n ∪ SbadB n) ∪ Cbad n) ∪ Bad n := by
    filter_upwards [fit_equations_ae ha hb s m hm hn0] with ω hEq
    intro hbadfit
    by_contra hnot
    have hnS : ω∉(SbadA n ∪ SbadB n) ∧ ω∉Cbad n ∧ ω∉Bad n := by
      exact ⟨fun h ↦ hnot (Or.inl (Or.inl h)),fun h ↦ hnot (Or.inl (Or.inr h)),fun h ↦ hnot (Or.inr h)⟩
    have hgood : ω∉Anear n ∧ ω∉Arem n ∧ ω∉Brem n ∧ ω∉Afixed n ∧ ω∉Bfixed n ∧
        ω∉Acrit n ∧ ω∉Bcrit n ∧ ω∉Aclear n ∧ ω∉Bclear n := by
      simpa only [Bad,mem_union,not_or] using hnS.2.2
    let q := m.estimate n ω
    have hnear : dist q (a,b,c)<ρ := lt_of_not_ge hgood.1
    rw [Prod.dist_eq,Prod.dist_eq,max_lt_iff,max_lt_iff,Real.dist_eq,Real.dist_eq,Real.dist_eq] at hnear
    have hna := abs_lt.mp hnear.1
    have hnb := abs_lt.mp hnear.2.1
    have hnc := abs_lt.mp hnear.2.2
    have hgap1 : δ≤q.2.2-q.1 := by linarith [hna.2,hnc.1]
    have hgap2 : δ≤q.2.1-q.2.2 := by linarith [hnb.1,hnc.2]
    have hq1 : q.1<q.2.2 := by linarith
    have hq2 : q.2.2<q.2.1 := by linarith
    have hEq' := hEq ⟨hq1,hq2⟩
    have hscoreA : |((∑ i ∈ Finset.range n,leftRem (a,b,c) (s.obs i ω))-
          (∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹))/r n|≤V := by
      have h1 : |RA n ω|≤1 := (lt_of_not_ge hgood.2.1).le
      have h2 : |LA n ω|≤Va := le_of_not_gt (fun h ↦ hnS.1 (Or.inl h))
      change |((∑ i ∈ Finset.range n,leftRem (a,b,c) (s.obs i ω))-
          (∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹))/r n+LA n ω|≤1 at h1
      have h := abs_sub (RA n ω) (LA n ω)
      rw [show RA n ω-LA n ω=((∑ i ∈ Finset.range n,leftRem (a,b,c) (s.obs i ω))-
          (∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹))/r n by dsimp [RA]; ring] at h
      dsimp [V]
      linarith [show |RA n ω|≤1 from (lt_of_not_ge hgood.2.1).le,le_max_left Va Vb]
    have hscoreB : |((∑ i ∈ Finset.range n,rightRem (a,b,c) (s.obs i ω))-
          (∑ i ∈ Finset.range n,(b-s.obs i ω)⁻¹))/r n|≤V := by
      have h1 : |RB n ω|≤1 := (lt_of_not_ge hgood.2.2.1).le
      have h2 : |LB n ω|≤Vb := le_of_not_gt (fun h ↦ hnS.1 (Or.inr h))
      have h := abs_sub (RB n ω) (LB n ω)
      rw [show RB n ω-LB n ω=((∑ i ∈ Finset.range n,rightRem (a,b,c) (s.obs i ω))-
          (∑ i ∈ Finset.range n,(b-s.obs i ω)⁻¹))/r n by dsimp [RB]; ring] at h
      dsimp [V]
      linarith [le_max_right Va Vb]
    rw [abs_div,abs_of_pos hr] at hscoreA hscoreB
    have hFA : |ecdf s n ω q.2.2-ν.real (Iic q.2.2)|≤(2*ε+L)*D/N n+ε*|q.2.2-c| :=
      (not_not.mp hnS.2.1) q.2.2
    have hUeq : U/(4*(b-a)*N n)=((2*ε+L)*D+1)/N n := by
      dsimp only [U,W]
      have hw : b-a ≠ 0 := sub_ne_zero.mpr (ha.trans hb).ne'
      field_simp [hw,hN.ne']
    have hcdf' : |ecdf s n ω q.2.2-ν.real (Iic q.2.2)|≤
        U/(4*(b-a)*N n)+|q.2.2-c|/(4*(b-a)) := by
      rw [hUeq,show |q.2.2-c|/(4*(b-a))=ε*|q.2.2-c| by dsimp [ε,W]; ring]
      rw [show ((2*ε+L)*D+1)/N n=(2*ε+L)*D/N n+1/N n by ring]
      linarith only [hFA,div_nonneg (by norm_num : 0≤(1:ℝ)) hN.le]
    have hcount : |ecdf s n ω q.2.2-(q.2.2-q.1)/(q.2.1-q.1)|≤U/(4*(b-a)*N n) := by
      apply hEq'.2.2.2.trans
      rw [hUeq]
      have h1 : (n:ℝ)⁻¹≤(N n)⁻¹ := (inv_le_inv₀ hn' hN).mpr (by nlinarith)
      have h2 : (N n)⁻¹≤((2*ε+L)*D+1)/N n := by
        rw [← one_div]
        exact div_le_div_of_nonneg_right (by nlinarith [mul_nonneg (show 0≤2*ε+L by positivity) hD.le]) hN.le
      exact h1.trans h2
    have hH : 0<(κ/8)*(r n)^2 := mul_pos (by positivity) (sq_pos_of_pos hr)
    have hJcrit : 2*(J*(n:ℝ)+(κ/8)*(r n)^2)≤κ/2*(r n)^2 := by
      rw [hr2]
      have h := (div_lt_iff₀ hκ).mp ((le_max_right 1 (8*J/κ)).trans_lt hlogn)
      have h' := mul_le_mul_of_nonneg_right h.le hn'.le
      change 8*J*(n:ℝ) ≤ Real.log (n:ℝ)*κ*(n:ℝ) at h'
      nlinarith only [h']
    have hCritA : 2*(J*(n:ℝ)+(κ/8)*(r n)^2) ≤ ∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹^2 :=
      hJcrit.trans ((le_div_iff₀ (sq_pos_of_pos hr)).mp (le_of_not_gt hgood.2.2.2.2.2.1))
    have hCritB : 2*(J*(n:ℝ)+(κ/8)*(r n)^2) ≤ ∑ i ∈ Finset.range n,(b-s.obs i ω)⁻¹^2 :=
      hJcrit.trans ((le_div_iff₀ (sq_pos_of_pos hr)).mp (le_of_not_gt hgood.2.2.2.2.2.2.1))
    have hlarge : 2*V+8*U/δ^2 < ((κ/8)*(r n)^2)*K/(r n)^2 := by
      rw [show ((κ/8)*(r n)^2)*K/(r n)^2=(κ/8)*K by field_simp]
      dsimp [K]
      field_simp [hκ.ne']
      <;> nlinarith
    have hh := localization_point ha hb hq1 hq2 (fun i ↦ s.obs i ω) (ecdf s n ω q.2.2)
      hEq'.1 hδ hδa hδb ⟨by linarith,by linarith,hgap1,hgap2⟩
      ⟨hnear.1.le.trans hρa,hnear.2.1.le.trans hρb,by linarith,by linarith⟩
      hr hN hNr hN2 hK hU hV hJ hH (by dsimp [J]; linarith) hlarge hcdf' hcount
      hEq'.2.1 hEq'.2.2.1 ((div_le_iff₀ hr).mp hscoreA) ((div_le_iff₀ hr).mp hscoreB)
      (fun i hi ↦ (lt_of_not_ge (fun h ↦ hgood.2.2.2.2.2.2.2.1 ⟨⟨i,Finset.mem_range.mp hi⟩,h⟩)).le)
      (fun i hi ↦ (lt_of_not_ge (fun h ↦ hgood.2.2.2.2.2.2.2.2 ⟨⟨i,Finset.mem_range.mp hi⟩,h⟩)).le)
      (le_of_not_gt hgood.2.2.2.1) (le_of_not_gt hgood.2.2.2.2.1) hCritA hCritB
    have hnorm : ‖scaledError m (a,b,c) n ω‖≤bound := by
      unfold scaledError
      rw [Prod.norm_def,Prod.norm_def,Real.norm_eq_abs,Real.norm_eq_abs,Real.norm_eq_abs,
        abs_mul,abs_mul,abs_mul,abs_of_pos hr,abs_of_pos hN]
      exact max_le (hh.1.trans (by dsimp [bound]; linarith)) (max_le
        (hh.2.1.trans (by dsimp [bound]; linarith)) hh.2.2)
    exact not_lt_of_ge hnorm hbadfit
  have hCbad : P (Cbad n)<(η/2)/2 := hCDF n hn0
  have hS : P (SbadA n∪SbadB n)<(η/2)/2 := by
    apply (measure_union_le _ _).trans_lt
    simpa only [ENNReal.add_halves] using ENNReal.add_lt_add hsa hsb
  have hSC : P ((SbadA n∪SbadB n)∪Cbad n)<η/2 := by
    apply (measure_union_le _ _).trans_lt
    simpa only [ENNReal.add_halves] using ENNReal.add_lt_add hS hCbad
  apply (measure_mono_ae hsub).trans_lt
  apply (measure_union_le _ _).trans_lt
  simpa only [ENNReal.add_halves] using ENNReal.add_lt_add hSC hbad

/-- The population mode equation has the correct sensitivity 1/w,
including the join. Its residual is quadratic on either side. -/
theorem mode_cdf_taylor {a b c x : ℝ} (ha : a<c) (hb : c<b)
    (hx : a≤x) (hy : x≤b) :
    |(law (a,b,c)).real (Iic x)-(law (a,b,c)).real (Iic c)-2/(b-a)*(x-c)| ≤
      max (1/((b-a)*(c-a))) (1/((b-a)*(b-c)))*(x-c)^2 := by
  rw [cdf_eq_formula (p:=(a,b,c)) ha hb hx hy,cdf_eq_formula (p:=(a,b,c)) ha hb ha.le hb.le]
  unfold cdfFormula
  simp only [ite_eq_left (le_refl c)]
  have hw : 0<b-a := sub_pos.mpr (ha.trans hb)
  have hl : 0<c-a := sub_pos.mpr ha
  have hr : 0<b-c := sub_pos.mpr hb
  by_cases hxc : x≤c
  · rw [ite_eq_left hxc]
    have he : (x-a)^2/((b-a)*(c-a))-(c-a)^2/((b-a)*(c-a))-2/(b-a)*(x-c)=
        (x-c)^2/((b-a)*(c-a)) := by field_simp; ring
    rw [he,abs_of_nonneg (div_nonneg (sq_nonneg _) (mul_nonneg hw.le hl.le))]
    rw [div_eq_mul_inv,mul_comm]
    exact mul_le_mul_of_nonneg_right (by rw [← one_div]; exact le_max_left _ _) (sq_nonneg _)
  · rw [ite_eq_right hxc]
    have he : 1-(b-x)^2/((b-a)*(b-c))-(c-a)^2/((b-a)*(c-a))-2/(b-a)*(x-c)=
        -((x-c)^2/((b-a)*(b-c))) := by field_simp; ring
    rw [he,abs_neg,abs_of_nonneg (div_nonneg (sq_nonneg _) (mul_nonneg hw.le hr.le))]
    rw [div_eq_mul_inv,mul_comm]
    exact mul_le_mul_of_nonneg_right (by rw [← one_div]; exact le_max_right _ _) (sq_nonneg _)

theorem mode_oracle_identity {a b c : ℝ} (ha : a<c) (hb : c<b)
    (s : IIDSample P (law (a,b,c))) {n : ℕ} (hn : 0<n) (ω : Ω) :
    ((c-a)*(b-c))*normalizedScore s (modeScore (a,b,c)) n ω =
      -(b-a)*Real.sqrt (n:ℝ)*(ecdf s n ω c-(law (a,b,c)).real (Iic c)) := by
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have hs := Real.sqrt_pos.mpr hn'
  have hF : (law (a,b,c)).real (Iic c)=(c-a)/(b-a) := by
    rw [cdf_eq_formula (p:=(a,b,c)) ha hb ha.le hb.le]
    unfold cdfFormula
    simp only [ite_eq_left (le_refl c)]
    field_simp [sub_ne_zero.mpr ha.ne']
  have hscore (x : ℝ) : modeScore (a,b,c) x =
      1/(b-c)-(b-a)/((c-a)*(b-c))*(Iic c).indicator (fun _ ↦ (1:ℝ)) x := by
    unfold modeScore
    by_cases hx : x≤c
    · simp [hx]
      field_simp [sub_ne_zero.mpr ha.ne',sub_ne_zero.mpr hb.ne']
      ring
    · simp [hx]
  rw [hF]
  unfold normalizedScore ecdf countSet
  simp only [smul_eq_mul,hscore,Finset.sum_sub_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul,← Finset.mul_sum]
  field_simp [sub_ne_zero.mpr ha.ne',sub_ne_zero.mpr hb.ne',sub_ne_zero.mpr (ha.trans hb).ne',hs.ne',hn'.ne']
  rw [Real.sq_sqrt hn'.le]
  ring

theorem mode_linearization_point {a b c A B C F Fc inc : ℝ}
    (ha : a<c) (hb : c<b) (hA : A<C) (hB : C<B)
    (hx : a≤C) (hy : C≤b) (N : ℝ) (hN : 0≤N)
    (hinc : inc=F-(law (a,b,c)).real (Iic C)-(Fc-(law (a,b,c)).real (Iic c))) :
    |N*(C-c)+(b-a)*N*(Fc-(law (a,b,c)).real (Iic c))| ≤
      (b-a)*N*|F-(C-A)/(B-A)| + N*(|A-a|+|B-b|)+
      (b-a)*N*|inc|+
      (b-a)*N*max (1/((b-a)*(c-a))) (1/((b-a)*(b-c)))*(C-c)^2 := by
  let w := b-a
  have hw : 0<w := sub_pos.mpr (ha.trans hb)
  let e := (law (a,b,c)).real (Iic C)-(law (a,b,c)).real (Iic c)-2/w*(C-c)
  have he : |e|≤max (1/((b-a)*(c-a))) (1/((b-a)*(b-c)))*(C-c)^2 :=
    mode_cdf_taylor ha hb hx hy
  have hF0 : (law (a,b,c)).real (Iic c)=(c-a)/w := by
    rw [cdf_eq_formula (p:=(a,b,c)) ha hb ha.le hb.le]
    unfold cdfFormula w
    simp only [ite_eq_left (le_refl c)]
    field_simp [sub_ne_zero.mpr ha.ne']
  have hfrac := mode_fraction_perturbation (ha.trans hb) (hA.trans hB) hA.le hB.le
  have hEq : N*(C-c)+w*N*(Fc-(law (a,b,c)).real (Iic c)) =
      w*N*((F-(C-A)/(B-A))+((C-A)/(B-A)-(C-a)/w)-inc-e) := by
    dsimp [e]
    rw [hinc,hF0]
    field_simp [hw.ne']
    ring
  change |N*(C-c)+w*N*(Fc-(law (a,b,c)).real (Iic c))|≤_
  rw [hEq,abs_mul,abs_of_nonneg (mul_nonneg hw.le hN)]
  have hbound : |(F-(C-A)/(B-A))+((C-A)/(B-A)-(C-a)/w)-inc-e|≤
      |F-(C-A)/(B-A)|+(|A-a|+|B-b|)/w+|inc|+
      max (1/((b-a)*(c-a))) (1/((b-a)*(b-c)))*(C-c)^2 := by
    calc
      _ ≤ |(F-(C-A)/(B-A))+((C-A)/(B-A)-(C-a)/w)-inc|+|e| := abs_sub _ _
      _ ≤ (|(F-(C-A)/(B-A))+((C-A)/(B-A)-(C-a)/w)|+|inc|)+|e| :=
        add_le_add_left (abs_sub _ _) _
      _ ≤ _ := by
        have h := abs_add_le (F-(C-A)/(B-A)) ((C-A)/(B-A)-(C-a)/w)
        linarith [hfrac]
  refine (mul_le_mul_of_nonneg_left hbound (mul_nonneg hw.le hN)).trans_eq ?_
  dsimp [w]
  field_simp [sub_ne_zero.mpr (ha.trans hb).ne']

/-- The normalized inverse secant coefficient is uniformly close to
the truth square sum whenever the relative shifts are small. -/
theorem secant_square_bound {d : ℕ → ℝ} {n : ℕ} {r z η : ℝ}
    (hr : 0<r) (hη : 0≤η) (hη2 : η≤1/2)
    (hd : ∀ i ∈ Finset.range n,0<d i)
    (hz : ∀ i ∈ Finset.range n,|z|≤η*d i) :
    |(∑ i ∈ Finset.range n,(d i*(d i+z))⁻¹)/r^2-
      (∑ i ∈ Finset.range n,(d i)⁻¹^2)/r^2| ≤
      2*η*((∑ i ∈ Finset.range n,(d i)⁻¹^2)/r^2) := by
  rw [← sub_div,abs_div,abs_of_nonneg (sq_nonneg r),← Finset.sum_sub_distrib]
  have hs := (Finset.abs_sum_le_sum_abs (s:=Finset.range n)
      (fun i ↦ (d i*(d i+z))⁻¹-(d i)⁻¹^2)).trans
    (Finset.sum_le_sum (fun i hi ↦ Edge.Gaussian.shift_error (hd i hi) hη hη2 (hz i hi)))
  apply (div_le_div_of_nonneg_right hs (sq_nonneg r)).trans_eq
  rw [← Finset.mul_sum]
  ring

/-- The inverse-information linearization at a feasible zero of the
endpoint score. The bounded branch correction is explicit. -/
theorem inverse_linearization_point {d : ℕ → ℝ} {n : ℕ} {r z k S R0 R1 : ℝ}
    (hr : 0<r) (hk : 0<k) (hd : ∀ i ∈ Finset.range n,0<d i)
    (hz : ∀ i ∈ Finset.range n,0<d i+z)
    (hfit : R1=∑ i ∈ Finset.range n,(d i+z)⁻¹) :
    |r*z-S/k| ≤ (|r*z| *
      |(∑ i ∈ Finset.range n,(d i*(d i+z))⁻¹)/r^2-k|+
      |(R0-∑ i ∈ Finset.range n,(d i)⁻¹)/r+S|+|R1-R0|/r)/k := by
  let Q := (∑ i ∈ Finset.range n,(d i*(d i+z))⁻¹)/r^2
  let T := (R0-∑ i ∈ Finset.range n,(d i)⁻¹)/r+S
  have h := inverse_change hd hz
  rw [← hfit] at h
  have hh : R1-∑ i ∈ Finset.range n,(d i)⁻¹ = -r*(r*z*Q) := by
    rw [h]
    dsimp [Q]
    field_simp
  have he : r*z-S/k= (-(r*z)*(Q-k)-T-(R1-R0)/r)/k := by
    apply (eq_div_iff hk.ne').mpr
    dsimp [T]
    have hh' := congrArg (fun t : ℝ ↦ t/r) hh
    have hEq : -r*(r*z*Q)/r= -(r*z*Q) := by field_simp
    rw [hEq] at hh'
    rw [sub_mul,div_mul_cancel₀ _ hk.ne']
    rw [sub_div] at hh'
    rw [sub_div,sub_div]
    nlinarith only [hh']
  rw [he,abs_div,abs_of_pos hk]
  apply div_le_div_of_nonneg_right _ hk.le
  have ha := abs_sub (-(r*z)*(Q-k)-T) ((R1-R0)/r)
  have hb := abs_sub (-(r*z)*(Q-k)) T
  rw [abs_mul,abs_neg] at hb
  rw [abs_div,abs_of_pos hr] at ha
  dsimp [Q,T] at *
  linarith only [ha,hb]

set_option maxHeartbeats 2000000 in
theorem linearization (ha : p.1 < p.2.2) (hb : p.2.2 < p.2.1)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω Param)
    (hm : GlobalFits s m) (hc : Consistent P m.estimate p)
    (ht : BoundedInProbability P (scaledError m p)) :
    TendstoInMeasure P (fun n ω ↦ scaledError m p n ω-oracleVector s n ω)
      atTop (fun _ ↦ 0) := by
  rcases p with ⟨a,b,c⟩
  change a<c at ha
  change c<b at hb
  let := law_probability (p:=(a,b,c)) ha hb
  let := law_probability (p := (0,b-a,c-a)) (sub_pos.mpr ha) (show c-a<b-a by linarith)
  let := law_probability (p := (0,b-a,b-c)) (sub_pos.mpr hb) (show b-c<b-a by linarith)
  let W := b-a
  let ka := 1/(W*(c-a))
  let kb := 1/(W*(b-c))
  let M := max ka kb
  let κ := min ka kb
  let δ := min (c-a) (b-c)/4
  let N (n : ℕ) := Real.sqrt (n:ℝ)
  let r := rate
  have hW : 0<W := sub_pos.mpr (ha.trans hb)
  have hka : 0<ka := by dsimp [ka,W]; positivity
  have hkb : 0<kb := by dsimp [kb,W]; positivity
  have hM : 0<M := lt_of_lt_of_le hka (le_max_left _ _)
  have hκ : 0<κ := lt_min hka hkb
  have hδ : 0<δ := by dsimp [δ]; positivity
  have hδa : 4*δ≤c-a := by dsimp [δ]; linarith [min_le_left (c-a) (b-c)]
  have hδb : 4*δ≤b-c := by dsimp [δ]; linarith [min_le_right (c-a) (b-c)]
  have hEdgeA := zero_left_edge (sub_pos.mpr ha) (show c-a<b-a by linarith)
  have hEdgeB := zero_left_edge (sub_pos.mpr hb) (show b-c<b-a by linarith)
  let LA n ω := Edge.score (law (0,b-a,c-a)) 2 (r n) n (fun i ↦ s.obs i ω-a) 0
  let LB n ω := Edge.score (law (0,b-a,b-c)) 2 (r n) n (fun i ↦ b-s.obs i ω) 0
  let RA n ω := ((∑ i ∈ Finset.range n,leftRem (a,b,c) (s.obs i ω))-
        (∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹))/r n + LA n ω
  let RB n ω := ((∑ i ∈ Finset.range n,rightRem (a,b,c) (s.obs i ω))-
        (∑ i ∈ Finset.range n,(b-s.obs i ω)⁻¹))/r n + LB n ω
  have hNinf : Tendsto N atTop atTop := Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  have hlog := Real.tendsto_log_atTop.comp tendsto_natCast_atTop_atTop
  have hratio : Tendsto (fun n ↦ N n/r n) atTop (𝓝 0) := by
    have hh := (Real.tendsto_sqrt_atTop.comp hlog).inv_tendsto_atTop
    apply hh.congr'
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    have hp : 0<(n:ℝ) := Nat.cast_pos.mpr hn
    dsimp [N,r,rate,Function.comp_def] at *
    rw [Real.sqrt_mul hp.le]
    field_simp [Real.sqrt_pos.mpr hp |>.ne']
  apply tendstoInMeasure_iff_norm.mpr
  intro ε hε
  rw [ENNReal.tendsto_nhds_zero]
  intro η hη
  have hη2 : 0<η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  obtain ⟨K0,hK0,hTail⟩ := ht (η/2) hη2
  let K := K0+1
  have hK : 0<K := by dsimp [K]; linarith
  let D := K*(2*(M+1)+1)+2
  have hD : 0<D := by dsimp [D]; positivity
  let t := min (1/2) (ε*κ/(4*D))
  have ht0 : 0<t := by dsimp [t]; positivity
  have ht2 : t≤1/2 := min_le_left _ _
  have htD : t*D≤ε*κ/4 := by
    have hh := (le_div_iff₀ (show 0<4*D by positivity)).mp (min_le_right (1/2:ℝ) (ε*κ/(4*D)))
    linarith only [hh]
  let Near n := {ω | δ≤dist (m.estimate n ω) (a,b,c)}
  let RemA n := {ω | t≤|RA n ω|}
  let RemB n := {ω | t≤|RB n ω|}
  let CritA n := {ω | t≤|(∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹^2)/(r n)^2-ka|}
  let CritB n := {ω | t≤|(∑ i ∈ Finset.range n,(b-s.obs i ω)⁻¹^2)/(r n)^2-kb|}
  let ClearA n := {ω | ∃ i : Fin n,s.obs i ω-a≤(K/t)/r n}
  let ClearB n := {ω | ∃ i : Fin n,b-s.obs i ω≤(K/t)/r n}
  let Inc n := {ω | ¬ ∀ x : ℝ, |x-c|≤K/N n →
        N n*|ecdfIncrement s n ω c x|≤ε/(4*W)}
  have hnNear : Tendsto (fun n ↦ P (Near n)) atTop (𝓝 0) :=
    (tendstoInMeasure_iff_dist.mp hc) δ hδ
  have hnRemA : Tendsto (fun n ↦ P (RemA n)) atTop (𝓝 0) := by
    simpa only [RemA,RA,LA,r,Real.norm_eq_abs,sub_zero] using
      (tendstoInMeasure_iff_norm.mp (normalized_truth_scores ha hb s).1 t ht0)
  have hnRemB : Tendsto (fun n ↦ P (RemB n)) atTop (𝓝 0) := by
    simpa only [RemB,RB,LB,r,Real.norm_eq_abs,sub_zero] using
      (tendstoInMeasure_iff_norm.mp (normalized_truth_scores ha hb s).2 t ht0)
  have hnCritA : Tendsto (fun n ↦ P (CritA n)) atTop (𝓝 0) := by
    simpa only [CritA,r,rate,ka,W,Real.norm_eq_abs] using
      (tendstoInMeasure_iff_norm.mp (left_square_lln ha hb s) t ht0)
  have hnCritB : Tendsto (fun n ↦ P (CritB n)) atTop (𝓝 0) := by
    simpa only [CritB,r,rate,kb,W,Real.norm_eq_abs] using
      (tendstoInMeasure_iff_norm.mp (right_square_lln ha hb s) t ht0)
  have hnClearA : Tendsto (fun n ↦ P (ClearA n)) atTop (𝓝 0) :=
    vanishing_measure_of_real (Edge.Gaussian.critical_clearance hEdgeA (leftSample s) (K/t) (div_pos hK ht0))
  have hnClearB : Tendsto (fun n ↦ P (ClearB n)) atTop (𝓝 0) :=
    vanishing_measure_of_real (Edge.Gaussian.critical_clearance hEdgeB (rightSample s) (K/t) (div_pos hK ht0))
  have hnInc : Tendsto (fun n ↦ P (Inc n)) atTop (𝓝 0) :=
    local_ecdf_increment s c (2/W) K (by positivity) hK (truth_cdf_lipschitz ha hb) (div_pos hε (by positivity))
  let Bad n := Near n ∪ (RemA n ∪ (RemB n ∪ (CritA n ∪ (CritB n ∪
       (ClearA n ∪ (ClearB n ∪ Inc n))))))
  have hBad : Tendsto (fun n ↦ P (Bad n)) atTop (𝓝 0) :=
    vanishing_union hnNear (vanishing_union hnRemA (vanishing_union hnRemB
      (vanishing_union hnCritA (vanishing_union hnCritB
        (vanishing_union hnClearA (vanishing_union hnClearB hnInc))))))
  have hmodeSmall : Tendsto (fun n ↦ W*(N n)⁻¹+2*K*(N n/r n)+W*M*K^2*(N n)⁻¹) atTop (𝓝 0) := by
    have h := ((tendsto_const_nhds (x:=W)).mul hNinf.inv_tendsto_atTop).add
      ((tendsto_const_nhds (x:=2*K)).mul hratio) |>.add
      ((tendsto_const_nhds (x:=W*M*K^2)).mul hNinf.inv_tendsto_atTop)
    simpa using h
  filter_upwards [eventually_ge_atTop (2:ℕ),hTail,hBad.eventually (Iio_mem_nhds hη2),
    hlog.eventually (eventually_gt_atTop (1:ℝ)),
    hratio.eventually (Iio_mem_nhds (show 0<t*δ^2/(6*K) by positivity)),
    hmodeSmall.eventually (Iio_mem_nhds (show 0<ε/2 by positivity))] with n hn htail hbad hlogn hrat hmode
  have hn0 : 0<n := by omega
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn0
  have hN : 0<N n := Real.sqrt_pos.mpr hn'
  have hlog1 : 1<Real.log (n:ℝ) := hlogn
  have hr : 0<r n := Real.sqrt_pos.mpr (mul_pos hn' (by linarith))
  have hN2 : (N n)^2=(n:ℝ) := Real.sq_sqrt hn'.le
  have hNr : N n≤r n := Real.sqrt_le_sqrt (by nlinarith only [mul_le_mul_of_nonneg_left hlog1.le hn'.le])
  have hsub : {ω | ε≤‖scaledError m (a,b,c) n ω-oracleVector s n ω-0‖} ≤ᵐ[P]
      ({ω | K0<‖scaledError m (a,b,c) n ω‖} ∪ Bad n) := by
    filter_upwards [fit_equations_ae ha hb s m hm hn0] with ω heq
    intro hfail
    by_contra hnot
    have hgood : ω∉Near n ∧ ω∉RemA n ∧ ω∉RemB n ∧ ω∉CritA n ∧
        ω∉CritB n ∧ ω∉ClearA n ∧ ω∉ClearB n ∧ ω∉Inc n := by
      have hh : ω∉Bad n := fun h ↦ hnot (Or.inr h)
      simpa only [Bad,mem_union,not_or] using hh
    let q := m.estimate n ω
    have hnear : dist q (a,b,c)<δ := lt_of_not_ge hgood.1
    rw [Prod.dist_eq,Prod.dist_eq,max_lt_iff,max_lt_iff,Real.dist_eq,Real.dist_eq,Real.dist_eq] at hnear
    change |q.1-a|<δ ∧ |q.2.1-b|<δ ∧ |q.2.2-c|<δ at hnear
    have hna := abs_lt.mp hnear.1
    have hnb := abs_lt.mp hnear.2.1
    have hnc := abs_lt.mp hnear.2.2
    have hgap1 : δ≤q.2.2-q.1 := by linarith only [hna.2,hnc.1,hδa,hδ]
    have hgap2 : δ≤q.2.1-q.2.2 := by linarith only [hnb.1,hnc.2,hδb,hδ]
    have hq1 : q.1<q.2.2 := by linarith only [hgap1,hδ]
    have hq2 : q.2.2<q.2.1 := by linarith only [hgap2,hδ]
    have heq' := heq ⟨hq1,hq2⟩
    have hbox : ‖scaledError m (a,b,c) n ω‖≤K := (le_of_not_gt (fun hh ↦ hnot (Or.inl hh))).trans (by dsimp [K]; linarith)
    unfold scaledError at hbox
    rw [Prod.norm_def,Prod.norm_def,Real.norm_eq_abs,Real.norm_eq_abs,Real.norm_eq_abs,
      abs_mul,abs_mul,abs_mul,abs_of_pos hr,abs_of_pos hN,max_le_iff,max_le_iff] at hbox
    have hBA : |q.1-a|≤K/r n := (le_div_iff₀ hr).mpr (by linarith only [hbox.1])
    have hBB : |q.2.1-b|≤K/r n := (le_div_iff₀ hr).mpr (by linarith only [hbox.2.1])
    have hBC : |q.2.2-c|≤K/N n := (le_div_iff₀ hN).mpr (by linarith only [hbox.2.2])
    have htot : totalError q (a,b,c)≤3*K/N n := by
      have h := div_le_div_of_nonneg_left hK.le hN hNr
      change |q.1-a|+|q.2.1-b|+|q.2.2-c|≤3*K/N n
      rw [show 3*K/N n=3*(K/N n) by ring]
      linarith only [hBA,hBB,hBC,h]
    have hpδ : δ≤((a,b,c):Param).2.2-((a,b,c):Param).1 ∧ δ≤((a,b,c):Param).2.1-((a,b,c):Param).2.2 := by
      change δ≤c-a ∧ δ≤b-c
      exact ⟨by linarith only [hδa,hδ],by linarith only [hδb,hδ]⟩
    have hrem := rem_sum_difference hδ hpδ
      ⟨hgap1,hgap2⟩ n (fun i ↦ s.obs i ω)
    have hsmallRem : (n:ℝ)*(2*totalError q (a,b,c)/δ^2)/r n≤t := by
      have hh := div_le_div_of_nonneg_right (mul_le_mul_of_nonneg_left htot (by norm_num : 0≤(2:ℝ))) (sq_nonneg δ)
      have hh' := div_le_div_of_nonneg_right (mul_le_mul_of_nonneg_left hh hn'.le) hr.le
      refine hh'.trans ?_
      have he : (n:ℝ)*(2*(3*K/N n)/δ^2)/r n=(6*K/δ^2)*(N n/r n) := by
        rw [← hN2]
        field_simp [hN.ne']
        <;> ring
      rw [he]
      have ht' := (lt_div_iff₀ (show 0<6*K by positivity)).mp hrat
      rw [show 6*K/δ^2*(N n/r n)=(6*K*(N n/r n))/δ^2 by ring]
      apply (div_le_iff₀ (sq_pos_of_pos hδ)).mpr
      nlinarith only [ht']
    have hclearA (i : ℕ) (hi : i∈Finset.range n) : K/r n≤t*(s.obs i ω-a) := by
      have hh : (K/t)/r n < s.obs i ω-a :=
        lt_of_not_ge (fun hh ↦ hgood.2.2.2.2.2.1 ⟨⟨i,Finset.mem_range.mp hi⟩,hh⟩)
      have he := (div_lt_iff₀ ht0).mp (show K/r n/t < s.obs i ω-a by rwa [div_right_comm])
      linarith only [he]
    have hclearB (i : ℕ) (hi : i∈Finset.range n) : K/r n≤t*(b-s.obs i ω) := by
      have hh : (K/t)/r n < b-s.obs i ω :=
        lt_of_not_ge (fun hh ↦ hgood.2.2.2.2.2.2.1 ⟨⟨i,Finset.mem_range.mp hi⟩,hh⟩)
      have he := (div_lt_iff₀ ht0).mp (show K/r n/t < b-s.obs i ω by rwa [div_right_comm])
      linarith only [he]
    have hcritA : |(∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹^2)/(r n)^2-ka|≤t :=
      (lt_of_not_ge hgood.2.2.2.1).le
    have hcritB : |(∑ i ∈ Finset.range n,(b-s.obs i ω)⁻¹^2)/(r n)^2-kb|≤t :=
      (lt_of_not_ge hgood.2.2.2.2.1).le
    have hqA := secant_square_bound hr ht0.le ht2 (fun i hi ↦ sub_pos.mpr (heq'.1 i hi).1)
      (z:=a-q.1) (fun i hi ↦ (by rw [abs_sub_comm]; exact hBA.trans (hclearA i hi)))
    have hqB := secant_square_bound hr ht0.le ht2 (fun i hi ↦ sub_pos.mpr (heq'.1 i hi).2.1)
      (z:=q.2.1-b) (fun i hi ↦ hBB.trans (hclearB i hi))
    have hcoefA : |(∑ i ∈ Finset.range n,((s.obs i ω-a)*(s.obs i ω-a+(a-q.1)))⁻¹)/(r n)^2-ka|≤t*(2*(M+1)+1) := by
      have hh := abs_sub_le ((∑ i ∈ Finset.range n,((s.obs i ω-a)*(s.obs i ω-a+(a-q.1)))⁻¹)/(r n)^2)
        ((∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹^2)/(r n)^2) ka
      have hq := (abs_le.mp hcritA).2
      have hq' := mul_le_mul_of_nonneg_left (show (∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹^2)/(r n)^2≤M+1 by
        linarith only [hq,le_max_left ka kb,ht2]) (show 0≤2*t by positivity)
      nlinarith only [hh,hqA,hcritA,hq']
    have hcoefB : |(∑ i ∈ Finset.range n,((b-s.obs i ω)*(b-s.obs i ω+(q.2.1-b)))⁻¹)/(r n)^2-kb|≤t*(2*(M+1)+1) := by
      have hh := abs_sub_le ((∑ i ∈ Finset.range n,((b-s.obs i ω)*(b-s.obs i ω+(q.2.1-b)))⁻¹)/(r n)^2)
        ((∑ i ∈ Finset.range n,(b-s.obs i ω)⁻¹^2)/(r n)^2) kb
      have hq := (abs_le.mp hcritB).2
      have hq' := mul_le_mul_of_nonneg_left (show (∑ i ∈ Finset.range n,(b-s.obs i ω)⁻¹^2)/(r n)^2≤M+1 by
        linarith only [hq,le_max_right ka kb,ht2]) (show 0≤2*t by positivity)
      nlinarith only [hh,hqB,hcritB,hq']
    have hlinA := inverse_linearization_point hr hka (z:=a-q.1) (S:=LA n ω)
      (R0:=∑ i ∈ Finset.range n,leftRem (a,b,c) (s.obs i ω))
      (R1:=∑ i ∈ Finset.range n,leftRem q (s.obs i ω))
      (fun i hi ↦ sub_pos.mpr (heq'.1 i hi).1) (fun i hi ↦ by linarith only [(heq'.1 i hi).2.2.1])
      (by rw [heq'.2.1]; congr 1; ext i; congr 1; ring)
    have hlinB := inverse_linearization_point hr hkb (z:=q.2.1-b) (S:=LB n ω)
      (R0:=∑ i ∈ Finset.range n,rightRem (a,b,c) (s.obs i ω))
      (R1:=∑ i ∈ Finset.range n,rightRem q (s.obs i ω))
      (fun i hi ↦ sub_pos.mpr (heq'.1 i hi).2.1) (fun i hi ↦ by linarith only [(heq'.1 i hi).2.2.2])
      (by rw [heq'.2.2.1]; congr 1; ext i; congr 1; ring)
    have hRA : |RA n ω|≤t := (lt_of_not_ge hgood.2.1).le
    have hRB : |RB n ω|≤t := (lt_of_not_ge hgood.2.2.1).le
    have hmulA : |r n*(a-q.1)|≤K := by rw [abs_mul,abs_of_pos hr,abs_sub_comm]; exact hbox.1
    have hmulB : |r n*(q.2.1-b)|≤K := by rw [abs_mul,abs_of_pos hr]; exact hbox.2.1
    have hboundA : |r n*(a-q.1)-LA n ω/ka|≤ε/4 := by
      apply hlinA.trans
      apply (div_le_iff₀ hka).mpr
      have hh := mul_le_mul hmulA hcoefA (abs_nonneg _) hK.le
      have hrm := (div_le_div_of_nonneg_right hrem.1 hr.le).trans hsmallRem
      have hh' := mul_le_mul_of_nonneg_left (min_le_left ka kb) (show 0≤ε/4 by positivity)
      change |((∑ i ∈ Finset.range n,leftRem (a,b,c) (s.obs i ω))-
        (∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹))/r n + LA n ω|≤t at hRA
      dsimp only [D] at htD
      nlinarith only [hh,hrm,hRA,htD,hh']
    have hboundB : |r n*(q.2.1-b)-LB n ω/kb|≤ε/4 := by
      apply hlinB.trans
      apply (div_le_iff₀ hkb).mpr
      have hh := mul_le_mul hmulB hcoefB (abs_nonneg _) hK.le
      have hrm := (div_le_div_of_nonneg_right hrem.2 hr.le).trans hsmallRem
      have hh' := mul_le_mul_of_nonneg_left (min_le_right ka kb) (show 0≤ε/4 by positivity)
      change |((∑ i ∈ Finset.range n,rightRem (a,b,c) (s.obs i ω))-
        (∑ i ∈ Finset.range n,(b-s.obs i ω)⁻¹))/r n + LB n ω|≤t at hRB
      dsimp only [D] at htD
      nlinarith only [hh,hrm,hRB,htD,hh']
    have hinc := (not_not.mp hgood.2.2.2.2.2.2.2) q.2.2 hBC
    have hmodeL := mode_linearization_point ha hb hq1 hq2
      (show a≤q.2.2 by linarith only [hnc.1,hδa,hδ])
      (show q.2.2≤b by linarith only [hnc.2,hδb,hδ])
      (N n) hN.le (F:=ecdf s n ω q.2.2) (Fc:=ecdf s n ω c)
      (inc:=ecdfIncrement s n ω c q.2.2) rfl
    have hcount := mul_le_mul_of_nonneg_left heq'.2.2.2 (show 0≤W*N n by positivity)
    have hcount' : W*N n*(n:ℝ)⁻¹=W*(N n)⁻¹ := by rw [← hN2]; field_simp
    rw [hcount'] at hcount
    have hends := mul_le_mul_of_nonneg_left (add_le_add hBA hBB) hN.le
    have hends' : N n*(K/r n+K/r n)=2*K*(N n/r n) := by ring
    rw [hends'] at hends
    have hmodeInc := mul_le_mul_of_nonneg_left hinc hW.le
    have hmodeInc' : W*(ε/(4*W))=ε/4 := by field_simp
    rw [hmodeInc'] at hmodeInc
    have hsq : (q.2.2-c)^2≤(K/N n)^2 := by
      rw [← sq_abs (q.2.2-c)]
      exact pow_le_pow_left₀ (abs_nonneg _) hBC 2
    have hquad := mul_le_mul_of_nonneg_left hsq (show 0≤W*N n*M by positivity)
    have hquad' : W*N n*M*(K/N n)^2=W*M*K^2*(N n)⁻¹ := by field_simp
    rw [hquad'] at hquad
    have hboundC : |N n*(q.2.2-c)+W*N n*(ecdf s n ω c-(law (a,b,c)).real (Iic c))|<ε := by
      change |N n*(q.2.2-c)+W*N n*(ecdf s n ω c-(law (a,b,c)).real (Iic c))|≤_ at hmodeL
      nlinarith only [hmodeL,hcount,hends,hmodeInc,hquad,hmode,show 0<ε from hε]
    have haSlope : 2/leftSlope (a,b,c)=1/ka := by unfold leftSlope; dsimp [ka,W]; field_simp
    have hbSlope : 2/rightSlope (a,b,c)=1/kb := by unfold rightSlope; dsimp [kb,W]; field_simp
    change ε≤‖scaledError m (a,b,c) n ω-oracleVector s n ω-0‖ at hfail
    rw [sub_zero] at hfail
    unfold scaledError oracleVector at hfail
    rw [Prod.norm_def,Prod.norm_def,Real.norm_eq_abs,Real.norm_eq_abs,Real.norm_eq_abs] at hfail
    change ε≤max |r n*(q.1-a)-(-(2/leftSlope (a,b,c))*LA n ω)|
      (max |r n*(q.2.1-b)-(2/rightSlope (a,b,c))*LB n ω|
        |N n*(q.2.2-c)-((c-a)*(b-c))*normalizedScore s (modeScore (a,b,c)) n ω|) at hfail
    rw [haSlope,hbSlope,mode_oracle_identity ha hb s hn0 ω] at hfail
    have ha' : |r n*(q.1-a)-(-(1/ka)*LA n ω)|=|r n*(a-q.1)-LA n ω/ka| := by rw [← abs_neg]; congr 1; ring
    have hb' : |r n*(q.2.1-b)-(1/kb)*LB n ω|=|r n*(q.2.1-b)-LB n ω/kb| := by congr 1; ring
    have hc' : |N n*(q.2.2-c)-(-(b-a)*Real.sqrt (n:ℝ)*(ecdf s n ω c-(law (a,b,c)).real (Iic c)))|=
      |N n*(q.2.2-c)+W*N n*(ecdf s n ω c-(law (a,b,c)).real (Iic c))| := by congr 1; dsimp [W,N]; ring
    rw [ha',hb',hc'] at hfail
    exact not_le_of_gt (max_lt (lt_of_le_of_lt hboundA (by linarith)) (max_lt (lt_of_le_of_lt hboundB (by linarith)) hboundC)) hfail
  apply le_of_lt
  apply (measure_mono_ae hsub).trans_lt
  apply (measure_union_le _ _).trans_lt
  simpa only [ENNReal.add_halves] using ENNReal.add_lt_add htail hbad

theorem joint_limit (ha : p.1 < p.2.2) (hb : p.2.2 < p.2.1)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω Param)
    (hm : GlobalFits s m) (hc : Consistent P m.estimate p)
    (ht : BoundedInProbability P (scaledError m p)) :
    TendstoInDistribution (scaledError m p) atTop id (fun _ ↦ P) (limitLaw p) := by
  apply limit_of_sub_tendstoInMeasure (joint_score_limit ha hb s)
  · intro n
    unfold scaledError
    have h := m.measurable_estimate n
    fun_prop
  · exact linearization ha hb s m hm hc ht

theorem global_limit (ha : p.1 < p.2.2) (hb : p.2.2 < p.2.1)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω Param)
    (hm : GlobalFits s m) :
    TendstoInDistribution (scaledError m p) atTop id (fun _ ↦ P) (limitLaw p) := by
  have hc := global_consistency ha hb s m hm
  exact joint_limit ha hb s m hm hc (localization ha hb s m hm hc)

end Asymptotics.Endpoint.Triang
end
