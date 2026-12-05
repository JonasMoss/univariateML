module

public import Asymptotics.Families.TwoPieceNormalBase
public import Asymptotics.Families.TwoPieceStudentBase
public import Asymptotics.Lattice.Leakage
import all Asymptotics.Lattice.Leakage

set_option linter.style.header false

public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal NNReal Matrix

namespace Asymptotics.TwoPieceSupport

/-- Translation of a left-side integral, without a continuity assumption. -/
theorem left_integral_shift (f : ℝ → ℝ) (m : ℝ) :
    (∫ x in Iio m, f (x-m)) = ∫ x in Iio (0:ℝ), f x := by
  rw [← integral_indicator measurableSet_Iio,← integral_indicator measurableSet_Iio]
  let g := (Iio (0:ℝ)).indicator f
  have he : (Iio m).indicator (fun x ↦ f (x-m)) = fun x ↦ g (x-m) := by
    funext x
    by_cases h : x<m
    · rw [indicator_of_mem h]
      exact (indicator_of_mem (show x-m∈Iio (0:ℝ) from sub_neg.mpr h) f).symm
    · rw [indicator_of_notMem (show x∉Iio m from h)]
      exact (indicator_of_notMem (show x-m∉Iio (0:ℝ) from not_lt_of_ge (sub_nonneg.mpr (le_of_not_gt h))) f).symm
  rw [he,integral_sub_right_eq_self]

/-- Exact leakage gives a Poisson approximation on either half-line. -/
theorem local_escape_tv {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {ν : Measure ℝ} [IsProbabilityMeasure ν]
    (s : IIDSample P ν) {S : Set ℝ} (hS : MeasurableSet S) (n : ℕ) (hn : 0<n)
    (h : ℝ≥0) (hl : ν.real Sᶜ=(h:ℝ)/n) :
    Lattice.TVBound (P.map (fun ω ↦ ∑ i∈Finset.range n,Lattice.escapeMark S (s.obs i ω)))
      (poissonMeasure h) ((h:ℝ)^2/n) := by
  have he : (Lattice.leakage ν S : ℝ)=(h:ℝ)/n := by
    unfold Lattice.leakage
    exact hl
  have ht := Lattice.escapeCount_tv s hS n h
  rw [he,mul_comm (n:ℝ) ((h:ℝ)/n),div_mul_cancel₀ _ (by exact_mod_cast hn.ne')] at ht
  simp only [sub_self,abs_zero,add_zero] at ht
  convert ht using 1
  field_simp

end Asymptotics.TwoPieceSupport

namespace Asymptotics.TwoPieceNormalRegular
open UnivariateML.TwoPieceNormal (halfMean)

/-- The left-side probability in the actual standardized two-piece
normal is exactly the left-width fraction. -/
theorem left_side_mass {p : V} (hp : p∈domain) :
    (law p).real (Iio (chart p 0))=w (p 2) := by
  let q := chart p
  have hq := chart_mem hp
  have hnon : ∀ x, 0≤density x p := fun x ↦ (density_pos x p).le
  rw [measureReal_def,law,withDensity_apply _ measurableSet_Iio,
    ← ofReal_integral_eq_lintegral_ofReal (density_integrable hp).integrableOn (ae_of_all _ hnon)]
  have hInt : (∫ x in Iio (q 0),density x p) = q 1/(q 1+q 2) := by
    have he (x : ℝ) (hx : x∈Iio (q 0)) :
        density x p=halfMean/(q 1+q 2)*exp (-(x-q 0)^2/(2*(q 1)^2)) := by
      change naturalDensity x q=_
      rw [naturalDensity_eq x hq,ite_eq_left (show x<q 0 from hx)]
    rw [setIntegral_congr_fun measurableSet_Iio he,integral_const_mul,
      TwoPieceSupport.left_integral_shift (fun x ↦ exp (-x^2/(2*(q 1)^2))) (q 0)]
    have h := integral_comp_neg_Ioi 0 (fun x : ℝ ↦ exp (-x^2/(2*(q 1)^2)))
    have hL : (∫ x in Iio (0:ℝ),exp (-x^2/(2*(q 1)^2)))=q 1/halfMean := by
      rw [← integral_Iic_eq_integral_Iio,← half_gaussian_integral hq.1]
      simpa [neg_sq] using h.symm
    rw [hL]
    field_simp [half_pos.ne', (add_pos hq.1 hq.2).ne']
  change (ENNReal.ofReal (∫ x in Iio (q 0),density x p)).toReal=_
  rw [hInt,ENNReal.toReal_ofReal (by positivity [hq.1,hq.2])]
  exact chart_fraction hp

theorem right_side_mass {p : V} (hp : p∈domain) :
    (law p).real (Ici (chart p 0))=1-w (p 2) := by
  let := probability hp
  rw [← compl_Iio,probReal_compl_eq_one_sub measurableSet_Iio,left_side_mass hp]

/-- Actual interior alternatives with fixed endpoint, total width,
and any given positive left probability less than one. -/
theorem width_chart (m b r : ℝ) (hb : 0<b) (hr : r∈Ioo 0 1) :
    ∃ p∈domain, chart p 0=m ∧ chart p 1=r*b ∧ chart p 2=(1-r)*b ∧
      (law p).real (Iio m)=r ∧ (law p).real (Ici m)=1-r := by
  let q : V := WithLp.toLp 2 ![m,r*b,(1-r)*b]
  have hq : q∈domain := ⟨mul_pos hr.1 hb,mul_pos (sub_pos.mpr hr.2) hb⟩
  have he := chart_report hq
  have hp := report_mem hq
  have hf := chart_fraction hp
  rw [he] at hf
  have hf' : w (report q 2)=r := by
    rw [← hf]
    change r*b/(r*b+(1-r)*b)=r
    rw [show r*b+(1-r)*b=b by ring]
    exact mul_div_cancel_right₀ r hb.ne'
  refine ⟨report q,hp,by rw [he]; rfl,by rw [he]; rfl,by rw [he]; rfl,?_,?_⟩
  · have h := left_side_mass hp
    rw [he,hf'] at h
    exact h
  · have h := right_side_mass hp
    rw [he,hf'] at h
    exact h

end Asymptotics.TwoPieceNormalRegular

namespace Asymptotics.TwoPieceStudentRegular

/-- The result is independent of the Student degrees of freedom.
The narrower side leaks precisely the skew-width fraction. -/
theorem left_side_mass {p : V} (hp : p∈domain) :
    (law p).real (Iio (chart p 0))=w (p 2) := by
  let q := chart p
  have hq := local_subset (chart_mem hp)
  have hnon : ∀ x, 0≤density x p := fun x ↦ (density_pos x p).le
  rw [measureReal_def,law,withDensity_apply _ measurableSet_Iio,
    ← ofReal_integral_eq_lintegral_ofReal (density_integrable hp).integrableOn (ae_of_all _ hnon)]
  have hInt : (∫ x in Iio (q 0),density x p) = q 1/(q 1+q 2) := by
    have he (x : ℝ) (hx : x∈Iio (q 0)) :
        density x p=2/(q 1+q 2)*kernel (q 3) ((x-q 0)/q 1) := by
      change chartDensity x q=_
      unfold chartDensity chartLog
      rw [ite_eq_left (show x<q 0 from hx),sideDensity_eq hq 1 (Or.inl rfl)]
    rw [setIntegral_congr_fun measurableSet_Iio he,integral_const_mul,
      TwoPieceSupport.left_integral_shift (fun x ↦ kernel (q 3) (x/q 1)) (q 0)]
    have hhalf : (∫ x in Ioi (0:ℝ),kernel (q 3) (x/q 1))=q 1/2 := by
      simp_rw [div_eq_mul_inv]
      rw [integral_comp_mul_right_Ioi _ _ (inv_pos.mpr hq.1),zero_mul,inv_inv,smul_eq_mul,kernel_half hq.2.2.1]
      ring
    have hL : (∫ x in Iio (0:ℝ),kernel (q 3) (x/q 1))=q 1/2 := by
      rw [← integral_Iic_eq_integral_Iio,← hhalf]
      have h := integral_comp_neg_Ioi 0 (fun x : ℝ ↦ kernel (q 3) (x/q 1))
      simpa [neg_div,kernel_even] using h.symm
    rw [hL]
    field_simp [(add_pos hq.1 hq.2.1).ne']
  change (ENNReal.ofReal (∫ x in Iio (q 0),density x p)).toReal=_
  rw [hInt,ENNReal.toReal_ofReal (by positivity [hq.1,hq.2.1])]
  exact chart_fraction hp

theorem right_side_mass {p : V} (hp : p∈domain) :
    (law p).real (Ici (chart p 0))=1-w (p 2) := by
  let := probability hp
  rw [← compl_Iio,probReal_compl_eq_one_sub measurableSet_Iio,left_side_mass hp]

/-- Actual interior alternatives with fixed endpoint, total width and
inverse df, and any admissible positive left probability. -/
theorem width_chart (m b r t : ℝ) (hb : 0<b) (hr : r∈Ioo 0 1) (ht : t∈Ioo 0 (1/2)) :
    ∃ p∈domain, chart p 0=m ∧ chart p 1=r*b ∧ chart p 2=(1-r)*b ∧ chart p 3=t ∧
      (law p).real (Iio m)=r ∧ (law p).real (Ici m)=1-r := by
  let q : V := WithLp.toLp 2 ![m,r*b,(1-r)*b,t]
  have hq : q∈localDomain := ⟨mul_pos hr.1 hb,mul_pos (sub_pos.mpr hr.2) hb,ht.1,ht.2⟩
  have he := chart_report hq
  have hp := report_mem hq
  have hf := chart_fraction hp
  rw [he] at hf
  have hf' : w (report q 2)=r := by
    rw [← hf]
    change r*b/(r*b+(1-r)*b)=r
    rw [show r*b+(1-r)*b=b by ring]
    exact mul_div_cancel_right₀ r hb.ne'
  refine ⟨report q,hp,by rw [he]; rfl,by rw [he]; rfl,by rw [he]; rfl,by rw [he]; rfl,?_,?_⟩
  · have h := left_side_mass hp
    rw [he,hf'] at h
    exact h
  · have h := right_side_mass hp
    rw [he,hf'] at h
    exact h

end Asymptotics.TwoPieceStudentRegular
end
