module

public import Asymptotics.Families.SkewTHalfAttainment
public import Asymptotics.Families.SkewNormalInteriorConfine

set_option linter.style.header false

/-! # Identification on the full skew-t closure at skew-normal truth

Compactified slant and inverse degrees of freedom include the two
one-sided families. Full support rules these out. Polynomial tails
exclude every positive inverse degree of freedom. The remaining
comparison is ordinary skew-normal identification, including symmetry.

## Deviations

The true scale is positive and the true slant is finite. Fitted
degrees of freedom range from one to infinity.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.SkewTFace
open HalfSkewStudentConfine (D I selection density interior_subset density_interior)
open HalfNormalSelectionConfine (alpha)
open Singular.SkewNormal (directDomain density_pos)
open SkewNormalInterior (law)
open TwoPieceStudentRegular (V)
local notation "N" => SkewNormalInterior.V
local notation "f" => Singular.SkewNormal.density
noncomputable section
variable {p : N} {q : V}

def pack (a : ℝ) := a / (1 + |a|)

theorem pack_mem (a : ℝ) : pack a ∈ Ioo (-1 : ℝ) 1 := by
  apply abs_lt.mp
  rw [pack,abs_div,abs_of_pos (by positivity : 0 < 1 + |a|)]
  exact (div_lt_one (by positivity)).mpr (by linarith)

theorem alpha_pack (a : ℝ) : alpha (pack a) = a := by
  have h : 0 < 1 + |a| := by positivity
  rw [alpha,pack,abs_div,abs_of_pos h,show 1 - |a| / (1 + |a|) = 1 / (1 + |a|) by
    field_simp; ring]
  field_simp

theorem pack_alpha {u : ℝ} (hu : u ∈ Ioo (-1 : ℝ) 1) : pack (alpha u) = u := by
  have h : 0 < 1 - |u| := sub_pos.mpr (abs_lt.mpr hu)
  rw [pack,alpha,abs_div,abs_of_pos h,show 1 + |u| / (1 - |u|) = 1 / (1 - |u|) by
    field_simp; ring]
  field_simp

def center (p : N) : V := WithLp.toLp 2 ![p 0,p 1,pack (p 2),0]
def direct (q : V) : V := WithLp.toLp 2 ![q 0,q 1,alpha (q 2),q 3]
def target (p : N) : V := WithLp.toLp 2 ![p 0,p 1,p 2,0]
def base (q : V) : N := WithLp.toLp 2 ![q 0,q 1,alpha (q 2)]
def student (q : V) : SkewStudentCDF.Chart :=
  (WithLp.toLp 2 ![q 0,log (q 1),q 3],alpha (q 2))

theorem center_mem (hp : p ∈ directDomain) : center p ∈ I :=
  ⟨hp,pack_mem _,le_rfl,zero_le_one⟩

theorem direct_center (p : N) : direct (center p) = target p := by
  simp [direct,center,alpha_pack,target]

theorem direct_cont (hq : q ∈ I) : ContinuousAt direct q := by
  have h : 1 - |q 2| ≠ 0 := (sub_pos.mpr (abs_lt.mpr hq.2.1)).ne'
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 4 ↦ ℝ)).continuousAt.comp
    («f» := fun z : V ↦ ![z 0,z 1,alpha (z 2),z 3])
  apply continuousAt_pi.mpr
  intro i
  fin_cases i <;> simp only [Fin.isValue,Fin.zero_eta,Fin.mk_one,Matrix.cons_val_zero,alpha] <;>
    fun_prop (disch := assumption)

theorem face_density (hq : q ∈ I) (ht : q 3 = 0) (x : ℝ) :
    density x q = f x (base q) := by
  rw [density_interior hq x,SkewStudentCDF.chartDensity_normal _ ht]
  simp [base,exp_log hq.1]

theorem center_density (hp : p ∈ directDomain) (x : ℝ) :
    density x (center p) = f x p := by
  rw [face_density (center_mem hp) rfl]
  have h : base (center p) = p := by
    ext i
    fin_cases i <;> simp [base,center,alpha_pack]
  rw [h]

private theorem finite_slant (hp : p ∈ directDomain) (hq : q ∈ D)
    (he : (fun x ↦ density x q) =ᵐ[law p] fun x ↦ f x p) : q ∈ I := by
  have hpos : ∀ᵐ x ∂law p, 0 < density x q := by
    filter_upwards [he] with x hx
    rw [hx]
    exact density_pos _ hp
  refine ⟨hq.1,⟨hq.2.1.1.lt_of_ne ?_,hq.2.1.2.lt_of_ne ?_⟩,hq.2.2⟩
  · intro h
    apply (SkewNormalInterior.tail_mass_positive hp (q 0)).2.ne'
    have hz : law p (Ioi (q 0)) = 0 := by
      refine measure_mono_null ?_ (ae_iff.mp hpos)
      intro x hx
      have ha := div_pos (sub_pos.mpr (show q 0 < x from hx)) hq.1
      norm_num [density,selection,← h,ha.not_ge]
    simp [Measure.real,hz]
  · intro h
    apply (SkewNormalInterior.tail_mass_positive hp (q 0)).1.ne'
    have hz : law p (Iio (q 0)) = 0 := by
      refine measure_mono_null ?_ (ae_iff.mp hpos)
      intro x hx
      have ha := div_neg_of_neg_of_pos (sub_neg.mpr (show x < q 0 from hx)) hq.1
      simp [density,selection,h,ha.not_ge]
    simp [Measure.real,hz]

theorem identify (hp : p ∈ directDomain) (hq : q ∈ D)
    (he : (fun x ↦ density x q) =ᵐ[law p] fun x ↦ f x p) : q = center p := by
  have hi := finite_slant hp hq he
  have hac : (volume : Measure ℝ) ≪ law p := fun {_} ↦ (SkewNormalInterior.law_null_iff hp _).mp
  have hD : student q ∈ SkewStudentCDF.chartDomain 1 := hq.2.2
  have heq : ∀ x, SkewStudentCDF.chartDensity x (student q) = f x p := by
    have ha : (fun x ↦ SkewStudentCDF.chartDensity x (student q)) =ᵐ[volume] fun x ↦ f x p := by
      filter_upwards [hac.ae_eq he] with x hx
      exact (density_interior hi x).symm.trans hx
    exact congrFun (Measure.eq_of_ae_eq ha (SkewStudentCDF.chartDensity_continuous hD)
      (SkewNormalInterior.density_continuous p))
  have ht : q 3 = 0 := by
    by_contra hn
    have hh : 0 < (student q).1 2 := lt_of_le_of_ne hq.2.2.1 (Ne.symm hn)
    have hr := SkewStudentCDF.report_interior hh
    apply SkewStudentCDF.normal_face_distinct hr (q := student (center p)) rfl
    intro x
    rw [← SkewStudentCDF.chartDensity_eq x hr,SkewStudentCDF.chart_report hh,heq]
    exact (density_interior (center_mem hp) x).symm.trans (center_density hp x)
  have hbase : base q = p := by
    apply SkewNormalInterior.identifiable (show base q ∈ directDomain from hq.1) hp
    intro x
    unfold Singular.SkewNormal.directLogDensity
    rw [← face_density hi ht, density_interior hi]
    exact congrArg log (heq x)
  rw [← hbase]
  ext i
  fin_cases i <;> simp [center,base,pack_alpha hi.2.1,ht]

end
end Asymptotics.SkewTFace
end
