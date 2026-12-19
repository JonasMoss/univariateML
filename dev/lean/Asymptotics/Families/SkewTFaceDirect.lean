module

public import Asymptotics.Families.SkewTFaceFit
public import Asymptotics.Families.Supp3STDirectLip

set_option linter.style.header false

/-! # From global closure winners to direct skew-t fits

Full optimization includes both infinite slants. With probability
tending to one the full and restricted fits use finite slants and
optimize the direct log criterion. This connects the measurable product
selectors to the direct likelihood expansion.

## Deviations

The last coordinate is reciprocal degrees of freedom. The direct map
is used only on events with finite slant for likelihood identities.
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

open Twopiece3NormalDirect (domain ell ell_eq chart)
open Face

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {s : IIDSample P (law p)} {m : EstimatorSequence Ω V}

def compactify (u : V) : V := WithLp.toLp 2 ![u 0,u 1,pack (u 2),u 3]

theorem compactify_mem (hu : q ∈ domain) : compactify q ∈ I := ⟨hu.1,pack_mem _,hu.2⟩

theorem direct_compactify (u : V) : direct (compactify u) = u := by
  ext i
  fin_cases i <;> simp [direct,compactify,alpha_pack]

theorem direct_mem (hq : q ∈ I) : direct q ∈ domain := ⟨hq.1,hq.2.2⟩

theorem direct_meas : Measurable direct := by
  unfold direct alpha
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 4 ↦ ℝ)).measurable.comp
  apply Measurable.of_eval
  intro i
  fin_cases i <;> simp only [Fin.isValue,Fin.zero_eta,Fin.mk_one,Matrix.cons_val_zero] <;>
    fun_prop

def reported (m : EstimatorSequence Ω V) : EstimatorSequence Ω V :=
  ⟨fun n ω ↦ direct (m.estimate n ω),fun n ↦ direct_meas.comp (m.measurable_estimate n)⟩

theorem direct_log (s : IIDSample P (law p)) (n : ℕ) (ω : Ω) (hq : q ∈ I) :
    0 < likelihood s n ω q ∧
    sampleLogLikelihood s ell n ω (direct q) = log (likelihood s n ω q) := by
  have hd (x : ℝ) : 0 < density x q := by
    rw [density_interior hq]
    exact SkewStudentCDF.chartDensity_pos x (show student q ∈ SkewStudentCDF.chartDomain 1
      from hq.2.2)
  refine ⟨Finset.prod_pos fun _ _ ↦ hd _,?_⟩
  rw [likelihood,log_prod (fun i _ ↦ (hd _).ne')]
  apply Finset.sum_congr rfl
  intro i _
  rw [ell_eq (direct_mem hq),density_interior hq]
  rfl

theorem transfer {K : Set V} (hk : K = univ ∨ K = nullSet) {n : ℕ} {ω : Ω}
    (hw : Wins K s n ω q) (hq : q ∈ I) :
    direct q ∈ domain ∩ K ∧ IsMaxOn (sampleLogLikelihood s ell n ω) (domain ∩ K) (direct q) := by
  have h₁ : direct q ∈ K := by
    rcases hk with rfl|rfl
    · exact mem_univ _
    · exact hw.1.2
  refine ⟨⟨direct_mem hq,h₁⟩,isMaxOn_iff.mpr ?_⟩
  intro u hu
  have h₂ : compactify u ∈ K := by
    rcases hk with rfl|rfl
    · exact mem_univ _
    · exact hu.2
  have h := compactify_mem hu.1
  have hz := direct_log s n ω h
  rw [direct_compactify] at hz
  rw [hz.2,(direct_log s n ω hq).2]
  exact log_le_log hz.1 (hw.2 ⟨interior_subset h,h₂⟩)

variable [IsProbabilityMeasure P]

theorem maximizes (hp : p ∈ directDomain) {K : Set V} (hk : K = univ ∨ K = nullSet)
    (hm : Choice K s m) :
    MaximizesInProbability s ell (domain ∩ K) (reported m) := by
  have hc : center p ∈ K := by
    rcases hk with rfl|rfl
    · exact mem_univ _
    · exact rfl
  apply (highProbability_iff (P := P) (Q := fun i ↦ (reported m).estimate i.1 i.2 ∈ domain ∩ K ∧
    IsMaxOn (sampleLogLikelihood s ell i.1 i.2) (domain ∩ K) ((reported m).estimate i.1 i.2))).mp
  filter_upwards [hm,winners hp s one_pos] with i h h'
  exact transfer hk h (h' _ hc _ h).1

theorem full_max (hp : p ∈ directDomain) (hm : Choice univ s m) :
    MaximizesInProbability s ell domain (reported m) := by
  simpa only [inter_univ] using maximizes hp (Or.inl rfl) hm

theorem exists_both (hp : p ∈ directDomain) (s : IIDSample P (law p)) :
    (∃ m, Choice univ s m) ∧ (∃ r, Choice nullSet s r) :=
  ⟨exists_choice hp isClosed_univ (mem_univ _) s,exists_choice hp null_closed rfl s⟩

end
end Asymptotics.SkewTFace
end
