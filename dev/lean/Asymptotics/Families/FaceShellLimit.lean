module
public import Asymptotics.Chaining.Shell
public import Asymptotics.Families.FacePeeling
public import Asymptotics.Families.ResidualEnvelope
set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal
namespace Asymptotics.Chaining
variable {d : ℕ} {Ω X : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
  {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X} [IsProbabilityMeasure ν]
local notation "V" => EuclideanSpace ℝ (Fin d)
variable {θ : EuclideanSpace ℝ (Fin d)} {ℓ : X → EuclideanSpace ℝ (Fin d) → ℝ} {score : X → EuclideanSpace ℝ (Fin d)} {J : EuclideanSpace ℝ (Fin d) →L[ℝ] EuclideanSpace ℝ (Fin d)}
theorem face_peeling_of_shell {D : Set V} (hθ : θ∈D)
    (ℓ' : X → V → ℝ) (heq : ∀ x q, q∈D → ℓ' x q=ℓ x q)
    {k : ℕ} (H : ShellFields k ν θ ℓ' score) (hd : 0<d) (hdk : d<k)
    (hmean : ∀ ε>0, ∃ δ>0, ∀ h : V, θ+h∈D → ‖h‖≤H.radius → ‖h‖<δ →
      |(∫ x,shellResidual ℓ score θ h x ∂ν)+⟪J h,h⟫/2|≤ε*‖h‖^2)
    (sample : IIDSample P ν) :
    Face.RelativePeeling P (Face.localDomain D θ) (Face.contrast sample ℓ θ) J
      (normalizedScore sample score) := by
  intro ε hε η hη
  obtain ⟨δ,hδ,hδH,hstoch⟩ := H.peeling hd hdk sample (ε/2) (by positivity) η hη
  obtain ⟨ρ,hρ,hm⟩ := hmean (ε/2) (by positivity)
  let r := min δ (ρ/2)
  have hr : 0<r := lt_min hδ (half_pos hρ)
  refine ⟨r,hr,?_⟩
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  apply lt_of_le_of_lt (measure_mono ?_) (hstoch n hn)
  rintro w ⟨a,ha,han,herr⟩ hgood
  let q := Face.localMap θ n a
  have hq : q∈D := ha
  have hs : 0<Real.sqrt (n:ℝ) := Real.sqrt_pos.mpr (by exact_mod_cast hn)
  have hsub : q-θ=(Real.sqrt (n:ℝ))⁻¹ • a := by
    simp [q,Face.localMap_apply,Face.scale_eq hn]
  have hnorm : ‖q-θ‖≤r := by
    rw [hsub,norm_smul,Real.norm_of_nonneg (inv_nonneg.mpr hs.le),← div_eq_inv_mul]
    rw [Face.scale_eq hn] at han
    exact (div_le_iff₀ hs).mpr (by simpa [mul_comm] using han)
  have he : Real.sqrt (n:ℝ) • (q-θ)=a := by rw [hsub,smul_smul,mul_inv_cancel₀ hs.ne',one_smul]
  have hR : shellResidual ℓ' score θ (q-θ)=shellResidual ℓ score θ (q-θ) := by
    ext x
    simp [shellResidual,add_comm θ,heq _ _ hq,heq _ _ hθ]
  have hgood' := hgood (q-θ) (hnorm.trans (min_le_left _ _))
  have hG : empiricalProcess sample (shellResidual ℓ' score θ) n (q-θ) w = empiricalProcess sample (shellResidual ℓ score θ) n (q-θ) w := by
    unfold empiricalProcess; rw [hR]
  rw [hG] at hgood'
  have hmean' := hm (q-θ) (by simpa [add_comm θ] using hq) (hnorm.trans ((min_le_left _ _).trans hδH))
    (hnorm.trans_lt ((min_le_right _ _).trans_lt (by linarith)))
  have hh := shell_relative_expansion (θ := θ) (T := J) sample hn w q (ε := ε/2)
    (by positivity) hgood' hmean'
  dsimp only at hh
  rw [he,show 2*(ε/2)=ε by ring] at hh
  exact (not_le_of_gt herr) hh

end Asymptotics.Chaining
end
