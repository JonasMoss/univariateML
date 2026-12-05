module
public import Asymptotics.Families.FaceShellFields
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
omit [IsProbabilityMeasure P] [IsProbabilityMeasure ν] in
/-- Exact relative expansion of the negative likelihood difference in
root-n coordinates, with the empirical and population remainder terms
separated. -/
theorem relative_face_expansion
    (sample : IIDSample P ν) {n : ℕ} (hn : 0 < n) (w : Ω)
    (q : EuclideanSpace ℝ (Fin d)) {ε : ℝ} (_hε : 0 ≤ ε)
    (hstoch : Real.sqrt (n : ℝ) * |empiricalProcess sample (shellResidual ℓ score θ) n (q-θ) w| ≤ ε * (1 + ‖Real.sqrt (n : ℝ) • (q-θ)‖^2))
    (hmean : |(∫ x, shellResidual ℓ score θ (q-θ) x ∂ν) +
      ⟪J ((q : (EuclideanSpace ℝ (Fin d))) - θ), (q : (EuclideanSpace ℝ (Fin d))) - θ⟫ / 2| ≤ ε * ‖(q : (EuclideanSpace ℝ (Fin d))) - θ‖^2) :
    let a := Real.sqrt (n : ℝ) • ((q : (EuclideanSpace ℝ (Fin d)))-θ)
    let u := normalizedScore sample score n w
    |(sampleLogLikelihood sample ℓ n w θ - sampleLogLikelihood sample ℓ n w q) -
      (⟪J a,a⟫/2 - ⟪u,a⟫)| ≤ (2*ε)*(1+‖a‖^2) := by
  dsimp only
  let h : (EuclideanSpace ℝ (Fin d)) := (q : (EuclideanSpace ℝ (Fin d)))-θ
  let s := Real.sqrt (n : ℝ)
  let a := s • h
  let u := normalizedScore sample score n w
  let M := ∫ x, shellResidual ℓ score θ h x ∂ν
  let G := empiricalProcess sample (shellResidual ℓ score θ) n h w
  have hs : 0 < s := Real.sqrt_pos.mpr (by exact_mod_cast hn)
  have hs2 : s^2 = n := Real.sq_sqrt (by positivity)
  have hsum : sampleLogLikelihood sample ℓ n w q - sampleLogLikelihood sample ℓ n w θ =
      ⟪u,a⟫ + s*G + (n : ℝ)*M := by
    have he : sampleLogLikelihood sample ℓ n w q - sampleLogLikelihood sample ℓ n w θ =
      ∑ i ∈ Finset.range n, (ℓ (sample.obs i w) q - ℓ (sample.obs i w) θ) := by
        simp [sampleLogLikelihood, Finset.sum_sub_distrib]
    rw [he]
    have hex (x : X) : ℓ x q - ℓ x θ = ⟪score x,h⟫ + shellResidual ℓ score θ h x := by
      simp [shellResidual, h, sub_add_cancel, add_comm θ]
    simp only [hex, Finset.sum_add_distrib, ← sum_inner]
    dsimp [u, a, G, empiricalProcess, normalizedScore, h, M]
    change _ = ⟪s⁻¹ • (∑ i ∈ Finset.range n, score (sample.obs i w)), s • ((q : (EuclideanSpace ℝ (Fin d)))-θ)⟫ + _ + _
    rw [real_inner_smul_left, real_inner_smul_right]
    simp only [Finset.sum_sub_distrib, Finset.sum_const, Finset.card_range, nsmul_eq_mul]
    field_simp
    ring
  have hnorm : ‖a‖ = s*‖h‖ := by simp [a, norm_smul, Real.norm_of_nonneg hs.le]
  have hquad : ⟪J a,a⟫ = (n : ℝ)*⟪J h,h⟫ := by
    dsimp [a]
    rw [map_smul, real_inner_smul_left, real_inner_smul_right, ← mul_assoc, ← pow_two, hs2]
  change |(sampleLogLikelihood sample ℓ n w θ - sampleLogLikelihood sample ℓ n w q) -
    (⟪J a,a⟫/2 - ⟪u,a⟫)| ≤ _
  have he : (sampleLogLikelihood sample ℓ n w θ - sampleLogLikelihood sample ℓ n w q) -
      (⟪J a,a⟫/2 - ⟪u,a⟫) = -(s*G + (n : ℝ)*(M+⟪J h,h⟫/2)) := by
    rw [hquad]
    linarith [hsum]
  rw [he, abs_neg]
  calc
    _ ≤ |s*G| + |(n : ℝ)*(M+⟪J h,h⟫/2)| := abs_add_le _ _
    _ ≤ ε*(1+‖a‖^2) + (n : ℝ)*(ε*‖h‖^2) := by
      simp only [abs_mul]
      rw [abs_of_nonneg hs.le, abs_of_nonneg (show (0 : ℝ) ≤ n from Nat.cast_nonneg n)]
      exact add_le_add hstoch
        (mul_le_mul_of_nonneg_left hmean (Nat.cast_nonneg _))
    _ ≤ (2*ε)*(1+‖a‖^2) := by rw [hnorm, mul_pow, hs2]; nlinarith


theorem face_peeling_of_shell {D : Set V} (hθ : θ∈D)
    (ℓ' : X → V → ℝ) (heq : ∀ x q, q∈D → ℓ' x q=ℓ x q)
    (H : ShellSixFields ν θ ℓ' score) (hd : 0<d) (hd6 : d<6)
    (hmean : ∀ ε>0, ∃ δ>0, ∀ h : V, θ+h∈D → ‖h‖≤H.radius → ‖h‖<δ →
      |(∫ x,shellResidual ℓ score θ h x ∂ν)+⟪J h,h⟫/2|≤ε*‖h‖^2)
    (sample : IIDSample P ν) :
    Face.RelativePeeling P (Face.localDomain D θ) (Face.contrast sample ℓ θ) J
      (normalizedScore sample score) := by
  intro ε hε η hη
  obtain ⟨δ,hδ,hδH,hstoch⟩ := H.peeling hd hd6 sample (ε/2) (by positivity) η hη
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
  have hh := relative_face_expansion (θ := θ) (J := J) sample hn w q (ε := ε/2)
    (by positivity) hgood' hmean'
  dsimp only at hh
  rw [he,show 2*(ε/2)=ε by ring] at hh
  exact (not_le_of_gt herr) hh

end Asymptotics.Chaining
end
