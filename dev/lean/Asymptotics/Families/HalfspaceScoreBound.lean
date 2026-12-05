module
public import Asymptotics.Families.HalfspaceClamp
set_option linter.style.header false
@[expose] public section
open Set Filter Topology RealInnerProductSpace
namespace Asymptotics.Chaining
variable {d : ℕ}
local notation "V" => EuclideanSpace ℝ (Fin d)

theorem norm_score_of_half_lip {θ s : V} {ℓ : V → ℝ} (i : Fin d) {ρ B : ℝ}
    (hρ : 0<ρ) (hB : 0≤B) (hC1 : ContDiffAt ℝ 1 ℓ θ)
    (hd : HasFDerivAt ℓ (innerSL ℝ s) θ)
    (hlip : ∀ q, q∈Metric.closedBall θ ρ → θ i≤q i → |ℓ q-ℓ θ|≤B*‖q-θ‖) :
    ‖s‖≤B := by
  by_cases hs : s=0
  · simpa [hs] using hB
  have hsn : 0<‖s‖ := norm_pos_iff.mpr hs
  let v : V := if 0≤s i then s else -s
  have hv : 0≤v i := by dsimp [v]; split <;> rename_i h <;> simp_all [PiLp.neg_apply,le_of_lt]
  have hvn : ‖v‖=‖s‖ := by dsimp [v]; split <;> simp
  have hinner : |⟪s,v⟫|=‖s‖^2 := by dsimp [v]; split <;> simp [real_inner_self_eq_norm_sq,abs_of_nonneg (sq_nonneg ‖s‖)]
  apply le_of_forall_pos_le_add
  intro ε hε
  obtain ⟨δ,hδ,hL⟩ := strict_lip_of_contDiffAt hC1 hd ε hε
  let a := min ρ δ/(2*‖s‖)
  have ha : 0<a := div_pos (lt_min hρ hδ) (by positivity)
  let q := θ+a • v
  have hq : q-θ=a • v := by simp [q]
  have hdist : ‖q-θ‖=min ρ δ/2 := by
    rw [hq,norm_smul,Real.norm_of_nonneg ha.le,hvn]
    dsimp [a]; field_simp [hsn.ne']
  have hqρ : q∈Metric.closedBall θ ρ := by
    rw [Metric.mem_closedBall,dist_eq_norm,hdist]
    linarith [min_le_left ρ δ]
  have hqδ : q∈Metric.closedBall θ δ := by
    rw [Metric.mem_closedBall,dist_eq_norm,hdist]
    linarith [min_le_right ρ δ]
  have hqi : θ i≤q i := by
    change θ i≤θ i+a*v i
    exact le_add_of_nonneg_right (mul_nonneg ha.le hv)
  have h := hlip q hqρ hqi
  have hh := hL q θ hqδ (Metric.mem_closedBall_self hδ.le)
  have hbound : |⟪s,q-θ⟫|≤(B+ε)*‖q-θ‖ := by
    have hsum := abs_sub (ℓ q-ℓ θ) (ℓ q-ℓ θ-⟪s,q-θ⟫)
    have he : ℓ q-ℓ θ-(ℓ q-ℓ θ-⟪s,q-θ⟫)=⟪s,q-θ⟫ := by ring
    rw [he] at hsum
    have hh' : |ℓ q-ℓ θ-⟪s,q-θ⟫|≤ε*‖q-θ‖ := hh
    exact hsum.trans ((add_le_add h hh').trans_eq (by ring))
  rw [hq,real_inner_smul_right,abs_mul,abs_of_pos ha,hinner,norm_smul,Real.norm_of_nonneg ha.le,hvn] at hbound
  have h' := le_of_mul_le_mul_left (show a*‖s‖^2≤a*((B+ε)*‖s‖) by nlinarith only [hbound]) ha
  apply le_of_mul_le_mul_right _ hsn
  nlinarith only [h']
end Asymptotics.Chaining
end
