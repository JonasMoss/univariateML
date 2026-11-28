module

public import UnivariateML.Family.AE6SN
public import UnivariateML.Family.LocScaleSN

@[expose] public section

open Real Set Filter Topology
open UnivariateML.SkewLSGaussian (φ phi_pos cdf_pos)
open UnivariateML.AE5Lomax (expanded)

namespace UnivariateML.J2SkewNormal

/-- Atlas: sn, omega held, criterion and failure. The fixed-scale pointwise
comparison includes the two realized moving half-normal heights and the
constant-sample conclusion that both heights tie and every finite fit loses. -/
theorem held_scale_joined {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    (x : Fin n → ℝ) {s : ℝ} (hs : 0 < s) :
    let z := expanded w x
    let L := fun p : ℝ × ℝ ↦ SkewLSSN.logLik p.2 z (p.1, s)
    ∀ i j, (∀ k, z i ≤ z k) → (∀ k, z k ≤ z j) →
      let A := SkewLSSN.halfNormalEnvelope z (z i) s
      let B := SkewLSSN.halfNormalEnvelope z (z j) s
      let F := max (log A) (log B)
      ((∃ p, IsMaxOn L univ p) ↔ ∃ p, F ≤ L p) ∧
      ((∃ p, IsMaxOn L univ p) ↔ ∃ p : ℝ × ℝ, F ≤ L p ∧
        deriv (fun m ↦ L (m,p.2)) p.1 = 0 ∧
        deriv (fun a ↦ L (p.1,a)) p.2 = 0) ∧
      ((¬ ∃ p, IsMaxOn L univ p) ↔ (∀ p, L p < F) ∧ IsLUB (range L) F) ∧
      Tendsto (fun t : ℝ ↦ ∏ k, SkewLSSN.density (t^2) (z i - t⁻¹) s (z k))
        atTop (𝓝 A) ∧
      Tendsto (fun t : ℝ ↦ ∏ k, SkewLSSN.density (-(t^2)) (z j + t⁻¹) s (z k))
        atTop (𝓝 B) ∧
      ((∀ k, z k = z i) → A = B ∧ ¬ ∃ p, IsMaxOn L univ p) := by
  intro z L i j hi hj A B F
  obtain ⟨hc, hf⟩ := (AE6SN.held_omega w hw hs).1 x i j hi hj
  refine ⟨hc, ?_, hf, SkewLSSN.right_moving_half_normal z hs hi,
    SkewLSSN.left_moving_half_normal z hs hj, ?_⟩
  · constructor
    · rintro ⟨p,hp⟩
      have hm : IsMaxOn (fun m ↦ L (m,p.2)) univ p.1 :=
        fun m _ ↦ hp (mem_univ (m,p.2))
      have ha : IsMaxOn (fun a ↦ L (p.1,a)) univ p.2 :=
        fun a _ ↦ hp (mem_univ (p.1,a))
      refine ⟨p, ?_, (hm.isLocalMax univ_mem).deriv_eq_zero,
        (ha.isLocalMax univ_mem).deriv_eq_zero⟩
      obtain ⟨q,hq⟩ := hc.mp ⟨p,hp⟩
      exact hq.trans (hp (mem_univ q))
    · rintro ⟨p,hp,_,_⟩
      exact hc.mpr ⟨p,hp⟩
  intro hz
  have hAB : A = B := by unfold A B; rw [hz j]
  refine ⟨hAB, fun h ↦ ?_⟩
  obtain ⟨p,hp⟩ := hc.mp h
  have hconst := (LocScaleSN.held_scale_constant_faces i.isLt.pos (z i) hs).1 p.2 p.1
  have hA : A = (2 * φ 0 / s)^(Fintype.card (Σ i, Fin (w i))) := by
    simp [A, SkewLSSN.halfNormalEnvelope, hz, div_pow]
  have hprod : 0 < ∏ k, SkewLSSN.density p.2 p.1 s (z k) :=
    Finset.prod_pos fun _ _ ↦ mul_pos (div_pos (mul_pos two_pos (phi_pos _)) hs) (cdf_pos _)
  have hlog : L p = log (∏ k, SkewLSSN.density p.2 p.1 s (z k)) := by
    unfold L SkewLSSN.logLik
    rw [log_prod (f := fun j ↦ SkewLSSN.density p.2 p.1 s (z j)) (fun _ _ ↦ (mul_pos (div_pos (mul_pos two_pos (phi_pos _)) hs)
      (cdf_pos _)).ne')]
  have hlt : L p < F := by
    rw [hlog, show F = log A by simp only [F, ← hAB, max_self], hA]
    apply log_lt_log hprod
    simpa only [hz] using hconst
  exact hlt.not_ge hp

end UnivariateML.J2SkewNormal

end
