module

public import Asymptotics.Families.GB2NormalBaseline
public import Asymptotics.Families.GB2NormalScoreTransfer

set_option linter.style.header false

/-! # From a fixed GB2 neighborhood to a bounded likelihood comparison

Quadratic separation first confines the likelihood fit and its fitted
lognormal baseline. A second comparison on that bounded set supplies
absolute value errors and the height-relative error for exact selection.

## Deviations

The deterministic argument needs attainment over a neighborhood.
It imposes no uniqueness condition or preliminary rate.
-/

@[expose] public section
open Real
namespace Asymptotics.GB2Normal
open GB2NormalQuadratic GB2NormalScore EMGNormalMoments
noncomputable section

def output (L : Chart → ℝ) (b : ℝ) (p : Chart) : Report :=
  (p,L p-b,L p,flags (component p.2.2.1 p.2.2.2))

def Wins (L : Chart → ℝ) (r : ℝ) (p : Chart) : Prop :=
  0 ≤ p.2.2.2 ∧ ‖p‖ ≤ r ∧ ∀ q : Chart, 0 ≤ q.2.2.2 → ‖q‖ ≤ r → L q ≤ L p

private theorem norm_sq (u v x h : ℝ) :
    ‖(u,v,x,h)‖^2 ≤ u^2+v^2+x^2+h^2 := by
  simp only [Prod.norm_def,Real.norm_eq_abs]
  simp only [max_def]
  split_ifs <;> rw [sq_abs] <;> nlinarith only [sq_nonneg u,sq_nonneg v,sq_nonneg x,sq_nonneg h]

private theorem full_gap (z : V) (p : Chart) (hp : 0 ≤ p.2.2.2) :
    ‖p-fit z‖^2 ≤ 9*(objective z (fit z)-objective z p) := by
  obtain ⟨u,v,x,h⟩ := p
  exact (norm_sq _ _ _ _).trans (separation z u v x h hp)

private theorem base_gap (z : V) (u v : ℝ) :
    ‖(u,v,0,0)-normalFit z‖^2 ≤
      9*(objective z (normalFit z)-objective z (u,v,0,0)) := by
  refine (norm_sq (u-z 0) (v-z 1/2) (0-0) (0-0)).trans ?_
  simp only [normalFit,objective,linear]
  linarith only [sq_nonneg (u-z 0),sq_nonneg (v-z 1/2)]

private theorem confine {z : V} {p q : Chart} {L : Chart → ℝ}
    (hg : ‖p - q‖ ^ 2 ≤ 9 * (objective z q - objective z p))
    (hp : Accurate z L p (1 / 100)) (hq : Accurate z L q (1 / 100))
    (hw : L q ≤ L p) : ‖p‖ ≤ 2*‖q‖ := by
  have ht : ‖p‖ ≤ ‖p-q‖+‖q‖ := by simpa using norm_add_le (p-q) q
  have hs := pow_le_pow_left₀ (norm_nonneg _) ht 2
  apply le_of_sq_le_sq _ (by positivity)
  linarith only [hg,hs,sq_nonneg (‖p-q‖-‖q‖),hw,
    (abs_le.mp hp.1).2,(abs_le.mp hq.1).1,sq_nonneg ‖q‖]

theorem comparison {L : Chart → ℝ} {z : V} {p : Chart} {u v R r d ε : ℝ}
    (hR : 1 ≤ R) (he : 0 < ε) (hd : ε * (2 * R) ^ 2 ≤ d) (hr : 4 * R ≤ r)
    (hz : ‖fit z‖ ≤ R) (hn : ‖normalFit z‖ ≤ R)
    (coarse : ∀ q : Chart, 0 ≤ q.2.2.2 → ‖q‖ ≤ r → Accurate z L q (1 / 100))
    (fine : ∀ q : Chart, 0 ≤ q.2.2.2 → ‖q‖ ≤ 2*R → Accurate z L q ε)
    (hp : Wins L r p) (hb : ‖(u,v,(0:ℝ),(0:ℝ))‖ ≤ r)
    (hmax : ∀ a b : ℝ, L (a,b,0,0) ≤ L (u,v,0,0)) :
    Compared z (output L (L (u,v,0,0)) p) d := by
  have hft : 0 ≤ (fit z).2.2.2 := height_nonneg z
  have hw := hp.2.2 (fit z) hft (by linarith)
  have ht := confine (full_gap z p hp.1) (coarse p hp.1 hp.2.1)
    (coarse (fit z) hft (by linarith)) hw
  have hpt : ‖p‖ ≤ 2*R := by linarith
  have hface := hp.2.2 (face p) le_rfl (by linarith [face_bound p])
  have hw' : L (normalFit z) ≤ L (u,v,0,0) := hmax _ _
  have ht' := confine (base_gap z u v) (coarse (u,v,0,0) le_rfl hb)
    (coarse (normalFit z) le_rfl (by linarith)) hw'
  have A (q : Chart) (hf : 0 ≤ q.2.2.2) (hq : ‖q‖ ≤ 2*R) :
      |L q - objective z q| ≤ d := (fine q hf hq).1.trans (le_trans (by gcongr) hd)
  have B : |L (u,v,0,0)-objective z (normalFit z)| ≤ d := by
    have h₁ := A (normalFit z) le_rfl (by linarith)
    have h₂ := A (u,v,0,0) le_rfl (by linarith)
    exact abs_le.mpr ⟨by linarith only [(abs_le.mp h₁).1,hw'],
      by linarith only [(abs_le.mp h₂).2,normal_max z u v]⟩
  have hε : ε*‖p‖ ≤ d := (mul_le_mul_of_nonneg_left
    (show ‖p‖ ≤ (2*R)^2 by nlinarith) he.le).trans hd
  have F := (abs_le.mp (fine p hp.1 hpt).2).2
  rw [abs_of_nonneg hp.1] at F
  refine ⟨L,p.1,p.2.1,p.2.2.1,p.2.2.2,_,⟨hp.1,hw,hface,A _ hft (by linarith),
    A p hp.1 hpt,?_⟩,B,rfl⟩
  change objective z (face p) - objective z p ≤ L (face p) - L p + d*p.2.2.2
  linarith only [F,mul_le_mul_of_nonneg_right hε hp.1]

end
end Asymptotics.GB2Normal
end
