module
public import UnivariateML.Family.SichelLimit
public import UnivariateML.Family.SichelEndpoint
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.Ring
import Mathlib.Tactic.Positivity
import Mathlib.Tactic.FunProp
import Mathlib.Tactic.GCongr

set_option linter.style.header false

@[expose] public section
open Set MeasureTheory ProbabilityTheory Filter Topology Real
open scoped NNReal ENNReal

/-! # Coordinate holds and directions at infinity for Sichel fits

Coordinate equalities are imposed on the public parameters λ, χ, ψ.
At least two coordinates must be free to reach a nondegenerate
Poisson limit. In that case each positive Poisson rate is reachable.

## Deviations

Holds are exact equalities at an admissible reference point. The results
do not cover nonlinear restrictions on the three coefficients.
-/

namespace UnivariateML.Sichel
open MixedPoisson

structure Holds where
  index : Prop
  chi : Prop
  psi : Prop

namespace Holds

def matchesAt (H : Holds) (b p : Coeff) :=
  (H.index → p.1 = b.1) ∧ (H.chi → p.2.1 = b.2.1) ∧ (H.psi → p.2.2 = b.2.2)

def fits (H : Holds) (b : Coeff) := {p : Coeff | H.matchesAt b p ∧ param p ∈ domain}

def twoFree (H : Holds) :=
  (¬ H.chi ∧ ¬ H.psi) ∨ (¬ H.index ∧ ¬ H.psi) ∨ (¬ H.index ∧ ¬ H.chi)

variable {H : Holds} {b p : Coeff} {u : ℕ → Coeff}

theorem mem (H : Holds) (hb : param b ∈ domain) : b ∈ H.fits b :=
  ⟨⟨fun _ ↦ rfl, fun _ ↦ rfl, fun _ ↦ rfl⟩, hb⟩

theorem matches_limit (hu : ∀ n, u n ∈ H.fits b) (ht : Tendsto u atTop (𝓝 p)) :
    H.matchesAt b p := by
  refine ⟨fun hl ↦ ?_, fun hc ↦ ?_, fun hd ↦ ?_⟩
  · exact tendsto_nhds_unique ht.fst_nhds (tendsto_const_nhds.congr'
      (.of_forall fun n ↦ ((hu n).1.1 hl).symm))
  · exact tendsto_nhds_unique ht.snd_nhds.fst_nhds (tendsto_const_nhds.congr'
      (.of_forall fun n ↦ ((hu n).1.2.1 hc).symm))
  · exact tendsto_nhds_unique ht.snd_nhds.snd_nhds (tendsto_const_nhds.congr'
      (.of_forall fun n ↦ ((hu n).1.2.2 hd).symm))

theorem free_of_escape (hu : ∀ n, u n ∈ H.fits b) {a : ℕ → ℝ} (hz : Tendsto a atTop (𝓝 0))
    (ht : Tendsto (fun n ↦ a n • u n) atTop (𝓝 p))
    (he : (0 < p.2.1 ∧ 0 < p.2.2) ∨ (p.1 ≠ 0 ∧ 0 < p.2.2) ∨ (p.1 ≠ 0 ∧ 0 < p.2.1)) :
    H.twoFree := by
  have hconst {x : ℕ → ℝ} {y z : ℝ} (hx : ∀ n, x n = y)
      (ht' : Tendsto (fun n ↦ a n * x n) atTop (𝓝 z)) : z = 0 := by
    simpa only [zero_mul] using tendsto_nhds_unique ht'
      ((hz.mul_const y).congr' (.of_forall fun n ↦ by simp only [hx n]))
  have hi (h : H.index) : p.1 = 0 :=
    hconst (x := fun n ↦ (u n).1) (fun n ↦ (hu n).1.1 h) ht.fst_nhds
  have hc (h : H.chi) : p.2.1 = 0 :=
    hconst (x := fun n ↦ (u n).2.1) (fun n ↦ (hu n).1.2.1 h) ht.snd_nhds.fst_nhds
  have hd (h : H.psi) : p.2.2 = 0 :=
    hconst (x := fun n ↦ (u n).2.2) (fun n ↦ (hu n).1.2.2 h) ht.snd_nhds.snd_nhds
  rcases he with h|h|h
  · exact Or.inl ⟨fun t ↦ h.1.ne' (hc t), fun t ↦ h.2.ne' (hd t)⟩
  · exact Or.inr (Or.inl ⟨fun t ↦ h.1 (hi t), fun t ↦ h.2.ne' (hd t)⟩)
  · exact Or.inr (Or.inr ⟨fun t ↦ h.1 (hi t), fun t ↦ h.2.ne' (hc t)⟩)

theorem approachable (hb : param b ∈ domain) (hp : H.matchesAt b p)
    (hr : regular (param p)) : ∃ u : ℕ → Coeff, (∀ n, u n ∈ H.fits b) ∧ Tendsto u atTop (𝓝 p) := by
  let a (n : ℕ) : ℝ := 1 / (n+1:ℝ)
  let w (x y : ℝ) (n : ℕ) := x + a n * (y-x)
  have hw {x y : ℝ} (hx : 0 ≤ x) (hy : 0 < y) (n : ℕ) : 0 < w x y n := by
    have ha : a n ≤ 1 := (div_le_one (by positivity)).mpr (by simp)
    have ha' : 0 < a n := by unfold a; positivity
    unfold w
    nlinarith
  have ht (x y : ℝ) : Tendsto (w x y) atTop (𝓝 x) := by
    have ha : Tendsto a atTop (𝓝 0) := tendsto_one_div_add_atTop_nhds_zero_nat
    simpa only [zero_mul, add_zero] using (ha.mul_const (y-x)).const_add x
  refine ⟨fun n ↦ (p.1, w p.2.1 b.2.1 n, w p.2.2 b.2.2 n), ?_,
    tendsto_const_nhds.prodMk_nhds ((ht _ _).prodMk_nhds (ht _ _))⟩
  intro n
  refine ⟨⟨hp.1, fun h ↦ ?_, fun h ↦ ?_⟩,
    hw hr.1 hb.1 n, hw hr.2.1 hb.2 n⟩
  · simp [w, hp.2.1 h]
  · simp [w, hp.2.2 h]

theorem poisson_limit (hb : param b ∈ domain) (hf : H.twoFree) {m : ℝ} (hm : 0 < m)
    (x : ℕ → ℕ) (n : ℕ) :
    ∃ v : ℝ → Coeff, (∀ t, 0 < t → v t ∈ H.fits b) ∧
      Tendsto (fun t ↦ logLikelihood x n (param (v t))) atTop
        (𝓝 (∑ i ∈ Finset.range n, Real.log (pmf m (x i)))) := by
  let v (a c t : ℝ) : Coeff := (b.1 + t*(a-c), b.2.1 + 2*t*c*m, b.2.2 + 2*t*a/m)
  have h (a c : ℝ) (ha : 0 ≤ a) (hc : 0 ≤ c) (_hac : 0 < a+c)
      (hi : H.index → a = c) (hl : H.chi → c = 0) (hd : H.psi → a = 0) :
      ∀ t, 0 < t → v a c t ∈ H.fits b := by
    intro t ht
    refine ⟨⟨fun h ↦ ?_, fun h ↦ ?_, fun h ↦ ?_⟩, path_mem hb hm ha hc ht⟩
    · simp [v, hi h]
    · simp [v, hl h]
    · simp [v, hd h]
  rcases hf with hf|hf|hf
  · have h1 := h 1 1 zero_le_one zero_le_one (by norm_num)
    exact ⟨v 1 1, h1 (fun _ ↦ rfl) (fun t ↦ (hf.1 t).elim) (fun t ↦ (hf.2 t).elim),
      path_logLikelihood hb hm zero_le_one zero_le_one (by norm_num) x n⟩
  · have h1 := h 1 0 zero_le_one le_rfl (by norm_num)
    exact ⟨v 1 0, h1 (fun t ↦ (hf.1 t).elim) (fun _ ↦ rfl) (fun t ↦ (hf.2 t).elim),
      path_logLikelihood hb hm zero_le_one le_rfl (by norm_num) x n⟩
  have h1 := h 0 1 le_rfl zero_le_one (by norm_num)
  exact ⟨v 0 1, h1 (fun t ↦ (hf.1 t).elim) (fun t ↦ (hf.2 t).elim) (fun _ ↦ rfl),
    path_logLikelihood hb hm le_rfl zero_le_one (by norm_num) x n⟩

end Holds

theorem subsequence (u : ℕ → Coeff) :
    ∃ φ : ℕ → ℕ, StrictMono φ ∧
      ((∃ p, Tendsto (u ∘ φ) atTop (𝓝 p)) ∨
      ∃ (a : ℕ → ℝ) (p : Coeff), (∀ n, 0 < a n) ∧ Tendsto a atTop (𝓝 0) ∧
        Tendsto (fun n ↦ a n • (u ∘ φ) n) atTop (𝓝 p) ∧ p ≠ 0) := by
  let a (n : ℕ) : ℝ := (1 + ‖u n‖)⁻¹
  have ha (n : ℕ) : 0 < a n := by unfold a; positivity
  have he (n : ℕ) : a n + ‖a n • u n‖ = 1 := by
    rw [norm_smul, Real.norm_of_nonneg (ha n).le]
    calc
      _ = a n * (1 + ‖u n‖) := by ring
      _ = 1 := inv_mul_cancel₀ (by positivity)
  obtain ⟨⟨d,p⟩, ⟨hd, _⟩, φ, hφ, ht⟩ := ((isCompact_Icc (a := (0:ℝ)) (b := 1)).prod
    (isCompact_closedBall (0:Coeff) 1)) |>.tendsto_subseq
      (x := fun n ↦ (a n, a n • u n)) (fun n ↦ by
      refine ⟨⟨(ha n).le, by linarith [he n, norm_nonneg (a n • u n)]⟩, ?_⟩
      rw [Metric.mem_closedBall, dist_zero_right]
      linarith [he n, ha n])
  have ht1 : Tendsto (a ∘ φ) atTop (𝓝 d) := ht.fst_nhds
  have ht2 : Tendsto (fun n ↦ a (φ n) • u (φ n)) atTop (𝓝 p) := ht.snd_nhds
  refine ⟨φ, hφ, ?_⟩
  rcases (show 0 ≤ d from hd.1).eq_or_lt with h|h
  · subst d
    refine Or.inr ⟨a ∘ φ, p, fun n ↦ ha _, ht1, ht2, fun hp ↦ ?_⟩
    have hh : (0:ℝ) + ‖p‖ = 1 := tendsto_nhds_unique (ht1.add ht2.norm)
      (tendsto_const_nhds.congr' (.of_forall fun n ↦ (he (φ n)).symm))
    simp [hp] at hh
  refine Or.inl ⟨d⁻¹ • p, ((ht1.inv₀ h.ne').smul ht2).congr' (.of_forall fun n ↦ ?_)⟩
  exact inv_smul_smul₀ (ha (φ n)).ne' _

end UnivariateML.Sichel
end
