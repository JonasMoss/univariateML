module

public import Asymptotics.Families.NIGCauchyContrast
import Mathlib.Tactic

set_option linter.style.header false

/-! # Confinement and convergence of the Cauchy tail contrast

Choose one fixed shape where the limiting penalty per unit shape
exceeds the linear part by more than one. The finite-sample scaling
inequality extends that bound to every larger shape. A lower bound
on the gain then bounds both scaled coordinates.

## Deviations

These are pathwise results conditional on convergence of the sample mean
and regular coordinates. No rate for those convergences is required.
-/

@[expose] public section
open Real Set Filter Topology

namespace Asymptotics.NIGCauchy
open LeftEMGEdgeUnique (good)

variable {α : Type*} {l : Filter α} [l.NeBot] {N : α → ℕ} {p : BhattRace.Path}
  {v : α → V} {S : ℝ} {a : α → ℝ × ℝ} {held : Bool}

omit [l.NeBot] in
private theorem coord_limit (hv : Tendsto v l (𝓝 center)) :
    Tendsto (fun j ↦ v j 0) l (𝓝 0) ∧ Tendsto (fun j ↦ v j 1) l (𝓝 1) := by
  have h (i : Fin 2) := ((PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) i).tendsto center).comp hv
  exact ⟨h 0,h 1⟩

theorem tail_limit (hx : p.2 ∈ good) (hn : Tendsto N l atTop)
    (hv : Tendsto v l (𝓝 center)) (hs : Tendsto (fun j ↦ mean (obs (N j) p)) l (𝓝 S))
    (ha : ∀ᶠ j in l, a j ∈ cone held) {b : ℝ × ℝ} (hb : Tendsto a l (𝓝 b)) :
    Tendsto (fun j ↦ tail (obs (N j) p) (v j) (a j)) l (𝓝 (objective (points p.2) S b)) := by
  obtain ⟨hm,hd⟩ := coord_limit hv
  have h1 := hd.mul ((hb.fst_nhds.pow 2).sub (hb.snd_nhds.pow 2)).sqrt
  have h2 := (hs.sub hm).mul hb.snd_nhds
  have ht : ∀ᶠ j in l, 0 ≤ (a j).1 := ha.mono fun j hj ↦ (abs_nonneg _).trans hj.1
  have h3 := penalty_limit (p:=p) hx hn hb.fst_nhds ht hd hm
  rw [one_mul] at h1
  rw [sub_zero] at h2
  exact (h1.add h2).sub h3

private theorem one_bound {n : ℕ} (y : Fin n → ℝ) (w : V) {r : ℝ × ℝ} (hr : r ∈ cone held)
    {u A M : ℝ} (hu : 0 < u) (hA : 0 ≤ A)
    (hc : |w 1| + |mean y - w 0| ≤ A) (ht : (A + 1) * u ≤ tax y w u)
    (hm : -M ≤ tail y w r) :
    ‖r‖ ≤ max (max u M) (A * max u M) ∧ tail y w r ≤ max (max u M) (A * max u M) := by
  have hp := (abs_nonneg r.2).trans hr.1
  have h : tail y w r ≤ A*r.1 - tax y w r.1 :=
    (tail_le y w hr).trans (sub_le_sub (mul_le_mul_of_nonneg_right hc hp) le_rfl)
  have hb : r.1 ≤ max u M := by
    rcases le_total r.1 u with h₁ | h₁
    · exact h₁.trans (le_max_left _ _)
    have h₂ := (mul_le_mul_of_nonneg_left ht hp).trans (tax_scale y w hu h₁)
    have h₃ : (A+1)*r.1 ≤ tax y w r.1 :=
      le_of_mul_le_mul_left (by linarith only [h₂] : u*((A+1)*r.1) ≤ u*tax y w r.1) hu
    exact (show r.1 ≤ M by linarith only [h,h₃,hm]).trans (le_max_right _ _)
  constructor
  · rw [Prod.norm_def,Real.norm_eq_abs,Real.norm_eq_abs,abs_of_nonneg hp]
    exact (max_le hb (hr.1.trans hb)).trans (le_max_left _ _)
  · have hpos : 0 ≤ tax y w r.1 := Finset.sum_nonneg fun i _ ↦
      (cost_bound (div_nonneg (mul_nonneg hp (sqrt_nonneg _)) (Nat.cast_nonneg _))).1
    exact ((h.trans (sub_le_self _ hpos)).trans
      (mul_le_mul_of_nonneg_left hb hA)).trans (le_max_right _ _)

theorem tail_bound (hx : p.2 ∈ good) (hn : Tendsto N l atTop)
    (hv : Tendsto v l (𝓝 center)) (hs : Tendsto (fun j ↦ mean (obs (N j) p)) l (𝓝 S))
    (ha : ∀ᶠ j in l, a j ∈ cone held) {M : ℝ}
    (hm : ∀ᶠ j in l, -M ≤ tail (obs (N j) p) (v j) (a j)) :
    ∃ R : ℝ, ∀ᶠ j in l, ‖a j‖ ≤ R ∧ tail (obs (N j) p) (v j) (a j) ≤ R := by
  obtain ⟨hm',hd⟩ := coord_limit hv
  let A := |(1:ℝ)| + |S - 0| + 1
  have hA : 0 ≤ A := by unfold A; positivity
  have h := (hd.abs.add (hs.sub hm').abs).eventually (gt_mem_nhds
    (show |(1:ℝ)| + |S - 0| < A from lt_add_one _))
  obtain ⟨u,hu,hc⟩ := penalty_superlinear (sizes hx) (A+1)
  have ht := penalty_limit (p:=p) hx hn (tendsto_const_nhds (x:=u))
    (Eventually.of_forall fun _ ↦ hu.le) hd hm'
  refine ⟨max (max u M) (A * max u M),?_⟩
  filter_upwards [ha,hm,h,ht.eventually (lt_mem_nhds hc)] with j hj hM h₁ h₂
  exact one_bound (obs (N j) p) (v j) hj hu hA h₁.le h₂.le hM

end Asymptotics.NIGCauchy
