module

public import Asymptotics.Families.PearsonIVPowerLimits
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Exhaustion of the finite-power Pearson IV boundary

For a collapsing width, positive limiting margin kills the
likelihood. At zero limiting margin the varying multiplicity
power costs a nonpositive term, so the same boundary comparisons
suffice without any restriction on the joint rates.

## Deviations

These exclusion lemmas use a strict improvement over a reference
level which itself may tie one or more boundary values.
-/

@[expose] public section

open Real Filter Topology Set MeasureTheory ProbabilityTheory RealInnerProductSpace
open UnivariateML.PearsonIV
open scoped ENNReal InnerProductSpace

namespace Asymptotics.PearsonIV.Mixed

noncomputable section

namespace Power

open Inverse
variable {ι : Type*} {l : Filter ι} {D W M T N Y : ι → ℝ} {n : ℕ} {x : Fin n → ℝ}
variable {m d e w t y B : ℝ}
variable {A C J : Set ℝ} {f : ℝ → ℝ} {b a v ν : ℝ}

/-- A is the power range, C the locations, J the skews. The offset
coefficient f is zero for held location and 1/(2m) for free location. -/
structure Region (A C J : Set ℝ) (f : ℝ → ℝ) : Prop where
  proper : ∀ m ∈ A, 1 / 2 < m
  choices : J = univ ∨ ∃ ν, J = {ν}
  closed : IsClosed C
  policy : ∀ m ∈ A, Policy C m (f m)
  cont : ∀ m ∈ A, ContinuousAt f m

structure Edges (x : Fin n → ℝ) (A C J : Set ℝ) (f : ℝ → ℝ) (b : ℝ) : Prop where
  margins : ∀ m ∈ A, ∀ t ∈ C, 0 ≤ margin x t m
  finite : ∀ m ∈ A, ∀ t ∈ C, margin x t m = 0 → ∀ ν ∈ J,
    Collapse.face x t (ν * f m) m ν ≤ b
  inverse : J = univ → ∀ m ∈ A, ∀ t ∈ C, ∀ e, |e| = 1 → ∀ w > 0, Vlike x t e m w ≤ exp b
  joint : J = univ → ∀ m ∈ A, ∀ t ∈ C, margin x t m = 0 →
    ∀ e, |e| = 1 → corner x m e t (f m) ≤ exp b

theorem margin_limit (hm : Tendsto M l (𝓝 m)) (x : Fin n → ℝ) (t : ℝ) :
    Tendsto (fun i ↦ margin x t (M i)) l (𝓝 (margin x t m)) :=
  (show Continuous (margin x t) by unfold margin; fun_prop).continuousAt.tendsto.comp hm

variable [l.NeBot]

private theorem shrinking {U : ι → ℝ} {u : ℝ}
    (hm : Tendsto M l (𝓝 m)) (hw : Tendsto W l (𝓝[>] 0)) (hu : Tendsto U l (𝓝 u))
    (hne : ∀ᶠ i in l, 0 ≤ margin x t (M i))
    (hle : ∀ᶠ i in l, exp B ≤ U i * exp (margin x t (M i) * log (W i))) :
    margin x t m = 0 ∧ exp B ≤ u := by
  have ht := margin_limit hm x t
  have hk := tendsto_log_nhdsGT_zero.comp hw
  rcases (ge_of_tendsto ht hne).eq_or_lt with he|he
  · refine ⟨he.symm,ge_of_tendsto hu ?_⟩
    filter_upwards [hle,hne,hk.eventually (eventually_lt_atBot 0)] with i hi hj hh
    have hp := pos_of_mul_pos_left ((exp_pos B).trans_le hi) (exp_pos _).le
    exact hi.trans (mul_le_of_le_one_right hp.le
      (exp_le_one_iff.mpr (mul_nonpos_of_nonneg_of_nonpos hj hh.le)))
  have hz := Tendsto.pos_mul_atBot he ht hk
  have hzero := ge_of_tendsto (hu.mul (tendsto_exp_atBot.comp hz)) hle
  rw [mul_zero] at hzero
  exact ((exp_pos _).not_ge hzero).elim

variable (hr : Region A C J f) (hb : Edges x A C J f b) (hlt : b < B)
  (hm : Tendsto M l (𝓝 m)) (ha : m ∈ A) (hM : ∀ᶠ i in l, M i ∈ A)
  (hμ : Tendsto T l (𝓝 t)) (ht : t ∈ C) (hT : ∀ᶠ i in l, T i ∈ C)
include hr hb hlt hm ha hM hμ ht hT

theorem finite_escape (hs : Tendsto W l (𝓝[>] 0)) (hn : Tendsto N l (𝓝 ν)) (hj : ν ∈ J)
    (hl : ∀ᶠ i in l, B ≤ logLik x (T i) (W i) (M i) (N i)) : False := by
  have hh := smooth_limit (hr.proper _ ha) hm hn hμ (tendsto_nhds_of_tendsto_nhdsWithin hs)
    ((hr.cont _ ha).tendsto.comp hm) x
  have hne := hM.mono fun _ hi ↦ hb.margins _ hi _ ht
  have hu : ∀ᶠ i in l, exp B ≤ exp (Collapse.smoothPart x t (N i * f (M i))
      (M i) (N i) (T i) (W i)) * exp (margin x t (M i) * log (W i)) := by
    filter_upwards [hμ.eventually (Collapse.eventually_near x t),hl,hT,hM,
      hs.eventually self_mem_nhdsWithin] with i hi hi' hj' hk hs'
    rw [← exp_add,exp_le_exp]
    refine hi'.trans (Collapse.upper hs' hi ?_)
    rcases (hr.policy _ hk).center with he|⟨he,he'⟩
    · rw [he, ← mul_div_assoc, mul_one]
      exact Collapse.central_max (hr.proper _ hk) _ _
    rw [he, he' _ ht _ hj', sub_self, zero_div, mul_zero]
  obtain ⟨he,hle⟩ := shrinking hm hs hh.rexp hne hu
  exact hlt.not_ge ((exp_le_exp.mp hle).trans (hb.finite _ ha _ ht he _ hj))

theorem inverse_escape [l.IsCountablyGenerated] (hj : J = univ) (he : |e| = 1)
    (hd : Tendsto D l (𝓝[>] 0)) (hw : Tendsto W l (𝓝 w)) (hp : ∀ᶠ i in l, 0 < W i)
    (hl : ∀ᶠ i in l, B ≤ logLik x (T i) (D i * W i) (M i) (-e / D i)) : False := by
  have hw' : 0 ≤ w := ge_of_tendsto hw (hp.mono fun _ hh ↦ hh.le)
  rcases hw'.eq_or_lt with rfl|hpos
  · have hwz : Tendsto W l (𝓝[>] 0) := tendsto_nhdsWithin_iff.mpr ⟨hw, hp⟩
    have hu : ∀ᶠ i in l, exp B ≤ product x (M i) e (D i) (W i) t (T i) (f (M i)) *
        exp (margin x t (M i) * log (W i)) := by
      filter_upwards [hl,hp,hd.eventually self_mem_nhdsWithin,hT,hM] with i hi hw' hd' hh hk
      exact (exp_le_exp.mpr hi).trans
        (upper (hr.policy _ hk) (hr.proper _ hk) he hd' hw' ht hh x)
    have hh := corner_limit (hr.proper _ ha) hm he hd hwz hμ x ((hr.cont _ ha).tendsto.comp hm)
    obtain ⟨hk,hle⟩ := shrinking hm hwz hh (hM.mono fun _ hi ↦ hb.margins _ hi _ ht) hu
    exact (exp_lt_exp.mpr hlt).not_ge (hle.trans (hb.joint hj _ ha _ ht hk _ he))
  have hh := inverse_limit (hr.proper _ ha) hm he hd hw hp hpos hμ x
  exact ((hb.inverse hj _ ha _ ht _ he _ hpos).trans_lt (exp_lt_exp.mpr hlt)).not_ge
    (ge_of_tendsto hh (hl.mono fun _ hi ↦ exp_le_exp.mpr hi))

end Power

end
end Asymptotics.PearsonIV.Mixed
end
