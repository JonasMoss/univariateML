module

public import Asymptotics.Families.LeftEMGEdgeLaw

set_option linter.style.header false

/-! # Pathwise agreement of the EMG reports

Subtract the same hard-fit fluctuations from every report. The
remaining rate error is the finer correction divided by √n, so
these differences converge even on paths where the score oscillates.

## Deviations

The claim concerns the exponential spacing coupling. The next step
transfers the diameter of the whole maximizing set to iid data.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.LeftEMGEdgeResidual
open LeftEMGEdgeWindow LeftEMGEdgeWinner LeftEMGEdgeSample LeftEMGEdgeRecovery
open LeftEMGEdgeLaw Twopiece4GedPathLaw

noncomputable def baseline (n : ℕ) (y m : ℝ) : Report :=
  ((y, 0, sqrt n * (m⁻¹ - 1), y), 0, 0, 2 * (y + n * (bulk m 0 m⁻¹ - bulk m 0 1)), 0)

theorem residual {n : ℕ} (hn : 0 < n) (y m : ℝ) (p : Point) (g : ℝ) :
    let b := n * (rate (m - p.1 / n) (p.2 / n) - m⁻¹)
    report n y m p g - baseline n y m =
      ((offset n m p.1 p.2, p.2, b / sqrt n, 0), g, if p = 0 then 1 else 0, 2 * g, b) := by
  intro b
  have hN : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  have h (a : ℝ) : sqrt n * (a - 1) - sqrt n * (m⁻¹ - 1) =
      n * (a - m⁻¹) / sqrt n := by
    rw [eq_div_iff (by positivity : sqrt n ≠ 0)]
    linear_combination (a - m⁻¹) * sq_sqrt hN.le
  simp only [report, baseline, Prod.mk_sub_mk, h, sub_zero, sub_self, add_sub_cancel_left, b,
    Prod.mk.injEq, and_true, true_and]
  ring

def win (x : Path) (n : ℕ) (p : Point) : Prop :=
  p ∈ insert 0 (chart n) ∧ IsMaxOn (sample x (centered x) n) (insert 0 (chart n)) p

noncomputable def raceReport (x : Path) (n : ℕ) (p : Point) :=
  report n (x 0) (centered x n) p (sample x (centered x) n p)

/-- A single probability-one event works for every possible sequence
of maximizers. -/
theorem common_limit : ∀ᵐ x ∂stdExpSpace, ∃ a : Report, ∀ w : ℕ → Point,
    (∀ᶠ n in atTop, win x n (w n)) →
    Tendsto (fun n ↦ raceReport x n (w n) - baseline n (x 0) (centered x n)) atTop (𝓝 a) := by
  filter_upwards [centered_ae, edge_selection, unique, unique_winner] with x hm hs hu hw
  obtain ⟨ha, hb⟩ := (hw (winner x)).mpr rfl
  let p := winner x
  let g := limit x p
  refine ⟨((p.1, p.2, 0, 0), g, if p = 0 then 1 else 0, 2 * g, p.1), ?_⟩
  intro w h
  have H := hs hu _ ha hb _ hm w h
  have hd := H.fst_nhds.fst_nhds.fst_nhds
  have ht := H.fst_nhds.fst_nhds.snd_nhds
  have hg := H.fst_nhds.snd_nhds
  have hN := tendsto_natCast_atTop_atTop (R := ℝ)
  have hr := rate_limit hN hm hd ht
  have ho : Tendsto (fun n : ℕ ↦ offset n (centered x n) (w n).1 (w n).2)
      atTop (𝓝 p.1) := by
    simpa [offset] using hd.sub ((hr.mul (ht.pow 2)).div_atTop hN)
  have hc := H.snd_nhds.snd_nhds
  have hz := hc.div_atTop (tendsto_sqrt_atTop.comp hN)
  have h1 := ho.prodMk_nhds (ht.prodMk_nhds (hz.prodMk_nhds (tendsto_const_nhds (x := (0 : ℝ)))))
  have h2 := hg.prodMk_nhds (H.snd_nhds.fst_nhds.prodMk_nhds ((hg.const_mul 2).prodMk_nhds hc))
  refine (h1.prodMk_nhds h2).congr' ?_
  filter_upwards [eventually_gt_atTop 0] with n hn
  exact (residual hn _ _ _ _).symm

theorem close {ε : ℝ} (hε : 0 < ε) : ∀ᵐ x ∂stdExpSpace,
    ∀ᶠ n in atTop, ∀ p q, win x n p → win x n q →
      dist (raceReport x n p) (raceReport x n q) < ε := by
  classical
  filter_upwards [common_limit, fit_ae 0 zero_lt_one] with x h hf
  obtain ⟨a, ha⟩ := h
  let bad (n : ℕ) (z : Point × Point) := win x n z.1 ∧ win x n z.2 ∧
    ε ≤ dist (raceReport x n z.1) (raceReport x n z.2)
  let v (n : ℕ) := fit 1 n (obs 0 1 n x)
  let z (n : ℕ) := if h : ∃ z, bad n z then h.choose else (v n, v n)
  have hz : ∀ᶠ n in atTop, win x n (z n).1 ∧ win x n (z n).2 := by
    filter_upwards [hf] with n hn
    unfold z
    split
    next h => exact ⟨h.choose_spec.1, h.choose_spec.2.1⟩
    exact ⟨hn,hn⟩
  have hh := (ha _ (hz.mono fun _ h ↦ h.1)).dist (ha _ (hz.mono fun _ h ↦ h.2))
  rw [dist_self] at hh
  filter_upwards [hh.eventually_lt_const hε] with n hn p q hp hq
  rw [dist_sub_right] at hn
  by_contra! h
  have he : ∃ z, bad n z := ⟨(p,q), hp,hq,h⟩
  have hh' : bad n (z n) := by rw [show z n = he.choose from dite_eq_left he]; exact he.choose_spec
  exact hn.not_ge hh'.2.2

end Asymptotics.LeftEMGEdgeResidual
