module

public import Asymptotics.Families.GB2EdgeArea
public import Asymptotics.Families.GB2EdgeHard
public import Asymptotics.Families.GB2EdgeLarge
public import Asymptotics.Families.GB2EdgeSubsequence
public import Asymptotics.Families.GB2EdgeRanks

set_option linter.style.header false

/-! # Compactness of competing nonhard trials at the GB2 edge

Both widths and the displacement from the first observation are measured
in units of the fitted exponential rate times sample size. The total width
is w. The fractions u and k sum to one. The displacement is w times b.

## Deviations

The observation path must satisfy the stated rank laws. In the finite
experiment the total width divided by sample size must tend to zero.
The result does not assume a limit or a rate for the rescaled fit.
-/

@[expose] public section
open Set Filter Topology
namespace Asymptotics.GB2Edge

structure Trial where
  w : ℝ
  u : ℝ
  k : ℝ
  b : ℝ
  pos : 0 < w
  left : 0 ≤ u
  right : 0 ≤ k
  unit : u + k = 1

def Approaches (p : ℕ → Trial) (q : Trial) : Prop :=
  Tendsto (fun n ↦ (p n).w) atTop (𝓝 q.w) ∧ Tendsto (fun n ↦ (p n).u) atTop (𝓝 q.u) ∧
  Tendsto (fun n ↦ (p n).k) atTop (𝓝 q.k) ∧ Tendsto (fun n ↦ (p n).b) atTop (𝓝 q.b)

def Competes (N : ℕ) (Y : ℕ → ℝ) (r : ℝ) (p : Trial) : Prop :=
  (1 + r * p.k) * (∑ i ∈ Finset.range N, penalty p.u p.k (Y i / p.w - p.b)) ≤
    p.w * (p.b + drift r p.u p.k)

/-- Intermediate ranks are required only on subsequences on which the proposed
total width diverges. -/
structure RankPath (N : ℕ → ℕ) (Y : ℕ → ℕ → ℝ) (w : ℕ → ℝ) : Prop where
  size : Tendsto N atTop atTop
  zero : ∀ n, Y n 0 = 0
  sorted : ∀ n, MonotoneOn (Y n) (Iio (N n))
  fixed : ∀ j, ∃ z, Tendsto (fun n ↦ Y n j) atTop (𝓝 z)
  many : Tendsto (fun n ↦ (N n : ℝ) / w n) atTop atTop
  ranks : ∀ φ : ℕ → ℕ, StrictMono φ → Tendsto (w ∘ φ) atTop atTop →
    ∀ v : ℝ, 0 < v → Tendsto (fun n ↦ Y (φ n) ⌊w (φ n) * v⌋₊ / w (φ n)) atTop (𝓝 v)

variable {N : ℕ → ℕ} {Y : ℕ → ℕ → ℝ} {p : ℕ → Trial} {r : ℕ → ℝ}

theorem RankPath.subseq {w : ℕ → ℝ} (h : RankPath N Y w) {φ : ℕ → ℕ} (hφ : StrictMono φ) :
    RankPath (N ∘ φ) (Y ∘ φ) (w ∘ φ) := by
  refine ⟨h.size.comp hφ.tendsto_atTop, fun n ↦ h.zero _, fun n ↦ h.sorted _, ?_,
    h.many.comp hφ.tendsto_atTop, fun ψ hψ hw ↦ h.ranks (φ ∘ ψ) (hφ.comp hψ) hw⟩
  intro j
  obtain ⟨z,hz⟩ := h.fixed j
  exact ⟨z, hz.comp hφ.tendsto_atTop⟩

private theorem first_cost {n : ℕ} {y : ℕ → ℝ} {a : ℝ} {q : Trial} (hn : 0 < n)
    (hy : y 0 = 0) (ha : 0 ≤ a) (hc : Competes n y a q) :
    penalty q.u q.k (-q.b) ≤ q.w * (q.b + drift a q.u q.k) := by
  let f (i : ℕ) := penalty q.u q.k (y i / q.w - q.b)
  have hp (i : ℕ) : 0 ≤ f i := penalty_nonneg q.left q.right _
  have h := Finset.single_le_sum (f := f) (fun i _ ↦ hp i) (Finset.mem_range.mpr hn)
  have h0 : f 0 = penalty q.u q.k (-q.b) := by simp [f, hy]
  rw [h0] at h
  exact h.trans ((le_mul_of_one_le_left (Finset.sum_nonneg fun i _ ↦ hp i)
    (le_add_of_nonneg_right (mul_nonneg ha q.right))).trans hc)

private theorem direction {U K : ℝ} (h : RankPath N Y (fun n ↦ (p n).w))
    (hr : ∀ n, 0 ≤ r n) (tr : Tendsto r atTop (𝓝 0))
    (tu : Tendsto (fun n ↦ (p n).u) atTop (𝓝 U))
    (tk : Tendsto (fun n ↦ (p n).k) atTop (𝓝 K))
    (hc : ∀ᶠ n in atTop, Competes (N n) (Y n) (r n) (p n)) :
    ∃ q : Trial, ∃ φ : ℕ → ℕ, StrictMono φ ∧ Approaches (p ∘ φ) q := by
  have hU := ge_of_tendsto tu (Eventually.of_forall fun n ↦ (p n).left)
  have hK := ge_of_tendsto tk (Eventually.of_forall fun n ↦ (p n).right)
  have hUK := tendsto_nhds_unique (tu.add tk)
    (tendsto_const_nhds.congr fun n ↦ (p n).unit.symm)
  have tc := drift_limit hr (fun n ↦ (p n).left) (fun n ↦ (p n).right)
    (fun n ↦ (p n).unit) tr tu tk
  have ha (n : ℕ) : 1 ≤ 1 + r n * (p n).k :=
    le_add_of_nonneg_right (mul_nonneg (hr n) (p n).right)
  have hsmall (φ : ℕ → ℕ) (hm : StrictMono φ)
      (tw : Tendsto ((fun n ↦ (p n).w) ∘ φ) atTop (𝓝 0)) : False := by
    have t := hm.tendsto_atTop
    apply no_collapse (b := fun n ↦ (p (φ n)).b) (fun n ↦ (p (φ n)).left)
      (fun n ↦ (p (φ n)).right) (fun n ↦ (p (φ n)).unit) (fun n ↦ (p (φ n)).pos)
      (tu.comp t) (tk.comp t) tw (tc.comp t)
    · intro he
      subst U
      exact drift_kink hK hUK
    · filter_upwards [t.eventually hc, (h.size.comp t).eventually (eventually_gt_atTop 0)]
        with n hn hn'
      exact first_cost hn' (h.zero _) (hr _) hn
  have hlarge (φ : ℕ → ℕ) (hm : StrictMono φ)
      (tw : Tendsto ((fun n ↦ (p n).w) ∘ φ) atTop atTop) : False := by
    have t := hm.tendsto_atTop
    exact no_diverge (b := fun n ↦ (p (φ n)).b) (fun n ↦ (p (φ n)).left)
      (fun n ↦ (p (φ n)).right) (fun n ↦ (p (φ n)).unit) (fun n ↦ (p (φ n)).pos)
      (tu.comp t) (tk.comp t) tw (tc.comp t) (fun n ↦ ha (φ n)) (fun n ↦ h.sorted (φ n))
      (h.many.comp t) (h.ranks φ hm tw) (drift_gap hU hK hUK) (t.eventually hc)
  obtain ⟨W,hW,φ,hm,tw⟩ := positive_subseq (fun n ↦ (p n).pos) hsmall hlarge
  have t := hm.tendsto_atTop
  choose Z hZ using h.fixed
  obtain ⟨B,ψ,hm',tb⟩ := contact_subseq (b := fun n ↦ (p (φ n)).b)
    (.of_forall fun n ↦ (p (φ n)).left) (.of_forall fun n ↦ (p (φ n)).right)
    (.of_forall fun n ↦ (p (φ n)).unit) tw hW (.of_forall fun n ↦ ha (φ n))
    (.of_forall fun n ↦ h.sorted (φ n)) (h.size.comp t) (fun j ↦ (hZ j).comp t)
    (tc.comp t) (t.eventually hc)
  have tt := (hm.comp hm').tendsto_atTop
  exact ⟨⟨W,U,K,B,hW,hU,hK,hUK⟩, φ ∘ ψ, hm.comp hm', tw.comp hm'.tendsto_atTop,
    tu.comp tt, tk.comp tt, tb⟩

theorem compact_competitors (h : RankPath N Y (fun n ↦ (p n).w))
    (hr : ∀ n, 0 ≤ r n) (tr : Tendsto r atTop (𝓝 0))
    (hc : ∀ᶠ n in atTop, Competes (N n) (Y n) (r n) (p n)) :
    ∃ q : Trial, ∃ φ : ℕ → ℕ, StrictMono φ ∧ Approaches (p ∘ φ) q := by
  have hb (n : ℕ) : (p n).u ∈ Icc (0:ℝ) 1 :=
    ⟨(p n).left, by linarith [(p n).right, (p n).unit]⟩
  obtain ⟨U,_,φ,hφ,tu⟩ := isCompact_Icc.tendsto_subseq hb
  have t := hφ.tendsto_atTop
  have tk : Tendsto (fun n ↦ (p (φ n)).k) atTop (𝓝 (1-U)) := by
    apply (tu.const_sub 1).congr
    intro n
    exact sub_eq_of_eq_add' (p (φ n)).unit.symm
  obtain ⟨q,ψ,hψ,H⟩ := direction (p := p ∘ φ) (h.subseq hφ) (fun n ↦ hr (φ n))
    (tr.comp t) tu tk (t.eventually hc)
  exact ⟨q,φ ∘ ψ,hφ.comp hψ,H⟩

end Asymptotics.GB2Edge
end
