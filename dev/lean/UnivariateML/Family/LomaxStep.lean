module

public import UnivariateML.Family.LomaxMap
import UnivariateML.Family.LomaxScaleEval
import UnivariateML.Family.LomaxGeometry
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Adding one freely adjustable Lomax peak

The implicit function supplies a solution on a neighborhood of parameter
and target zero. Take a point on the integer sequence in this neighborhood.
Keeping that integer fixed gives the next chart, including the lower witness
rates needed to identify all global maximizers.
-/

@[expose] public section

namespace UnivariateML.LomaxScale

open Lomax LomaxTwoPoint LomaxExpand Filter Topology

noncomputable section

variable {n k : ℕ}

private abbrev Input (k : ℕ) := Params × Target (k + 1)

private def Chart.level (a : Chart n k) (z : Input k) : ℝ := tiny z.1 (a.height z.2)

private def Chart.width (a : Chart n k) (z : Input k) : ℝ :=
  w z.1 (a.height z.2) (tilt z.2)

private structure Ready (a : Chart n k) (M : ℝ) (z : Input k) : Prop where
  pos : ∀ i, 0 < a.x (rest z.2) i
  card : (Finset.univ.image (a.x (rest z.2))).card = k + 1
  bpos : 0 < tilt z.2
  cpos : z.1.1 < c z.1 (a.height z.2)
  small : ∀ i, a.level z < a.x (rest z.2) i
  large : a.width z * M < 1
  bound : ∀ i, a.r (rest z.2) i < M
  sep : ∀ i, a.v i < a.r (rest z.2) i
  ord : ∀ i j, i < j → a.r (rest z.2) j < a.v i
  low : (old z.1 (a.x (rest z.2)) (a.height z.2) M).1 < 0
  lows : ∀ i, (old z.1 (a.x (rest z.2)) (a.height z.2) (a.v i)).1 < 0
  xs : ContDiffAt ℝ 1 (fun u : Input k ↦ a.x (rest u.2)) z
  rs : ContDiffAt ℝ 1 (fun u : Input k ↦ a.r (rest u.2)) z
  ls : ContDiffAt ℝ 1 a.level z
  ws : ContDiffAt ℝ 1 a.width z

private theorem Chart.ready (a : Chart n k) :
    ∃ M > 0, ∀ᶠ z in 𝓝 (0 : Input k), Ready a M z := by
  obtain ⟨M, hM, he⟩ := a.geometry (a.height 0)
  refine ⟨M, hM, ?_⟩
  have hp : ContDiffAt ℝ 1 (@Prod.fst Params (Target (k + 1))) 0 := contDiffAt_fst
  have hr : ContDiffAt ℝ 1 (fun z : Input k ↦ rest z.2) 0 :=
    (rest_smooth (k := k)).comp (0 : Input k) contDiffAt_snd
  have hh : ContDiffAt ℝ 1 (fun z : Input k ↦ a.height z.2) 0 :=
    a.height_smooth.comp (0 : Input k) contDiffAt_snd
  have hb : ContDiffAt ℝ 1 (fun z : Input k ↦ tilt z.2) 0 :=
    (tilt_smooth (k := k)).comp (0 : Input k) contDiffAt_snd
  have hl : ContDiffAt ℝ 1 a.level 0 := tiny_smooth hp hh rfl
  have hc : ContDiffAt ℝ 1 (fun z : Input k ↦ c z.1 (a.height z.2)) 0 :=
    (contDiffAt_const.add hp.snd.snd).add (hp.snd.fst.mul hh)
  have hw : ContDiffAt ℝ 1 a.width 0 :=
    ((hl.mul hp.snd.fst).mul hb).div hc (by simp [c])
  have hx : ContDiffAt ℝ 1 (fun z : Input k ↦ a.x (rest z.2)) 0 :=
    ContDiffAt.comp 0 (by simpa using a.xs) hr
  have hd : ContDiffAt ℝ 1 (fun z : Input k ↦ a.r (rest z.2)) 0 :=
    ContDiffAt.comp 0 (by simpa using a.rs) hr
  have ht : Tendsto (fun z : Input k ↦ (z.1, rest z.2, a.height z.2, tilt z.2)) (𝓝 0)
      (𝓝 (0, 0, a.height 0, 1)) := by
    simpa using (hp.prodMk (hr.prodMk (hh.prodMk hb))).continuousAt.tendsto
  have hrest : Tendsto (fun z : Input k ↦ rest z.2) (𝓝 0) (𝓝 0) := by
    simpa using hr.continuousAt.tendsto
  filter_upwards [ht.eventually he, hrest.eventually a.valid, hx.eventually (by simp),
    hd.eventually (by simp), hl.eventually (by simp), hw.eventually (by simp)]
    with z hz hv hxs hrs hls hws
  obtain ⟨hb', hc', hs, hw', hm, hv', ho, hlow, hlows⟩ := hz
  exact ⟨hv.1, hv.2.1, hb', hc', hs, hw', hm, hv', ho, hlow, hlows, hxs, hrs, hls, hws⟩

private theorem grow_smooth {E : Type} [NormedAddCommGroup E] [NormedSpace ℝ E]
    {x : E → Fin n → ℝ} {t : E → ℝ} {y : E} (N : ℕ)
    (hx : ContDiffAt ℝ 1 x y) (ht : ContDiffAt ℝ 1 t y) :
    ContDiffAt ℝ 1 (fun z ↦ grow N (x z) (t z)) y := by
  apply contDiffAt_pi.mpr
  intro i
  simp only [grow]
  split_ifs
  · exact ht
  exact contDiffAt_pi.mp hx _

private theorem Chart.assemble (a : Chart n k) {N : ℕ} (hN : 0 < N)
    {M : ℝ} (hM : 0 < M) (f : Target (k + 1) → Target (k + 1))
    (hf : ContDiffAt ℝ 1 f 0)
    (hg : ∀ᶠ y in 𝓝 0, Ready a M (path N, f y) ∧ a.system (path N, f y) = y) :
    Nonempty (Chart ((N + 1) * n) (k + 1)) := by
  let z (y : Target (k + 1)) : Input k := (path N, f y)
  let X (y : Target (k + 1)) := grow N (a.x (rest (f y))) (a.level (z y))
  let R (y : Target (k + 1)) : Fin (k + 1) → ℝ :=
    Fin.cons (a.width (z y))⁻¹ (a.r (rest (f y)))
  let V : Fin (k + 1) → ℝ := Fin.cons M a.v
  have h : Ready a M (z 0) := hg.self_of_nhds.1
  have hz : ContDiffAt ℝ 1 z 0 := contDiffAt_const.prodMk hf
  have hw : 0 < a.width (z 0) := w_pos hN h.bpos h.cpos
  refine ⟨⟨Nat.mul_pos (Nat.succ_pos _) a.hn, X, R, V, ?_, ?_, ?_, ?_, ?_, ?_⟩⟩
  · exact grow_smooth N (h.xs.comp 0 hz) (h.ls.comp 0 hz)
  · apply contDiffAt_pi.mpr
    intro i
    cases i using Fin.cases with
    | zero =>
      simp only [R, Fin.cons_zero]
      exact (h.ws.comp 0 hz).inv hw.ne'
    | succ i =>
      simp only [R, Fin.cons_succ]
      exact contDiffAt_pi.mp (h.rs.comp 0 hz) i
  · filter_upwards [hg] with y hy
    obtain ⟨hy, he⟩ := hy
    refine ⟨grow_pos hy.pos (tiny_pos hN hy.cpos), ?_, ?_⟩
    · exact (grow_card a.hn hN hy.small).trans (congrArg Nat.succ hy.card)
    intro i
    have hi := congrFun he i
    cases i using Fin.cases with
    | zero =>
      simp only [system, Fin.cons_zero] at hi
      rw [fresh_eq a.hn hN hy.pos _ _ hy.bpos hy.cpos] at hi
      simpa only [X, R, Fin.cons_zero, width, level, z] using hi
    | succ i =>
      simp only [system, Fin.cons_succ] at hi
      rw [old_eq a.hn] at hi
      simpa only [X, R, Fin.cons_succ, level, z] using hi
  · intro i
    cases i using Fin.cases with
    | zero =>
      simp only [V, R, Fin.cons_zero]
      refine ⟨hM, ?_⟩
      rw [← one_div, lt_div_iff₀ hw, mul_comm]
      exact h.large
    | succ i =>
      simp only [V, R, Fin.cons_succ]
      exact ⟨(a.sep i).1, h.sep i⟩
  · intro i j hij
    cases j using Fin.cases with
    | zero => exact (Fin.not_lt_zero i hij).elim
    | succ j =>
      cases i using Fin.cases with
      | zero => simpa only [V, R, Fin.cons_zero, Fin.cons_succ] using h.bound j
      | succ i =>
        simp only [V, R, Fin.cons_succ]
        exact h.ord i j (Fin.succ_lt_succ_iff.mp hij)
  · intro i
    have hval : (old (path N) (a.x (rest (f 0))) (a.height (f 0)) (V i)).1 < 0 := by
      cases i using Fin.cases with
      | zero => simpa only [V, Fin.cons_zero] using h.low
      | succ i => simpa only [V, Fin.cons_succ] using h.lows i
    rw [old_eq a.hn] at hval
    exact hval

/-- Enlarge an ordinary sample by one level, preserving the freedom to
specify all the height gaps and scores in a neighborhood of zero. -/
theorem Chart.step (a : Chart n k) :
    ∃ N : ℕ, 0 < N ∧ Nonempty (Chart ((N + 1) * n) (k + 1)) := by
  obtain ⟨g, hg0, hgs, he⟩ := a.solve
  obtain ⟨M, hM, hr⟩ := a.ready
  have ht : Tendsto (fun z : Input k ↦ (z.1, g z)) (𝓝 0) (𝓝 0) := by
    have h : Tendsto g (𝓝 (0 : Input k)) (𝓝 0) := hg0 ▸ hgs.continuousAt.tendsto
    exact continuousAt_fst.tendsto.prodMk_nhds h
  have hboth := ((ht.eventually hr).and he).and (hgs.eventually (by simp))
  rw [show (0 : Input k) = (0, 0) from rfl, nhds_prod_eq] at hboth
  obtain ⟨N, hN, h⟩ := ((eventually_gt_atTop 0).and
    (path_tendsto.eventually hboth.curry)).exists
  refine ⟨N, hN, a.assemble hN hM (fun y ↦ g (path N, y)) ?_ ?_⟩
  · exact h.self_of_nhds.2.comp 0 (contDiffAt_const.prodMk contDiffAt_id)
  exact h.mono fun _ hy ↦ hy.1

/-- The one-level sample has no finite candidates. -/
private def base : Chart 1 0 where
  hn := Nat.zero_lt_one
  x := fun _ _ ↦ 1
  r := fun _ ↦ 0
  v := 0
  xs := contDiffAt_const
  rs := contDiffAt_const
  valid := Eventually.of_forall fun _ ↦
    ⟨fun _ ↦ one_pos, by simp, fun i ↦ Fin.elim0 i⟩
  sep := fun i ↦ Fin.elim0 i
  ord := fun i ↦ Fin.elim0 i
  low := fun i ↦ Fin.elim0 i

/-- Any number of finite candidate peaks can be tuned simultaneously. -/
theorem charts (k : ℕ) : ∃ n : ℕ, Nonempty (Chart n k) := by
  induction k with
  | zero => exact ⟨1, ⟨base⟩⟩
  | succ k ih =>
    obtain ⟨n, ⟨a⟩⟩ := ih
    obtain ⟨N, _, h⟩ := a.step
    exact ⟨(N + 1) * n, h⟩

end

end UnivariateML.LomaxScale
