module

public import Asymptotics.Basic.Argmax
import Mathlib.MeasureTheory.Constructions.BorelSpace.Metrizable
import Mathlib.Analysis.SpecificLimits.Basic

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory TopologicalSpace
namespace Asymptotics.SupportCompactSelector

noncomputable def pick {D : Type*} (G : ℕ → D → Prop) (d : D) : ℕ := by
  classical
  exact if h : ∃ i,G i d then Nat.find h else 0

theorem pick_spec {D : Type*} (G : ℕ → D → Prop) {d : D} (h : ∃ i,G i d) :
    G (pick G d) d := by
  classical
  rw [pick,dif_pos h]
  exact Nat.find_spec h

theorem pick_measurable {D : Type*} [MeasurableSpace D] (G : ℕ → D → Prop)
    (hG : ∀ i, MeasurableSet {d | G i d}) : Measurable (pick G) := by
  classical
  apply measurable_to_countable'
  intro i
  have he : pick G ⁻¹' {i} =
      ({d | G i d} \ (⋃ j : ℕ, ⋃ (_ : j < i), {d | G j d})) ∪
        (if i=0 then (⋃ j : ℕ,{d | G j d})ᶜ else ∅) := by
    ext d
    by_cases h : ∃ j,G j d
    · have hf : pick G d=i ↔ G i d ∧ ∀ j < i, ¬G j d := by
        rw [pick,dif_pos h]
        constructor
        · intro he
          subst i
          exact ⟨Nat.find_spec h,fun j hj ↦ Nat.find_min h hj⟩
        · rintro ⟨hi,hmin⟩
          exact le_antisymm (Nat.find_min' h hi) (le_of_not_gt fun hh ↦
            hmin _ hh (Nat.find_spec h))
      have hn : d∉(⋃ j : ℕ,{d | G j d})ᶜ := by simp; exact h
      simp only [mem_preimage,mem_singleton_iff,mem_union,Set.mem_sdiff,mem_setOf_eq,mem_iUnion]
      rw [hf]
      by_cases hi : i=0
      · simp [hi,hn]; exact fun hh ↦ (h.elim fun j hj ↦ hh j hj).elim
      · simp [hi]
    · have hn : ∀ j,¬G j d := not_exists.mp h
      by_cases hi : i=0
      · simp [pick,h,hi,hn]
      · simp [pick,h,hi,hn,Ne.symm hi]
  rw [he]
  exact ((hG i).diff (MeasurableSet.iUnion fun (j : ℕ) ↦ MeasurableSet.iUnion fun (_ : j < i) ↦ hG j)).union
    (by split_ifs <;> first | exact (MeasurableSet.iUnion hG).compl | exact MeasurableSet.empty)

variable {D E : Type*} [TopologicalSpace D] [MeasurableSpace D] [OpensMeasurableSpace D]
  [MetricSpace E] [CompleteSpace E] [SeparableSpace E] [MeasurableSpace E] [BorelSpace E]

/-- Existence of an argmax in a fixed closed ball is a measurable event
for a jointly continuous criterion on a compact set. -/
theorem intersects_argmax_measurable {K : Set E} (hK : IsCompact K)
    {L : D → E → ℝ} (hL : Continuous (fun x : D×E ↦ L x.1 x.2))
    (c : E) (r : ℝ) :
    MeasurableSet {d | ∃ z∈K∩Metric.closedBall c r, IsMaxOn (L d) K z} := by
  let C := K∩Metric.closedBall c r
  have hC : IsCompact C := hK.inter_right Metric.isClosed_closedBall
  by_cases hne : C.Nonempty
  · have hEq : {d | ∃ z∈C, IsMaxOn (L d) K z} =
        {d | sSup (L d '' C)=sSup (L d '' K)} := by
      ext d
      have hcont : Continuous (L d) := hL.comp (continuous_const.prodMk continuous_id)
      constructor
      · rintro ⟨z,hz,hm⟩
        have hmk : IsGreatest (L d '' K) (L d z) := ⟨mem_image_of_mem _ hz.1,by
          rintro _ ⟨x,hx,rfl⟩; exact hm hx⟩
        have hmc : IsGreatest (L d '' C) (L d z) := ⟨mem_image_of_mem _ hz,by
          rintro _ ⟨x,hx,rfl⟩; exact hm hx.1⟩
        exact hmc.csSup_eq.trans hmk.csSup_eq.symm
      · intro he
        obtain ⟨z,hz,hval⟩ := hC.exists_sSup_image_eq hne hcont.continuousOn
        refine ⟨z,hz,?_⟩
        intro x hx
        have hh : L d x≤sSup (L d '' K) := le_csSup
          ((hK.image hcont).bddAbove) (mem_image_of_mem _ hx)
        exact hh.trans_eq (he.symm.trans hval)
    change MeasurableSet {d | ∃ z∈C,IsMaxOn (L d) K z}
    rw [hEq]
    exact measurableSet_eq_fun (hC.continuous_sSup hL).measurable (hK.continuous_sSup hL).measurable
  · have hEq : {d : D | ∃ z∈C, IsMaxOn (L d) K z}=∅ := by
      ext d; exact ⟨fun ⟨z,hz,_⟩ ↦ (hne ⟨z,hz⟩).elim,False.elim⟩
    change MeasurableSet {d | ∃ z∈C,IsMaxOn (L d) K z}
    rw [hEq]
    exact MeasurableSet.empty


/-- A measurable exact maximizing selection for an arbitrary compact
subset of a complete separable metric parameter space. This extends
the existing scalar selector to joint endpoint/nuisance windows. -/
theorem exists_measurable_argmax {K : Set E} (hK : IsCompact K) (hne : K.Nonempty)
    {L : D → E → ℝ} (hL : Continuous (fun x : D×E ↦ L x.1 x.2)) :
    ∃ a : D → E, Measurable a ∧ ∀ d, a d∈K ∧ IsMaxOn (L d) K (a d) := by
  classical
  let : Nonempty E := ⟨hne.some⟩
  let c := denseSeq E
  have hc := Metric.denseRange_iff.mp (denseRange_denseSeq E)
  let r (n : ℕ) : ℝ := 1/2^n
  have hr (n : ℕ) : 0<r n := by dsimp [r]; positivity
  let Good (n j : ℕ) (d : D) := ∃ z∈K∩Metric.closedBall (c j) (r n), IsMaxOn (L d) K z
  have hm (n j : ℕ) : MeasurableSet {d | Good n j d} :=
    intersects_argmax_measurable hK hL _ _
  let idx : ℕ → D → ℕ := fun n ↦ Nat.rec (pick (Good 0))
    (fun k prev ↦ pick (fun j d ↦ Good (k+1) j d ∧ dist (c (prev d)) (c j)≤r k+r (k+1))) n
  have hidx0 : idx 0=pick (Good 0) := rfl
  have hidxs (n : ℕ) : idx (n+1)=pick (fun j d ↦ Good (n+1) j d ∧
      dist (c (idx n d)) (c j)≤r n+r (n+1)) := rfl
  have hidxm (n : ℕ) : Measurable (idx n) := by
    induction n with
    | zero => rw [hidx0]; exact pick_measurable _ (hm 0)
    | succ n ih =>
      rw [hidxs]
      apply pick_measurable
      intro j
      exact (hm (n+1) j).inter (measurableSet_le
        ((measurable_of_countable c).comp ih |>.dist measurable_const) measurable_const)
  have hinit (d : D) : Good 0 (idx 0 d) d := by
    obtain ⟨z,hz,hzmax⟩ := hK.exists_isMaxOn hne
      (hL.comp (continuous_const.prodMk continuous_id)).continuousOn
    obtain ⟨j,hj⟩ := hc z (r 0) (hr 0)
    rw [hidx0]
    exact pick_spec _ ⟨j,z,⟨hz,Metric.mem_closedBall.mpr hj.le⟩,hzmax⟩
  have hnext (d : D) (n : ℕ) (h : Good n (idx n d) d) :
      Good (n+1) (idx (n+1) d) d ∧
        dist (c (idx n d)) (c (idx (n+1) d))≤r n+r (n+1) := by
    obtain ⟨z,hz,hmax⟩ := h
    obtain ⟨j,hj⟩ := hc z (r (n+1)) (hr (n+1))
    rw [hidxs]
    refine pick_spec (fun j d ↦ Good (n+1) j d ∧ dist (c (idx n d)) (c j)≤r n+r (n+1)) ?_
    refine ⟨j,⟨z,⟨hz.1,Metric.mem_closedBall.mpr hj.le⟩,hmax⟩,?_⟩
    exact (dist_triangle _ z _).trans (add_le_add
      (by rw [dist_comm]; exact Metric.mem_closedBall.mp hz.2) hj.le)
  have hgood (d : D) (n : ℕ) : Good n (idx n d) d := by
    induction n with
    | zero => exact hinit d
    | succ n ih => exact (hnext d n ih).1
  let x (n : ℕ) (d : D) := c (idx n d)
  have hxm (n : ℕ) : Measurable (x n) := (measurable_of_countable c).comp (hidxm n)
  have hxC (d : D) : CauchySeq (fun n ↦ x n d) := by
    apply cauchySeq_of_le_geometric_two (C:=3)
    intro n
    have h := (hnext d n (hgood d n)).2
    have he : r n+r (n+1)=3/2/2^n := by dsimp [r]; rw [pow_succ]; ring
    rwa [he] at h
  choose a ha using fun d ↦ cauchySeq_tendsto_of_complete (hxC d)
  have ham : Measurable a := by
    apply measurable_of_tendsto_metrizable' atTop hxm
    exact tendsto_pi_nhds.mpr ha
  refine ⟨a,ham,?_⟩
  intro d
  choose z hz hmax using fun n ↦ hgood d n
  have hzt : Tendsto z atTop (𝓝 (a d)) := by
    rw [tendsto_iff_dist_tendsto_zero]
    have hx := tendsto_iff_dist_tendsto_zero.mp (ha d)
    have hrr : Tendsto r atTop (𝓝 0) := by
      have h2 := tendsto_pow_atTop_nhds_zero_of_lt_one (by norm_num : (0:ℝ)≤1/2) (by norm_num : (1/2:ℝ)<1)
      simpa [r,div_pow] using h2
    have hh := hrr.add hx
    rw [zero_add] at hh
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hh (fun _ ↦ dist_nonneg) ?_
    intro n
    exact (dist_triangle (z n) (x n d) (a d)).trans (add_le_add_left
      (Metric.mem_closedBall.mp (hz n).2) _)
  have hclosed : IsClosed {v∈K | IsMaxOn (L d) K v} := by
    have he : {v∈K | IsMaxOn (L d) K v}=K∩⋂ y : K,{v | L d y≤L d v} := by
      ext v
      simp only [mem_setOf_eq,mem_inter_iff,mem_iInter,isMaxOn_iff]
      exact and_congr_right fun _ ↦ ⟨fun h y ↦ h y y.prop,fun h y hy ↦ h ⟨y,hy⟩⟩
    rw [he]
    exact hK.isClosed.inter (isClosed_iInter fun y ↦
      isClosed_le continuous_const (hL.comp (continuous_const.prodMk continuous_id)))
  exact hclosed.mem_of_tendsto hzt (Eventually.of_forall fun n ↦ ⟨(hz n).1,hmax n⟩)

end Asymptotics.SupportCompactSelector
