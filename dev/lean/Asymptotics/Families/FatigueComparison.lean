module

public import Asymptotics.Families.FatigueExteriorPath
public import Asymptotics.Families.FatigueExteriorSample

set_option linter.style.header false

/-!
# A single comparison for all proper Birnbaum–Saunders slices

## Deviations

The compact separation input is required only away from the truth
and is discharged for the physical model in FatigueGlobal. A trial
must have at least one coordinate equal to the true value.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory

namespace Asymptotics.FatigueExterior

noncomputable section
local notation "W" => EuclideanSpace ℝ (Fin 3)

def planes (t A B : ℝ) : Set W :=
  {z | 0 < z 1 ∧ 0 < z 2 ∧ (z 0 = t ∨ z 1 = A ∨ z 2 = B)}

def criterion (t y : ℝ) (z : W) : EReal :=
  if 0 < t+exp y-z 0 then
    (UnivariateML.Fatigue.logDensity (z 1) (z 2) (t+exp y-z 0) : EReal) else ⊥

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {ν : Measure ℝ}

theorem total_eq (s : IIDSample P ν) {t : ℝ} {z : W} {n : ℕ} {ω : Ω}
    {x : ℕ → ℝ} (hx : ∀ i, t + exp (s.obs i ω) - z 0 = x i)
    (hp : ∀ i ∈ Finset.range n, 0 < x i) :
    extendedTotal s (criterion t) n ω z = (total x n (z 1) (z 2) : EReal) := by
  unfold total extendedTotal
  rw [show ((∑ i ∈ Finset.range n, UnivariateML.Fatigue.logDensity (z 1) (z 2) (x i) :
    ℝ) : EReal) = _ from map_sum Real.toERealAddHom
      (fun i ↦ UnivariateML.Fatigue.logDensity (z 1) (z 2) (x i)) (Finset.range n)]
  refine Finset.sum_congr rfl fun i hi ↦ ?_
  rw [criterion,hx,ite_eq_left (hp i hi)]; rfl

theorem total_fixed (s : IIDSample P ν) (t a b : ℝ) (n : ℕ) (ω : Ω) :
    extendedTotal s (criterion t) n ω (point t a b) =
      (total (fun i ↦ exp (s.obs i ω)) n a b : EReal) :=
  total_eq s (z:=point t a b) (fun _ ↦ add_sub_cancel_left _ _) (fun _ _ ↦ exp_pos _)

theorem feasible (s : IIDSample P ν) {t : ℝ} {z : W} {n : ℕ} {ω : Ω}
    {u e : ℝ} (hf : (u : EReal) ≤ extendedTotal s (criterion t) n ω z + (e : EReal)) :
    ∀ i ∈ Finset.range n, 0 < t+exp (s.obs i ω)-z 0 := by
  intro i hi
  by_contra h
  rw [extendedTotal, ← Finset.add_sum_erase _ _ hi,
    show criterion t (s.obs i ω) z = ⊥ from ite_eq_right h, EReal.bot_add,EReal.bot_add] at hf
  exact (EReal.bot_lt_coe u).not_ge hf

/-- Simultaneously exclude every distant point of the three planes.
The margin and the probability events do not depend on the slice. -/
theorem comparison [IsProbabilityMeasure P] [IsProbabilityMeasure ν]
    (s : IIDSample P ν) (hν : volume ≪ ν) (t : ℝ) {A B r : ℝ}
    (hA : 0 < A) (hB : 0 < B) (hr : 0 < r)
    (hb : ∀ z ∈ Metric.closedBall (point t A B) r, 0 < z 1 ∧ 0 < z 2)
    (hm : Measurable (fun y ↦ UnivariateML.Fatigue.logDensity A B (exp y)))
    (hi : Integrable (fun y ↦ UnivariateML.Fatigue.logDensity A B (exp y)) ν)
    (hc : ∀ K : Set W, IsCompact K → point t A B ∈ K →
      (∀ z ∈ K, 0 < z 1 ∧ 0 < z 2) →
      ∃ δ : ℝ, 0 < δ ∧ ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
        ∀ n ω, ω ∈ G n → ∀ z ∈ K, r ≤ dist z (point t A B) →
          extendedTotal s (criterion t) n ω z + (((n:ℝ)*δ : ℝ):EReal) <
            extendedTotal s (criterion t) n ω (point t A B)) :
    ∃ δ : ℝ, 0 < δ ∧ ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω, ω ∈ G n → ∀ z ∈ planes t A B, r ≤ dist z (point t A B) →
        extendedTotal s (criterion t) n ω z + (((n:ℝ)*δ : ℝ):EReal) <
          extendedTotal s (criterion t) n ω (point t A B) := by
  obtain ⟨h,ρ,l,hh,hρ,H,hH,hgood⟩ := sample_event s hν hB hm hi
  obtain ⟨d,R,C,hd,hbounds⟩ := sample_bounds (A:=A) hh hB hρ l
  obtain ⟨M,hM,hMD,hcover⟩ := rectangles hA hB hd t h R C
  let K := Metric.closedBall (point t A B) r ∪ M
  obtain ⟨δ,hδ,G,hG,hgap⟩ := hc K ((isCompact_closedBall _ _).union hM)
    (Or.inl (Metric.mem_closedBall_self hr.le)) (fun z hz ↦ hz.elim (hb z) (hMD z))
  let ε := min δ 1
  have hε := lt_min hδ one_pos
  refine ⟨ε,hε,fun n ↦ G n ∩ H n,?_,?_⟩
  · have hh' := hG.add hH
    rw [zero_add] at hh'
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hh'
      (Eventually.of_forall fun _ ↦ bot_le)
    exact Eventually.of_forall fun n ↦ by rw [compl_inter]; exact measure_union_le _ _
  rintro n ω ⟨hw,hw'⟩ z ⟨ha,hb',hold⟩ hdist
  obtain ⟨hn,hmin,hlo,hhi,htruth⟩ := hgood n ω hw'
  have hn0 : 0 ≤ (n:ℝ) := Nat.cast_nonneg n
  have hg (q) (hq : q ∈ K) (hq' : r ≤ dist q (point t A B)) :
      extendedTotal s (criterion t) n ω q + (((n:ℝ)*ε : ℝ):EReal) <
        extendedTotal s (criterion t) n ω (point t A B) :=
    lt_of_le_of_lt (add_le_add le_rfl (EReal.coe_le_coe_iff.mpr
      (mul_le_mul_of_nonneg_left (min_le_left δ 1) hn0))) (hgap n ω hw q hq hq')
  apply lt_of_not_ge
  intro hfit
  rw [total_fixed] at hfit
  rcases hold with ht|hab
  · have hz : z = point t (z 1) (z 2) := by rw [← ht,point_eta]
    rw [hz,total_fixed,← EReal.coe_add,EReal.coe_le_coe_iff] at hfit
    obtain ⟨c,b',heq,hf⟩ := sphere hA hB ha hb' hr
      (by rwa [← hz]) (fun i ↦ exp_pos (s.obs i ω)) (mul_nonneg hn0 hε.le) hfit
    have hg' := hg _ (Or.inl (Metric.mem_closedBall.mpr heq.le)) heq.ge
    rw [total_fixed,total_fixed,← EReal.coe_add,EReal.coe_lt_coe_iff] at hg'
    exact hg'.not_ge hf
  · have hpos := feasible s hfit
    let x (i : ℕ) := exp (s.obs i ω)
    let w := t+h-z 0
    have heq (i) : t+exp (s.obs i ω)-z 0 = x i-h+w := by unfold x w; ring
    have hp (i) (hi : i ∈ Finset.range n) : 0 < x i-h+w := (heq i) ▸ hpos i hi
    have hc' := hfit
    rw [total_eq s heq hp,← EReal.coe_add,EReal.coe_le_coe_iff] at hc'
    have hl : (n:ℝ)*l ≤ total (fun i ↦ x i-h+w) n (z 1) (z 2) := by
      change (n:ℝ)*(l+1) ≤ total x n A B at htruth
      change total x n A B ≤ _ at hc'
      linarith only [htruth,hc',mul_le_of_le_one_right hn0 (min_le_right δ (1:ℝ))]
    obtain ⟨hu,hw0⟩ := hbounds n x _ _ w hn ha hb' hab hmin hlo hhi hp hl
    have hg' := hg z (Or.inr (hcover z ha hb' hab hu hw0)) hdist
    rw [total_fixed] at hg'
    exact hg'.not_ge hfit

end
end Asymptotics.FatigueExterior
end
