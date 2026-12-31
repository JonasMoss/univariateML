module

public import Asymptotics.Families.FKMLContactFastGainFit
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Localization for FKML contact gains

A tight joint input can be restricted to a compact ball. On every finer
filter where the input converges, the scaled coordinates are then bounded
and the uniform gain comparisons apply.

## Deviations
One contact and a critical or fractional opposite shape. The scale and
reference-shape limits below are deterministic implications of convergence
of the scaled shifts and shape increments.
-/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.Face
namespace Asymptotics.FKMLContact

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

theorem localize {E : Type*} [NormedAddCommGroup E] [ProperSpace E]
    {u : ℕ → Ω → E} (ht : BoundedInProbability P u) {Q : ℕ × Ω → Prop}
    (h : ∀ L : Filter (ℕ × Ω), L ≤ highProbability P → ∀ x : E,
      Tendsto (fun i ↦ u i.1 i.2) L (𝓝 x) → ∀ᶠ i in L, Q i) :
    ∀ᶠ i in highProbability P, Q i := by
  apply highProbability_of_bounded ht
  intro R _
  by_contra hbad
  have hf : ∃ᶠ i in highProbability P, ‖u i.1 i.2‖ ≤ R ∧ ¬Q i := by
    intro hc
    apply hbad
    filter_upwards [hc] with i hi hu
    exact Classical.byContradiction fun hn ↦ hi ⟨hu,hn⟩
  let A := {i : ℕ × Ω | ‖u i.1 i.2‖ ≤ R ∧ ¬Q i}
  let F := highProbability P ⊓ 𝓟 A
  have : F.NeBot := frequently_iff_neBot.mp hf
  let U := Ultrafilter.of F
  have hU : (U : Filter (ℕ × Ω)) ≤ F := Ultrafilter.of_le _
  have ha : ∀ᶠ i in (U : Filter (ℕ × Ω)), i ∈ A :=
    (hU.trans inf_le_right) (mem_principal_self A)
  let g := fun i : ℕ × Ω ↦ u i.1 i.2
  have hb : ∀ᶠ i in (U : Filter (ℕ × Ω)), g i ∈ Metric.closedBall (0:E) R := by
    filter_upwards [ha] with i hi
    simpa only [Metric.mem_closedBall,dist_zero_right] using hi.1
  obtain ⟨x,_,hx⟩ := (isCompact_closedBall (0:E) R).ultrafilter_le_nhds' (U.map g) hb
  obtain ⟨i,hi,hq⟩ := (ha.and (h _ (hU.trans inf_le_left) x hx)).exists
  exact hi.2 hq

theorem eventually_bounded {ι E : Type*} [NormedAddCommGroup E] {L : Filter ι}
    {f : ι → E} {x : E} (h : Tendsto f L (𝓝 x)) :
    ∃ B > (0 : ℝ), ∀ᶠ i in L, ‖f i‖ ≤ B :=
  ⟨‖x‖+1,by positivity,h.norm.eventually (ge_mem_nhds (lt_add_one _))⟩

section
variable {ι : Type*} {L : Filter ι} {r a b e H σ : ι → ℝ} {A B t : ℝ}

theorem unscale (hr : Tendsto r L atTop) (ha : Tendsto (fun i ↦ r i * (a i - t)) L (𝓝 A)) :
    Tendsto a L (𝓝 t) := by
  have h := (ha.div_atTop hr).add_const t
  rw [zero_add] at h
  refine h.congr' ?_
  filter_upwards [hr.eventually (eventually_gt_atTop 0)] with i hi
  rw [mul_div_cancel_left₀ _ hi.ne',sub_add_cancel]

theorem scale_limit_of_shapes (ht : 0 < t) (hr : Tendsto r L atTop)
    (ha : Tendsto (fun i ↦ r i * (a i - 1)) L (𝓝 A))
    (hb : Tendsto (fun i ↦ r i * (b i - t)) L (𝓝 B))
    (he : Tendsto (fun i ↦ r i * e i) L (𝓝 0)) (hh : Tendsto (fun i ↦ r i * H i) L (𝓝 0))
    (hs : ∀ᶠ i in L, σ i = fullScale t (e i) (H i) (a i) (b i)) :
    Tendsto (fun i ↦ r i * (σ i-1)) L (𝓝 ((A+B/(t*t))/(1+1/t))) := by
  have hA := unscale hr ha
  have hB := unscale hr hb
  have hn := (((hh.div_const t).sub he).add (ha.div hA one_ne_zero)).add
    (hb.div (hB.const_mul t) (by positivity))
  have h₁ := tendsto_const_nhds (x:=(1:ℝ)) (f:=L)
  have hd := (h₁.div hA one_ne_zero).add (h₁.div hB ht.ne')
  have h := hn.div hd (by positivity)
  simp only [zero_div,sub_zero,div_one,zero_add] at h
  refine h.congr' ?_
  filter_upwards [hs,hA.eventually (lt_mem_nhds one_pos),hB.eventually (lt_mem_nhds ht)]
    with i hi hai hbi
  simp only [Pi.div_apply,hi,fullScale]
  have hx : 0 < 1/a i+1/b i := by positivity
  field_simp
  ring

theorem reference_limit_of_shapes (ht : 0 < t) (hr : Tendsto r L atTop)
    (ha : Tendsto (fun i ↦ r i * (a i - 1)) L (𝓝 A))
    (hb : Tendsto (fun i ↦ r i * (b i - t)) L (𝓝 B))
    (he : Tendsto (fun i ↦ r i * e i) L (𝓝 0)) (hh : Tendsto (fun i ↦ r i * H i) L (𝓝 0))
    (hs : ∀ᶠ i in L, σ i = fullScale t (e i) (H i) (a i) (b i)) :
    Tendsto (fun i ↦ r i * (refShape t (a i) (σ i)-t)) L (𝓝 B) := by
  have hA := unscale hr ha
  have hB := unscale hr hb
  have hS := unscale hr (scale_limit_of_shapes ht hr ha hb he hh hs)
  have hd := (tendsto_const_nhds (x:=(1:ℝ))).sub
    (((hS.div hA one_ne_zero).sub_const 1).const_mul t)
  simp only [div_one,sub_self,mul_zero,sub_zero] at hd
  have h := hb.add ((hB.mul (hh.sub (he.const_mul t))).div hd one_ne_zero)
  simp only [mul_zero,sub_zero,div_one,add_zero] at h
  refine h.congr' ?_
  filter_upwards [hs,hA.eventually (lt_mem_nhds one_pos),hB.eventually (lt_mem_nhds ht),
    hd.eventually (lt_mem_nhds one_pos)] with i hi hai hbi hdi
  let D := 1-t*(σ i/a i - 1)
  have hD : 0 < D := hdi
  have hmul : σ i*(1/a i+1/b i) = 1+(1+H i)/t-e i := by
    rw [hi,fullScale,div_mul_cancel₀ _ (by positivity)]
  have hid : t*σ i = b i*(D+H i-t*e i) := by
    unfold D
    field_simp at hmul ⊢
    linarith only [hmul]
  have hb' : refShape t (a i) (σ i) = t*σ i/D := by simp [D,refShape,farShape]
  rw [hb',hid]
  change r i * (b i - t)+b i*(r i * H i-t*(r i * e i))/D =
    r i * (b i*(D+H i-t*e i)/D-t)
  field_simp
  ring

end
end Asymptotics.FKMLContact
