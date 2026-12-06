module

public import Asymptotics.Families.NIGContinuousTrace
import Mathlib.Topology.Instances.EReal.Lemmas
import Mathlib.Topology.Sequences

set_option linter.style.header false

@[expose] public section

open Set Filter Topology MeasureTheory
open scoped ENNReal
open UnivariateML.NIG2Escape

namespace Asymptotics.NIGDistinctEscape

abbrev TraceSpace := (EReal × EReal × EReal × EReal) × (ℚ → EReal)

def parameterTrace (p : Param) : EReal × EReal × EReal × EReal :=
  (p.1,p.2.1,p.2.2.1,p.2.2.2)

noncomputable def traceEmbed (p : Param) : TraceSpace :=
  (parameterTrace p,fun r ↦ observationDensity p r)

theorem parameterTrace_continuous : Continuous parameterTrace := by
  unfold parameterTrace
  exact (continuous_coe_real_ereal.comp continuous_fst).prodMk ((continuous_coe_real_ereal.comp (continuous_fst.comp continuous_snd)).prodMk ((continuous_coe_real_ereal.comp (continuous_fst.comp (continuous_snd.comp continuous_snd))).prodMk (continuous_coe_real_ereal.comp (continuous_snd.comp (continuous_snd.comp continuous_snd)))))

theorem trace_escape {u : ℕ → Param} {z : TraceSpace}
    (hz : ¬ ∃ p ∈ feasible, parameterTrace p=z.1)
    (hu : Tendsto (traceEmbed ∘ u) atTop (𝓝 z)) : escaping u := by
  rintro ⟨p,hp,φ,hφ,hlim⟩
  apply hz
  refine ⟨p,hp,?_⟩
  exact tendsto_nhds_unique (parameterTrace_continuous.continuousAt.tendsto.comp hlim)
    (continuous_fst.continuousAt.tendsto.comp (hu.comp hφ.tendsto_atTop))

/-- A bad neighborhood condition yields a sequence of bad feasible fits. -/
theorem bad_trace_sequence {z : TraceSpace} {B : Set Param}
    (h : ∀ U : Set TraceSpace, IsOpen U → z∈U → ∃ p∈B, traceEmbed p∈U) :
    ∃ u : ℕ→Param, (∀ n,u n∈B) ∧ Tendsto (traceEmbed ∘ u) atTop (𝓝 z) := by
  have hz : z∈closure (traceEmbed '' B) := by
    apply mem_closure_iff.mpr
    intro U hU hz
    obtain ⟨p,hp,hpu⟩ := h U hU hz
    exact ⟨traceEmbed p, hpu,⟨p,hp,rfl⟩⟩
  obtain ⟨v,hv,hl⟩ := mem_closure_iff_seq_limit.mp hz
  choose u hu he using hv
  exact ⟨u,hu,by simpa only [Function.comp_def,he] using hl⟩

theorem boundary_block_upper {z : TraceSpace}
    (hz : ¬ ∃ p ∈ feasible, parameterTrace p=z.1)
    {f : ℝ→ℝ} (hf : Continuous f) (hn : ∀ y,0≤f y)
    (hr : ∀ r : ℚ, z.2 r=(f r : EReal)) (x : Fin 4→ℝ)
    (hx : Function.Injective x) {ε : ℝ} (he : 0<ε) :
    ∃ U : Set TraceSpace, IsOpen U ∧ z∈U ∧
      ∀ p∈feasible, traceEmbed p∈U → joint x p≤(∏ i,f (x i))+ε := by
  by_contra! h
  obtain ⟨u,hu,hl⟩ := bad_trace_sequence (B:={p | p∈feasible ∧ (∏ i,f (x i))+ε<joint x p})
    (z:=z) (fun U hU hzU ↦ by
      obtain ⟨p,hp,hpu,hbad⟩ := h U hU hzU
      exact ⟨p,⟨hp,hbad⟩,hpu⟩)
  have hRat (r : ℚ) : Tendsto (fun n ↦ observationDensity (u n) r) atTop (𝓝 (f r)) := by
    apply EReal.tendsto_coe.mp
    rw [← hr r]
    exact ((continuous_apply r).comp continuous_snd).continuousAt.tendsto.comp hl
  have H := common_trace_block_upper (Eventually.of_forall fun n ↦ (hu n).1)
    (trace_escape hz hl) hf hn hRat x hx ε he
  obtain ⟨n,hn'⟩ := (H.and (Eventually.of_forall fun n ↦ (hu n).2)).exists
  exact (not_lt_of_ge hn'.1) hn'.2

/-- A boundary point either kills every distinct block locally, or has a
common continuous subprobability density controlling every such block. -/
theorem boundary_dichotomy {z : TraceSpace}
    (hz : ¬ ∃ p ∈ feasible, parameterTrace p=z.1) :
    (∀ (x : Fin 4→ℝ), Function.Injective x → ∀ ε>0,
      ∃ U : Set TraceSpace, IsOpen U ∧ z∈U ∧
        ∀ p∈feasible, traceEmbed p∈U → joint x p≤ε) ∨
    (∃ f : ℝ→ℝ, Continuous f ∧ (∀ y,0≤f y) ∧
      (∫⁻ y,ENNReal.ofReal (f y))≤1 ∧
      ∀ (x : Fin 4→ℝ), Function.Injective x → ∀ ε>0,
        ∃ U : Set TraceSpace, IsOpen U ∧ z∈U ∧
          ∀ p∈feasible, traceEmbed p∈U → joint x p≤(∏ i,f (x i))+ε) := by
  classical
  by_cases h : ∀ (x : Fin 4→ℝ), Function.Injective x → ∀ ε>0,
      ∃ U : Set TraceSpace, IsOpen U ∧ z∈U ∧
        ∀ p∈feasible, traceEmbed p∈U → joint x p≤ε
  · exact Or.inl h
  push_neg at h
  obtain ⟨x,hx,ε,he,hbad⟩ := h
  obtain ⟨u,hu,hl⟩ := bad_trace_sequence (B:={p | p∈feasible ∧ ε<joint x p})
    (z:=z) (fun U hU hzU ↦ by
      obtain ⟨p,hp,hpu,hbad⟩ := hbad U hU hzU
      exact ⟨p,⟨hp,hbad⟩,hpu⟩)
  have hi : x 0≠x 1 := fun e ↦ (by decide : (0:Fin 4)≠1) (hx e)
  obtain ⟨i,j,hij⟩ : ∃ i j : Fin 4,x i<x j := by
    rcases lt_or_gt_of_ne hi with h|h
    · exact ⟨0,1,h⟩
    · exact ⟨1,0,h⟩
  obtain ⟨φ,hφ,L,hLp,hlim,f,hf,hpoint,hprod⟩ :=
    continuous_law_trace hx hij he (Eventually.of_forall fun n ↦ (hu n).1)
      (Eventually.of_forall fun n ↦ (hu n).2.le) (trace_escape hz hl)
  obtain ⟨hn,hm⟩ := trace_subprobability (fun n ↦ (hu (φ n)).1) hpoint
  have hr (r : ℚ) : z.2 r=(f r : EReal) := by
    exact tendsto_nhds_unique
      (((continuous_apply r).comp continuous_snd).continuousAt.tendsto.comp
        (hl.comp hφ.tendsto_atTop))
      (EReal.tendsto_coe.mpr (hpoint r))
  exact Or.inr ⟨f,hf,hn,hm,fun x hx ε he ↦ boundary_block_upper hz hf hn hr x hx he⟩

end Asymptotics.NIGDistinctEscape
