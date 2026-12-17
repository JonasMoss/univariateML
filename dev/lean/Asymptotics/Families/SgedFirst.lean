module

public import Asymptotics.Families.SgedScalarIndependent
import TauCeti.Probability.Independence.InfinitePi

set_option linter.style.header false

/-! # The first arrivals are independent of the fitted edge temperatures

Moving the first arrival adds a constant to the scalar profile at every
temperature, including zero. Fubini fixes a first arrival at which the
measurable optimizer works for almost all remaining spacings. The pair
law then gives independence of the first two endpoint depths from both
temperature decisions jointly.

## Deviations

Independence concerns the limiting experiment. The fitted displacements
themselves depend on the first arrivals.
-/

@[expose] public section
open Real Set MeasureTheory ProbabilityTheory
namespace Asymptotics.SgedScalar
open Twopiece4GedPathLaw (headTail)
open Twopiece4GedGlobalPoisson Twopiece4UniformSoftmin
open BhattRace (law)

private abbrev Stream := ℕ → ℝ

private def rest (x : Stream) (i : ℕ) := x (i+1)

private def attach (p : ℝ × Stream) (j : ℕ) : ℝ := Nat.casesOn j p.1 p.2

private theorem attach_meas : Measurable attach := by
  apply Measurable.of_eval
  rintro (_|i)
  · exact measurable_fst
  · exact (measurable_pi_apply i).comp measurable_snd

private theorem rest_meas : Measurable rest := Measurable.of_eval fun i ↦ measurable_pi_apply (i+1)

private theorem rest_indep : IndepFun (fun x : Stream ↦ x 0) rest stdExpSpace := by
  let _ := isProbabilityMeasure_expMeasure (r := 1) one_pos
  let e : Unit → ℕ := fun _ ↦ 0
  let g : ℕ → ℕ := fun j ↦ j + 1
  let a (x : Stream) (i : Unit) := x (e i)
  have ha : Measurable a := Measurable.of_eval fun i ↦ measurable_pi_apply (e i)
  have hd : Disjoint (range e) (range g) := by
    rw [Set.disjoint_left]
    rintro _ ⟨i,rfl⟩ ⟨j,hj⟩
    exact Nat.succ_ne_zero j hj
  have hI : IndepFun a rest stdExpSpace := by
    rw [indepFun_iff_map_prod_eq_prod_map_map ha.aemeasurable rest_meas.aemeasurable,
      stdExpSpace_def]
    have hg : Function.Injective g := add_left_injective 1
    have he := TauCeti.Probability.infinitePi_map_pair_comp (fun _ : ℕ ↦ expMeasure 1)
      (e := e) (g := g) hg hd
    change _ = (Measure.map a _).prod (Measure.map (fun (x : Stream) j ↦ x (g j)) _)
    rw [Measure.map_infinitePi_infinitePi_of_inj hg]
    exact he
  exact hI.comp (measurable_pi_apply ()) measurable_id

private theorem shift (x : Stream) (a t : ℝ) :
    globalProfile (headTail (attach (a, rest x))) t =
      globalProfile (headTail x) t + (a - x 0) := by
  have he : tail (fun i ↦ a + x 1 + offset (headTail x).1 i) a t =
      tail (fun i ↦ x 0 + x 1 + offset (headTail x).1 i) (x 0) t := by
    apply tsum_congr
    intro i
    rw [show a - (a + x 1 + offset (headTail x).1 i) =
      x 0 - (x 0 + x 1 + offset (headTail x).1 i) by ring]
  change a + (eulerMascheroniConstant - 1)*t + t*log t -
    t*log (1+tail (fun i ↦ a + x 1 + offset (headTail x).1 i) a t) =
    globalProfile (headTail x) t + (a - x 0)
  rw [he]
  unfold globalProfile edgeProfile headTail
  dsimp only
  ring

theorem first_independent : IndepFun (fun x : ℕ → ℝ ↦ x 0) choose stdExpSpace := by
  let h (x : Stream) := x 0
  have hh : Measurable h := measurable_pi_apply 0
  have hp : MeasurePreserving attach
      ((stdExpSpace.map h).prod (stdExpSpace.map rest)) stdExpSpace := by
    refine ⟨attach_meas, ?_⟩
    rw [← rest_indep.map_prod_eq_prod_map_map hh.aemeasurable rest_meas.aemeasurable,
      Measure.map_map attach_meas (hh.prodMk rest_meas)]
    have he : (attach ∘ fun x ↦ (h x, rest x)) = id := by
      funext x i
      cases i <;> rfl
    rw [he, Measure.map_id]
  obtain ⟨a,ha⟩ := (Measure.ae_ae_of_ae_prod
    (hp.quasiMeasurePreserving.ae choose_spec)).exists
  have hm := choose_measurable.comp (attach_meas.comp
    ((measurable_const (a := a)).prodMk measurable_id))
  refine (rest_indep.comp measurable_id hm).congr (ae_of_all _ fun _ ↦ rfl) ?_
  filter_upwards [ae_of_ae_map rest_meas.aemeasurable ha,choose_spec] with x hx hu
  refine hu.2.2 _ hx.1 ?_
  intro t ht
  have he : globalProfile (headTail (attach (a,rest x))) t ≤
      globalProfile (headTail (attach (a,rest x))) (choose (attach (a,rest x))) := hx.2.1 ht
  rw [shift, shift] at he
  exact le_of_add_le_add_right he

private theorem shuffle (μ ν : Measure ℝ) [IsProbabilityMeasure μ] [IsProbabilityMeasure ν] :
    MeasurePreserving (fun x : (ℝ × ℝ) × (ℝ × ℝ) ↦ ((x.1.1,x.2.1),(x.1.2,x.2.2)))
      ((μ.prod ν).prod (μ.prod ν)) ((μ.prod μ).prod (ν.prod ν)) := by
  have h₁ := measurePreserving_prodAssoc μ ν (μ.prod ν)
  have h₂ := (measurePreserving_prodAssoc ν μ ν).symm _
  have h₃ : MeasurePreserving Prod.swap (ν.prod μ) (μ.prod ν) := Measure.measurePreserving_swap
  have h₄ := measurePreserving_prodAssoc μ ν ν
  have h₅ := (measurePreserving_prodAssoc μ μ (ν.prod ν)).symm _
  have h := h₄.comp ((h₃.prod (.id ν)).comp h₂)
  exact h₅.comp (((MeasurePreserving.id μ).prod h).comp h₁)

theorem first_pair :
    IndepFun (fun w ↦ (BhattExperiment.base false w true, BhattExperiment.base false w false))
      (fun w ↦ (winner w true,winner w false)) law := by
  let h (x : Stream) := x 0
  have hh : Measurable h := measurable_pi_apply 0
  let μ := stdExpSpace.map h
  let ν := stdExpSpace.map choose
  have mp : MeasurePreserving (fun x ↦ (h x,choose x)) stdExpSpace (μ.prod ν) :=
    ⟨hh.prodMk choose_measurable,first_independent.map_prod_eq_prod_map_map
      hh.aemeasurable choose_measurable.aemeasurable⟩
  have H : MeasurePreserving (fun w ↦
      ((BhattExperiment.base false w true, BhattExperiment.base false w false),
        (winner w true,winner w false))) law ((μ.prod μ).prod (ν.prod ν)) :=
    (shuffle μ ν).comp ((mp.prod mp).comp joint_law)
  have hf := (measurePreserving_fst.comp H)
  have hg := (measurePreserving_snd.comp H)
  apply (indepFun_iff_map_prod_eq_prod_map_map (μ := law) hf.measurable.aemeasurable
    hg.measurable.aemeasurable).mpr
  rw [hf.map_eq, hg.map_eq]
  exact H.map_eq

end Asymptotics.SgedScalar
