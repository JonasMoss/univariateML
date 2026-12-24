module

public import Asymptotics.Families.FKMLFractionalEnvelope
public import Asymptotics.Families.FKMLFractionalMass
import all Asymptotics.Confine.AffinityWindow
import Mathlib.MeasureTheory.Constructions.BorelSpace.ContinuousMap
import Mathlib.Tactic

set_option linter.style.header false

/-!
# A measurable FKML likelihood maximizer on a local compact set

Select a maximum of the product as a continuous function on the
parameter set. The product order also respects impossible observations.

## Deviations
The compact set is contained in a neighborhood of a fractional truth.
The selection is local to that set.
-/

@[expose] public section
noncomputable section
open MeasureTheory Filter Topology Set Real Asymptotics.AffinityWindow
namespace Asymptotics.FKMLFractional

variable {t r : ℝ}

private theorem order_log {n : ℕ} (f g : Fin n → ℝ)
    (hf : ∀ i, 0 ≤ f i) (hle : ∏ i, f i ≤ ∏ i, g i) :
    (∑ i, if f i = 0 then ⊥ else (log (f i) : EReal)) ≤
      ∑ i, if g i = 0 then ⊥ else (log (g i) : EReal) := by
  by_cases hp : ∀ i, f i ≠ 0
  · have hp' := Finset.prod_pos (s := Finset.univ) (fun i _ ↦ (hf i).lt_of_ne (hp i).symm)
    have hq (i : Fin n) : g i ≠ 0 := by
      intro hh
      have hz := Finset.prod_eq_zero (Finset.mem_univ i) hh
      exact (hp'.trans_le hle).ne' hz
    have he (a : Fin n → ℝ) (h : ∀ i, a i ≠ 0) :
        (∑ i, if a i = 0 then ⊥ else (log (a i) : EReal)) = (log (∏ i, a i) : EReal) := by
      rw [Real.log_prod (fun i _ ↦ h i)]
      simp only [h, ↓reduceIte]
      exact (map_sum Real.toERealAddHom _ _).symm
    rw [he f hp, he g hq, EReal.coe_le_coe_iff]
    exact Real.log_le_log hp' hle
  push Not at hp
  obtain ⟨i, hi⟩ := hp
  rw [← Finset.add_sum_erase _ (fun j ↦ if f j = 0 then ⊥ else (log (f j) : EReal))
    (Finset.mem_univ i), ite_eq_left hi, EReal.bot_add]
  exact bot_le

private theorem select_continuous {K : Set Chart} (hc : IsCompact K) (hne : K.Nonempty)
    {X : Type*} [MeasurableSpace X] (F : X → Chart → ℝ)
    (hm : ∀ z ∈ K, Measurable (fun x ↦ F x z)) (ht : ∀ x, ContinuousOn (F x) K) :
    ∃ a : X → Chart, Measurable a ∧ ∀ x, a x ∈ K ∧ IsMaxOn (F x) K (a x) := by
  let : CompactSpace K := isCompact_iff_compactSpace.mp hc
  let : Nonempty K := hne.to_subtype
  let G : X → C(K, ℝ) := fun x ↦ ⟨_, continuousOn_iff_continuous_domRestrict.mp (ht x)⟩
  have hg : Measurable G := ContinuousMap.measurable_iff_eval.mpr fun z ↦ hm z z.2
  obtain ⟨b, hb, hmax⟩ := exists_measurable_extended_argmax (isCompact_univ (X := K))
    univ_nonempty (F := fun f : C(K, ℝ) ↦ fun z : K ↦ (f z : EReal))
    ((continuous_coe_real_ereal.comp continuous_eval).continuousOn.upperSemicontinuousOn)
  refine ⟨fun x ↦ b (G x), measurable_subtype_coe.comp (hb.comp hg), fun x ↦
    ⟨(b (G x)).2, isMaxOn_iff.mpr fun z hz ↦ ?_⟩⟩
  exact EReal.coe_le_coe_iff.mp ((hmax (G x)).2 (show (⟨z,hz⟩ : K) ∈ univ from trivial))

theorem compact_selection {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (s : IIDSample P unitLaw) (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1) :
    ∃ R > 0, ∀ K : Set Chart, IsCompact K → K.Nonempty → K ⊆ Metric.ball (truth t r) R →
    ∃ m : EstimatorSequence Ω Chart, ∀ n, ∀ᵐ w ∂P,
      m.estimate n w ∈ K ∧ IsMaxOn (likelihood s t r n w) K (m.estimate n w) := by
  obtain ⟨R, C, γ, hR, hC, hγ, hh⟩ := density_holder ht hr
  refine ⟨R, hR, ?_⟩
  intro K hc hne hK
  have hcont (x : ℝ) : ContinuousOn (densityAt t r x) K := by
    intro q hq
    have hz : Tendsto (fun z ↦ C * ‖z - q‖ ^ γ) (𝓝[K] q) (𝓝 0) := by
      have hh' : Continuous (fun z ↦ C * ‖z - q‖ ^ γ) := by fun_prop (disch := positivity)
      simpa [Real.zero_rpow hγ.ne'] using (hh'.continuousWithinAt (x := q) (s := K)).tendsto
    rw [ContinuousWithinAt, Metric.tendsto_nhds]
    intro ε he
    filter_upwards [self_mem_nhdsWithin, hz.eventually (gt_mem_nhds he)] with z hz' h
    rw [Real.dist_eq]
    exact (hh x z (hK hz') q (hK hq)).trans_lt h
  apply s.exists_extended_compact_fit (L := logL (densityAt t r))
  intro n
  let F := fun (x : Fin n → ℝ) (q : Chart) ↦ ∏ i, densityAt t r (x i) q
  obtain ⟨a, ha, hmax⟩ := select_continuous hc hne F
    (fun z _ ↦ Finset.measurable_fun_prod _ fun i _ ↦
      (densityAt_measurable t r z).comp (measurable_pi_apply i))
    (fun x ↦ continuousOn_finsetProd _ fun i _ ↦ hcont (x i))
  refine ⟨a, ha, fun x ↦ ⟨(hmax x).1, isMaxOn_iff.mpr fun z hz ↦ ?_⟩⟩
  exact order_log (fun i ↦ densityAt t r (x i) z) (fun i ↦ densityAt t r (x i) (a x))
    (fun _ ↦ density_nonneg _ _ _ _) ((hmax x).2 hz)

end Asymptotics.FKMLFractional
