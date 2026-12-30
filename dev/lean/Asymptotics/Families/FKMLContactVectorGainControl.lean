module

public import Asymptotics.Families.FKMLContactVectorGain
public import Asymptotics.Families.FKMLContactSliceMax
import all Asymptotics.Families.FKMLContactLocationGain
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Regular FKML contact gains at an estimated upper shape

Global optimality bounds the cost of retreating from the sample minimum
by a vanishing margin. The same shifted sample then controls both the
realized log total and the Gaussian quadratic at the constrained optimum.

## Deviations
Canonical left contact, regular opposite shape including minus one.
The contact shape and at least one physical coefficient must be free.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
open Asymptotics.Threshold Asymptotics.Face
namespace Asymptotics.FKMLContact.Vector

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {t ε : ℝ} {f : Free} {Q : ℕ → Ω → Chart}

def gainValue (t : ℝ) (f : Free) (u : ℝ × V) := u.1 / 2 - cost t u.2 (optimum t f u.2)

theorem gain_continuous (ht : t ∈ Ico (-1:ℝ) (1/2)) (f : Free) :
    Continuous (gainValue t f) := by
  have hc := continuous_optimum t f
  unfold gainValue
  simp only [cost_eq (moments ht), criterion]
  fun_prop

omit [IsProbabilityMeasure P] in
private theorem slice_balance {w : Ω} {n : ℕ} (ht : t ∈ Ico (-1:ℝ) (1/2))
    (hp : ∀ j, s.obs j w ∈ Ioo (0:ℝ) 1) (hq : Q n w ∈ holds t f)
    (hmax : IsMaxOn (logTotal s t n w) (holds t f) (Q n w))
    {y : Chart} (hy : y ∈ holds t f) (hv : viable s t n w y)
    (he : edge y = fixedEdge s t n w) (hx : admissible t (fixedEdge s t n w) f (fitCoord t y))
    (hopt : ∀ z ∈ holds t f, viable s t n w z →
      realTotal s t n w z ≤ realTotal s t n w y + marginCost n)
    {u : ℕ → ℝ} (hu : Regular.ShiftSample (fun j ↦ s.obs j w) u t (fixedEdge s t n w) n) :
    |gapGain s t Q n w - (shiftGain s t (fixedEdge s t n w) n w +
      (shiftedSum t n u (fitCoord t y) - shiftedSum t n u 0))| ≤ marginCost n := by
  have ht' : t ∈ Ico (-1:ℝ) 1 := ⟨ht.1, by linarith [ht.2]⟩
  have h₁ := real_max s ht' hq hmax hy hv
  have h₂ := hopt _ hq (fit_positive s ⟨ht'.1, ht'.2.le⟩ hq hmax)
  have h₃ : gapGain s t Q n w = realTotal s t n w (Q n w) -
      realTotal s t n w (trueParam 1 t) := by
    rw [gapGain, realTotal, realTotal, ← Finset.sum_sub_distrib]
    refine Finset.sum_congr rfl fun i _ ↦ ?_
    simp [leftGaps, inside, (hp i).1, (hp i).2]
  rw [← shifted_total s ht hp hu hy he hx, h₃, sub_sub_sub_cancel_right,
    abs_of_nonneg (sub_nonneg.mpr h₁)]
  linarith

set_option maxHeartbeats 1200000 in
theorem gain_control (ht : t ∈ Ico (-1:ℝ) (1/2)) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t f Q) (hfast : f.fast = true) (hfree : f.loc = true ∨ f.scale = true)
    {G : ℕ → Ω → ℝ} (hG : ∀ n, AEMeasurable (G n) P)
    (heq : ∀ᵐ w ∂P, ∀ᶠ n in atTop, G n w = gapGain s t Q n w) (hε : 0 < ε) :
    ∀ᶠ i in highProbability P, |G i.1 i.2 -
      gainValue t f (spacing s t i.1 i.2, normalizedScore s (scores t) i.1 i.2)| < ε := by
  have ht' : t ∈ Ico (-1:ℝ) 1 := ⟨ht.1, by linarith [ht.2]⟩
  have hx := fit_error s ht hm h hfast hfree
  have hfl := fluct_limit s ht hm hx
  have hz := (moments ht).clt s
  apply highProbability_of_bounded (boundedInProbability_of_limit hfl)
  intro R hR
  apply highProbability_of_bounded (boundedInProbability_of_limit hz)
  intro B hB
  let η := ε / 6
  have hη : 0 < η := by unfold η; positivity
  obtain ⟨δ, hδ, hcost⟩ := cost_change ht hB (show 0 < η/(1+R^2) by positivity)
  have herr : ∀ᶠ i in highProbability P,
      ‖fitFluct s t Q i.1 i.2 - optimum t f (normalizedScore s (scores t) i.1 i.2)‖ < δ := by
    simpa only [highProbability_iff, not_lt, sub_zero] using tendstoInMeasure_iff_norm.mp hx δ hδ
  obtain ⟨_, _, hfit⟩ := fit s ht hm h hfast hfree
  have hgood := herr.and (hfit.and ((sample s ht).and
    ((fixed_nonneg s ht').and (slice_max s ht' hm h hfast hfree))))
  refine highProbability_of_ae_imp hgood ?_ ?_
  · intro n
    have hg := (gain_continuous ht f).measurable.comp_aemeasurable
      ((joint_limit ht s).forall_aemeasurable n)
    simp only [imp_iff_not_or, ofPred_or]
    exact (nullMeasurableSet_le (hz.forall_aemeasurable n).norm aemeasurable_const).compl.union
      ((nullMeasurableSet_le (hfl.forall_aemeasurable n).norm aemeasurable_const).compl.union
        (nullMeasurableSet_lt ((hG n).sub hg).norm aemeasurable_const))
  filter_upwards [h, heq, sample_interior s, shifted_expansion s ht hR hη,
    shift_window s ht' hR (show 0 < η/R by positivity)] with w hw hg hp hshift htrans
  filter_upwards [hg, hshift, htrans, margin_cost_small.eventually (ge_mem_nhds hη),
    eventually_ge_atTop 3] with n hn hs htr hmargin hn₃ hdata hZ hpair
  obtain ⟨he, ⟨_, hxa, hmax⟩, ⟨u, hu, hmin⟩, hm₀, hy, hv, _, hyedge, hopt⟩ := hdata
  let m := fixedEdge s t n w
  let M := sampleMin (leftGaps s 1 t) n w
  let x := fitCoord t (slice s t n w (Q n w))
  let X := fitFluct s t Q n w
  let Z := normalizedScore s (scores t) n w
  have hn₀ : 0 < n := by omega
  have hn' : (0:ℝ) < n := by positivity
  have hX : ‖X‖ ≤ R := (norm_snd_le _).trans hpair
  have hM : (n:ℝ) * M ≤ R := (le_abs_self _).trans ((norm_fst_le _).trans hpair)
  have hle : m ≤ M := sub_le_self _ (margin_mem hn₀).1.le
  have hnm := (mul_le_mul_of_nonneg_left hle hn'.le).trans hM
  have h₁ := htr m ⟨hm₀, hle⟩ hnm
  rw [mul_div_cancel₀ _ hR.ne'] at h₁
  have h₂ := hs m ⟨hm₀, (le_div_iff₀' hn').mpr hnm⟩ u hu hmin x hX
    (admissible_domain hxa) (hmax u hu).1
  have h₃ := slice_balance s ht hp (hw n hn₃).1 (hw n hn₃).2 hy hv hyedge hxa hopt hu
  have h₄ : |cost t Z X - cost t Z (optimum t f Z)| ≤ η :=
    (hcost Z X _ hZ he.le).trans ((mul_le_mul_of_nonneg_left
      (add_le_add_right (pow_le_pow_left₀ (norm_nonneg _) hX 2) 1) (by positivity)).trans
        (div_mul_cancel₀ _ (by positivity)).le)
  have h₅ : (n:ℝ) * (M-m) ≤ marginCost n := by
    rw [show M-m = margin n by unfold m fixedEdge M; ring, marginCost]
    apply mul_le_mul_of_nonneg_left _ hn'.le
    nlinarith [mul_nonneg (margin_mem hn₀).1.le (abs_nonneg (log (margin n))),
      (margin_mem hn₀).1]
  change |shiftedSum t n u x - shiftedSum t n u 0 + cost t Z X| ≤ η at h₂
  change |gapGain s t Q n w - (shiftGain s t m n w +
    (shiftedSum t n u x - shiftedSum t n u 0))| ≤ marginCost n at h₃
  rw [hn]
  change |gapGain s t Q n w - (n * M / 2 - cost t Z (optimum t f Z))| < ε
  rw [abs_le] at h₁ h₂ h₃ h₄
  rw [abs_lt]
  change marginCost n ≤ η at hmargin
  have h₆ := mul_le_mul_of_nonneg_left hle hn'.le
  have hε' : ε = 6*η := by unfold η; ring
  constructor <;> linarith only [h₁,h₂,h₃,h₄,h₅,h₆,hmargin,hη,hε']

end Asymptotics.FKMLContact.Vector
