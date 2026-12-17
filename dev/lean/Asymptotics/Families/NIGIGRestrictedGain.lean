module

public import Asymptotics.Families.NIGIGRestrictedSup
public import Asymptotics.Families.NIGIGRestrictedNear
import all Asymptotics.Families.NIGIGComparison
import Mathlib.Tactic

set_option linter.style.header false

/-! # Refitting the inverse Gaussian under the null

Maximize the likelihood over both orientations and every supported
positive-rate translated IG. Global localization allows a relative
upper error, which quadratic growth absorbs outside bounded windows.
The restricted score projection supplies the matching lower bound.

## Deviations

The observations are right-oriented distances from the true threshold.
The comparison is between suprema, without uniqueness assumptions.
-/

@[expose] public section
open Set Filter Topology Real MeasureTheory ProbabilityTheory
open UnivariateML.NIGFaces
namespace Asymptotics.NIGIGRestricted
open NIGContinuationIGLaw NIGContinuationIGScoreMoments NIGIGExpansion
open NIGDistinctEscape NIGIGSelect NIGIGCompetitor NIGNoiseDecision Face
open NIGIGApprox (shift trial_window)

variable {h t : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
local notation "op" => Matrix.toEuclideanCLM (n := Fin 4) (𝕜 := ℝ)

private theorem absorb {E : Type*} [NormedAddCommGroup E] {R ε k : ℝ}
    (hR : 0 < R) (hε : 0 < ε) (hk : 0 < k) :
    ∃ η > 0, ∀ a c : E, ‖c‖ ≤ R →
      η * ‖a‖^2 ≤ k / 2 * ‖a - c‖^2 + ε / 2 := by
  let η := min (k / 4) (ε / (4 * R^2))
  have hp : 0 < η := by unfold η; positivity
  refine ⟨η, hp, ?_⟩
  intro a c hc
  have htri : ‖a‖ ≤ ‖a - c‖ + R := by
    have hu : ‖a‖ ≤ ‖a - c‖ + ‖c‖ := by simpa using norm_add_le (a - c) c
    exact hu.trans (add_le_add_right hc _)
  have hsq : ‖a‖^2 ≤ 2 * ‖a - c‖^2 + 2 * R^2 := by
    nlinarith [sq_nonneg (‖a - c‖ - R), pow_le_pow_left₀ (norm_nonneg _) htri 2]
  have hu := (le_div_iff₀ (by positivity : 0 < 4 * R^2)).mp
    (show η ≤ ε / (4 * R^2) from min_le_right _ _)
  have hv := mul_le_mul_of_nonneg_right (show η ≤ k / 4 from min_le_left _ _)
    (sq_nonneg ‖a - c‖)
  linarith only [mul_le_mul_of_nonneg_left hsq hp.le, hu, hv]

private theorem continuous_null (h t : ℝ) : Continuous (restricted (information h t) 3) := by
  unfold restricted inward
  fun_prop

noncomputable def remainder (s : IIDSample P (law h t)) (n : ℕ) (ω : Ω) :=
  supLog (data s n ω) - base s n ω +
    loss s n ω (restricted (information h t) 3 (normalizedScore s (score h t) n ω))

variable (hh : 0 < h) (ht : 0 < t) (s : IIDSample P (law h t))
include hh ht

theorem measurable_remainder (n : ℕ) : AEMeasurable (remainder s n) P := by
  have hb : AEMeasurable (base s n) P := Finset.aemeasurable_fun_sum _ fun i _ ↦
    ((igDensity_continuous hh ht.le).measurable.log.comp_aemeasurable (s.law i).aemeasurable)
  have hz := ((scoreMoments hh ht).clt s).forall_aemeasurable n
  have hc : Continuous (fun z : V ↦ criterion (op (information h t)) z
      (restricted (information h t) 3 z)) :=
    (continuous_criterion _).comp (continuous_id.prodMk (continuous_null h t))
  have hu : AEMeasurable (fun ω ↦ supLog (data s n ω)) P :=
    (measurable_supLog n).comp_aemeasurable (data_measurable s n)
  unfold remainder loss
  exact (hu.sub hb).add (hc.measurable.comp_aemeasurable hz)

private theorem localized {δ : ℝ} (hd : 0 < δ) :
    ∀ᶠ i in highProbability P, ∀ b ∈ values (data s i.1 i.2), base s i.1 i.2 ≤ b →
      ∃ u : V, ‖u‖ ≤ δ ∧ u 3 = 0 ∧ b = ll s i.1 i.2 u := by
  filter_upwards [localize hh ht s hd] with i hi
  rintro _ ⟨σ, H, T, u, hs, hH, hT, hx, rfl⟩ hb
  obtain ⟨rfl, hn⟩ := hi σ H T u hs hH hT hx hb
  refine ⟨shift h t (H,T,u,0), hn, rfl, ?_⟩
  simp only [one_mul, data_ig, ll, shift, WithLp.ofLp_toLp, logModel]
  simp

private theorem lower_mem {R : ℝ} (hR : 0 < R) :
    ∀ᵐ ω ∂P, ∀ᶠ n : ℕ in atTop, ∀ c : V, ‖c‖ ≤ R → c 3 = 0 →
      ll s n ω ((√(n : ℝ))⁻¹ • c) ∈ values (data s n ω) := by
  filter_upwards [support_window hh ht s] with ω hw
  filter_upwards [hw R hR, trial_window hh ht hR] with n hs hu c hc hz
  let u := (√(n : ℝ))⁻¹ • c
  obtain ⟨hH, hT, _, _, hm⟩ := hu c hc hz.ge
  refine ⟨1, h + u 0, t + u 1, u 2, Or.inl rfl, hH, hT, ?_, ?_⟩
  · intro j
    rw [one_mul]
    exact sub_pos.mpr (hm.trans_lt (hs j j.isLt))
  · have he : u 3 = 0 := by simp [u,hz]
    change ll s n ω u = _
    simp only [one_mul, data_ig, ll, he, logModel, ite_true]

/-- The global restricted log likelihood relative to truth equals
the optimized zero-noise quadratic up to a vanishing error. -/
theorem small : TendstoInMeasure P (remainder s) atTop (fun _ ↦ 0) := by
  let J := information h t
  let H := matrixInformation (scoreMoments hh ht).posDef
  let z := normalizedScore s (score h t)
  let c := fun n ω ↦ restricted J 3 (z n ω)
  have hlaw := ((scoreMoments hh ht).clt s).continuous_comp (continuous_null h t)
  have hm (n : ℕ) : AEMeasurable (c n) P := hlaw.forall_aemeasurable n
  have hcv : Convex ℝ {v : V | v 3 = 0} := by
    intro a ha b hb u v _ _ _
    change u * a 3 + v * b 3 = 0
    rw [show a 3 = 0 from ha, show b 3 = 0 from hb, mul_zero, mul_zero, add_zero]
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  have he : ∀ᶠ i in highProbability P, |remainder s i.1 i.2| < ε := by
    refine highProbability_of_bounded (u := c) (boundedInProbability_of_limit hlaw) ?_
    intro R hR
    obtain ⟨η, hη, ha⟩ := absorb (E := V) hR hε H.positive
    obtain ⟨δ, hδ, hu⟩ := upper hh ht s hη
    refine highProbability_of_ae_imp (localized hh ht s hδ) ?_ ?_
    · intro n
      simp only [imp_iff_not_or, not_le, Set.ofPred_or]
      exact (nullMeasurableSet_lt aemeasurable_const (hm n).norm).union
        (nullMeasurableSet_lt (measurable_remainder hh ht s n).norm aemeasurable_const)
    filter_upwards [hu, lan hh ht s hR, lower_mem hh ht s hR] with ω hu hl hm
    filter_upwards [hu, hl _ (half_pos hε), hm] with n hu hl hm hd hc
    obtain ⟨_, _, hzero, hmin, _⟩ := solution (scoreMoments hh ht).posDef 3 (z n ω)
    have hmax : base s n ω - loss s n ω (c n ω) + ε / 2 ∈
        upperBounds (values (data s n ω)) := by
      intro b hb
      rcases le_total b (base s n ω) with h | h
      · have h0 : loss s n ω (c n ω) ≤ 0 := by
          have hle : loss s n ω (c n ω) ≤ loss s n ω 0 :=
            hmin (show (0 : V) ∈ {x : V | x 3 = 0} from rfl)
          rwa [show loss s n ω 0 = 0 by simp [loss, criterion]] at hle
        linarith only [h, h0, hε]
      obtain ⟨u, hn, hz, rfl⟩ := hd b hb h
      let v := √(n : ℝ) • u
      have hv : v ∈ {x : V | x 3 = 0} := by
        change √(n : ℝ) * u 3 = 0
        rw [hz, mul_zero]
      have hg : H.curvature / 2 * ‖v - c n ω‖^2 ≤ loss s n ω v - loss s n ω (c n ω) :=
        growth hcv H hzero hv hmin
      linarith only [hg, ha v _ hc, hu u hn hz.ge]
    have hlo : ll s n ω ((√(n : ℝ))⁻¹ • c n ω) ≤ supLog (data s n ω) :=
      le_csSup ⟨_, hmax⟩ (hm _ hc hzero)
    have hhi : supLog (data s n ω) ≤ base s n ω - loss s n ω (c n ω) + ε / 2 :=
      csSup_le (values_nonempty _) (fun _ hb ↦ hmax hb)
    have hb := (abs_le.mp (hl (c n ω) hc hzero.ge)).1
    change |supLog (data s n ω) - base s n ω + loss s n ω (c n ω)| < ε
    rw [abs_lt]
    constructor <;> linarith only [hlo,hhi,hb,hε]
  simpa only [sub_zero, Real.norm_eq_abs, not_lt] using highProbability_iff.mp he

end Asymptotics.NIGIGRestricted
