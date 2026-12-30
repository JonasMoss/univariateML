module

public import Asymptotics.Families.FKMLDoubleUniform
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Joint double-critical limit under localization

## Deviations
Issue #142. Tightness of the split coordinates remains a hypothesis
for fits with moving shapes.
-/

@[expose] public section
noncomputable section
open Set Filter MeasureTheory ProbabilityTheory Real
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint Asymptotics.Face
open Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLDouble

local notation "c" => (1/2 : ℝ)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) (f : Free) (Q : ℕ → Ω → Chart)

def statistic (n : ℕ) (w : Ω) :=
  let q := Q n w
  ((scaled n q,shapeShift c c n q),
    localGain s n w (scaled n q) + shapeGain s c c n w (toChart c c q))

private theorem separate {δ : ℝ} (hd : 0 < δ) :
    ∃ ε > (0:ℝ), ∀ (z : Input) (p : V × V) (x : V) (a b : ℝ),
      p ∈ admissible f → ‖x - p.2‖ < δ/2 →
      |a + cost z p| < ε → |b + cost z (report f z).1| < ε → b ≤ a →
      ‖((p.1,x),a) - report f z‖ < δ := by
  let k := shapeInfo.curvature/2
  have hk : 0 < k := half_pos shapeInfo.positive
  let ε := min δ (min (δ^2/4) (k*(δ/2)^2/2))
  have he : 0 < ε := by unfold ε; positivity
  refine ⟨ε,he,?_⟩
  intro z p x a b hp hx ha hb hab
  let g := (report f z).1
  have hu : 1/2 * ‖p.1-g.1‖^2 + k * ‖p.2-g.2‖^2 ≤ cost z p - cost z g := by
    have h₁ : 1/2 * ‖p.1-g.1‖^2 ≤ endCost z p.1 - endCost z g.1 :=
      fit_growth identityInfo (ends f) (endpointScore z) _ hp.1
    have h₂ : k * ‖p.2-g.2‖^2 ≤ criterion J z.2.2 p.2 - criterion J z.2.2 g.2 :=
      fit_growth shapeInfo (shapes f) z.2.2 _ hp.2
    unfold cost
    linarith only [h₁,h₂]
  have hl : -ε < a + cost z g := (abs_lt.mp hb).1.trans_le (add_le_add_left hab _)
  have hh := (abs_lt.mp ha).2
  have h₀ : ε ≤ δ := min_le_left _ _
  have h₁ : ε ≤ δ^2/4 := min_le_of_right_le (min_le_left _ _)
  have h₂ : ε ≤ k*(δ/2)^2/2 := min_le_of_right_le (min_le_right _ _)
  have hm := sq_nonneg ‖p.1-g.1‖
  have hn := mul_nonneg hk.le (sq_nonneg ‖p.2-g.2‖)
  have hy : ‖p.2-g.2‖ < δ/2 := by
    by_contra! h
    have hv := mul_le_mul_of_nonneg_left (pow_le_pow_left₀ (half_pos hd).le h 2) hk.le
    linarith only [hv,hu,hl,hh,h₂,hm]
  have hv : (report f z).2 = -cost z g := by
    change -endCost z g.1 - criterion J z.2.2 g.2 = _
    unfold cost
    ring
  rw [Prod.norm_def,max_lt_iff,Prod.fst_sub,Prod.snd_sub,hv,sub_neg_eq_add,
    norm_eq_abs,Prod.norm_def,max_lt_iff,abs_lt]
  change (‖p.1-g.1‖ < δ ∧ ‖x-g.2‖ < δ) ∧ _
  refine ⟨⟨?_,?_⟩,?_⟩
  · nlinarith only [hu,hl,hh,h₁,hn,hd]
  · have ht := dist_triangle x p.2 g.2
    simp only [dist_eq_norm] at ht
    linarith only [hx,hy,ht]
  · constructor <;> linarith only [hu,hl,hh,h₀,hm,hn]

theorem moving_compare
    (ht : BoundedInProbability P (fun n w ↦ coords f n (Q n w)))
    (hmax : ∀ᶠ i in highProbability P,
      let q := Q i.1 i.2
      q ∈ heldSet f ∧ 0 < q.2.1 ∧ 0 < q.2.2 ∧ IsMaxOn (total s i.1 i.2) (heldSet f) q)
    {δ : ℝ} (hd : 0 < δ) :
    ∀ᶠ i in highProbability P,
      ‖statistic s Q i.1 i.2 - report f (scores s i.1 i.2)‖ < δ ∧
      total s i.1 i.2 (Q i.1 i.2) = ↑(baseline s i.1 i.2 + (statistic s Q i.1 i.2).2) := by
  obtain ⟨ε,he,hsep⟩ := separate f hd
  apply highProbability_of_bounded ht
  intro A hA
  apply highProbability_of_bounded (boundedInProbability_of_limit (joint_score s))
  intro B hB
  apply highProbability_of_bounded (boundedInProbability_of_limit (projected_limit s f))
  intro C hC
  let R := A+B+C
  filter_upwards [quadratic_window s f (uniform_scores s f) (show 0 < R by unfold R; positivity) he,
    highProbability_atTop P (trial_window f R (half_pos hd)),hmax,
    highProbability_atTop P (eventually_gt_atTop 1)] with i hw hx hq hn hg hz hp
  let q := Q i.1 i.2
  let z := scores s i.1 i.2
  let p := coords f i.1 q
  let g := (report f z).1
  have hu : ‖p‖ ≤ R := hp.trans (by unfold R; linarith)
  have hv : ‖g‖ ≤ R := (norm_fst_le (report f z)).trans (hg.trans (by unfold R; linarith))
  have ha : p ∈ admissible f := coords_mem f _ hq.1 hq.2.1 hq.2.2.1
  have hb : g ∈ admissible f :=
    ⟨(fit_spec identityInfo (ends f) (endpointScore z)).1,
      (fit_spec shapeInfo (shapes f) z.2.2).1⟩
  have H := hw (hz.trans (by unfold R; linarith))
  obtain ⟨_,hu',ha'⟩ := H p ha hu
  obtain ⟨hg',hv',hb'⟩ := H g hb hv
  have heq : trial f i.1 p = q := trial_coords f hn hq.1.1.1 hq.2.1 hq.2.2.1
  have hle : total s i.1 i.2 (trial f i.1 g) ≤ total s i.1 i.2 (trial f i.1 p) :=
    heq.symm ▸ (show total s i.1 i.2 (trial f i.1 g) ≤ total s i.1 i.2 q from hq.2.2.2 hg')
  rw [hu',hv',EReal.coe_le_coe_iff,add_le_add_iff_left] at hle
  have h := hsep z p _ _ _ ha (hx p ha hu).2.2.2 ha' hb' hle
  unfold movingGain fitted at h hu'
  rw [heq] at h hu'
  exact ⟨h, hu'⟩

theorem moving_limit
    (ht : BoundedInProbability P (fun n w ↦ coords f n (Q n w)))
    (hm : ∀ n, AEMeasurable (statistic s Q n) P)
    (hmax : ∀ᶠ i in highProbability P,
      let q := Q i.1 i.2
      q ∈ heldSet f ∧ 0 < q.2.1 ∧ 0 < q.2.2 ∧ IsMaxOn (total s i.1 i.2) (heldSet f) q) :
    TendstoInDistribution (statistic s Q) atTop (report f) (fun _ ↦ P) law := by
  refine limit_of_sub_tendstoInMeasure (projected_limit s f) hm ?_
  rw [tendstoInMeasure_iff_norm]
  intro δ hd
  suffices ∀ᶠ i in highProbability P,
      ‖statistic s Q i.1 i.2 - report f (scores s i.1 i.2)‖ < δ by
    simpa only [sub_zero,not_lt] using highProbability_iff.mp this
  filter_upwards [moving_compare s f Q ht hmax hd] with i hi using hi.1

end Asymptotics.FKMLDouble
