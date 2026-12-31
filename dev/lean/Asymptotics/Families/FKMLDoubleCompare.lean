module

public import Asymptotics.Families.FKMLDoubleMoving
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Transfer of the moving-shape experiment to the global fit

## Deviations
Issue #142. The two statistical inputs are tightness in the split
coordinates and a uniform score estimate on bounded shape segments.
-/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory Real
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint Asymptotics.Face
open Asymptotics.FKMLGlobal Asymptotics.Endpoint
namespace Asymptotics.FKMLDouble

local notation "c" => (1/2 : ℝ)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (s : IIDSample P unitLaw) (f : Free)

def coords (n : ℕ) (q : Chart) : V × V :=
  (scaled n q, √(n:ℝ) • ((encode q).2 - liftShape f (encode q).1))

theorem coords_mem {q : Chart} (n : ℕ) (hq : q ∈ heldSet f)
    (hl : 0 < q.2.1) (hr : 0 < q.2.2) : coords f n q ∈ admissible f := by
  obtain ⟨he,hx⟩ := (split_iff f _).mp (encode_mem hq hl hr)
  exact ⟨(ends f).smul_mem _ he,(shapes f).smul_mem _ hx⟩

theorem assemble_coords (q : Chart) {n : ℕ} (hn : 1 < n) :
    assemble f (rates n) (coords f n q) = encode q := by
  have ha : 0 < √(n:ℝ) := by positivity
  have hb : 0 < √(log (n:ℝ)) := sqrt_pos.mpr (log_pos (by exact_mod_cast hn))
  have he : (coords f n q).1 = criticalRate n • (encode q).1 := rfl
  have hu : (rates n).2 • liftShape f (coords f n q).1 = √(n:ℝ) • liftShape f (encode q).1 := by
    rw [he,map_smul,smul_smul]
    congr 1
    rw [rates,criticalRate,sqrt_mul (by positivity : 0 ≤ (n:ℝ))]
    dsimp only
    field_simp
  apply Prod.ext
  · rw [assemble_fst,he,inv_smul_smul₀ (rate_pos hn).ne']
  rw [assemble,Prod.smul_snd,hu]
  change (√(n:ℝ))⁻¹ • (√(n:ℝ) • ((encode q).2 - liftShape f (encode q).1) + _) = _
  rw [← smul_add,sub_add_cancel,inv_smul_smul₀ ha.ne']

theorem trial_coords {q : Chart} {n : ℕ} (hn : 1 < n)
    (hs : 0 < q.1.2) (hl : 0 < q.2.1) (hr : 0 < q.2.2) :
    trial f n (coords f n q) = q := by
  rw [trial,assemble_coords f q hn,decode_encode hs hl hr]

def UniformScores : Prop :=
  ∀ R > (0:ℝ), ∀ δ > (0:ℝ), ∀ᶠ i in highProbability P,
    ∀ p ∈ admissible f, ‖p‖ ≤ R → ScoreBound s f i.1 i.2 p δ

def cost (z : Input) (p : V × V) := endCost z p.1 + criterion J z.2.2 p.2

variable [IsProbabilityMeasure P]

theorem quadratic_window (hs : UniformScores s f) {R ε : ℝ} (hR : 0 < R) (hε : 0 < ε) :
    ∀ᶠ i in highProbability P, ‖scores s i.1 i.2‖ ≤ R →
      ∀ p ∈ admissible f, ‖p‖ ≤ R →
      trial f i.1 p ∈ heldSet f ∧
      total s i.1 i.2 (trial f i.1 p) = ↑(baseline s i.1 i.2 + movingGain s f i.1 i.2 p) ∧
      |movingGain s f i.1 i.2 p + cost (scores s i.1 i.2) p| < ε := by
  have he : 0 < ε/3 := by positivity
  obtain ⟨d,hd,hu⟩ := Metric.uniformContinuousOn_iff.mp
    ((isCompact_closedBall (0 : V × V) (R+1)).uniformContinuousOn_of_continuous
      (continuous_criterion J).continuousOn) _ he
  let δ := (ε/3)/(R+1)
  have hδ : 0 < δ := by unfold δ; positivity
  filter_upwards [hs R hR δ hδ,moving_window s f hR (lt_min hd (lt_min one_pos he))]
    with i hw ht hz p hp hb
  obtain ⟨hq,hx,hg,ha⟩ := ht p hp hb
  refine ⟨hq,hg,?_⟩
  let x := shift f i.1 p
  let z := (scores s i.1 i.2).2.2
  have hz' : ‖z‖ ≤ R := (norm_snd_le _).trans ((norm_snd_le _).trans hz)
  have hp' := (norm_snd_le p).trans hb
  have hy : ‖x-p.2‖ < min d (min 1 (ε/3)) := hx
  have hx' : ‖x‖ ≤ R+1 := by
    linarith [norm_sub_norm_le x p.2,(lt_min_iff.mp (lt_min_iff.mp hy).2).1]
  have hm (v : V) (hv : ‖v‖ ≤ R+1) : (z,v) ∈ Metric.closedBall (0 : V × V) (R+1) := by
    rw [Metric.mem_closedBall,dist_zero_right,Prod.norm_def]
    exact max_le (by linarith) hv
  have H := hu _ (hm x hx') _ (hm p.2 (by linarith)) (by
    simpa [Prod.dist_eq,dist_eq_norm] using (lt_min_iff.mp hy).1)
  rw [Real.dist_eq] at H
  have hl : δ * ‖x‖ ≤ ε/3 := (mul_le_mul_of_nonneg_left hx' hδ.le).trans_eq
    (div_mul_cancel₀ _ (by positivity))
  have hu' := ha δ (hw p hp hb)
  change |movingGain s f i.1 i.2 p + endCost (scores s i.1 i.2) p.1 + criterion J z x| <
    min d (min 1 (ε/3)) + δ*‖x‖ at hu'
  change |criterion J z x - criterion J z p.2| < ε/3 at H
  unfold cost
  rw [abs_lt]
  constructor <;> linarith only [abs_lt.mp H,abs_lt.mp hu',hl,
    show min d (min 1 (ε/3)) ≤ ε/3 from min_le_of_right_le (min_le_right _ _)]

end Asymptotics.FKMLDouble
