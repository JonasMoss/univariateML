module

public import Asymptotics.Families.FKMLDoublePeak
import all Asymptotics.Families.FKMLCriticalCompare
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Double-critical FKML optimizer and gain

## Deviations
Issue #142. The finite criterion uses the exact centered pole gains
and the quadratic shape contrast. Comparison with the actual likelihood
is a separate hypothesis. No tightness of the candidate is assumed.
-/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint Asymptotics.Face
namespace Asymptotics.FKMLDouble

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (s : IIDSample P unitLaw) (f : Free)

def value (n : ℕ) (w : Ω) (p : V × V) :=
  poleGain s n w p.1 - criterion J (scores s n w).2.2 p.2

def region (n : ℕ) (w : Ω) := feasibleEnds s f n w ×ˢ (shapes f : Set V)

def Comparison (p : ℕ → Ω → V × V) : Prop :=
  ∀ ε > (0:ℝ), ∀ᶠ i in highProbability P,
    let z := scores s i.1 i.2
    let x := p i.1 i.2
    x ∈ region s f i.1 i.2 ∧
    (report f z).2 - value s i.1 i.2 x ≤
      ε * (1 + ‖x.1 - bestEnds f z‖ + ‖x.2 - bestShape f z‖^2)

variable [IsProbabilityMeasure P] {p : ℕ → Ω → V × V}

theorem comparison_of_max (h : ∀ᶠ i in highProbability P,
    p i.1 i.2 ∈ region s f i.1 i.2 ∧
    IsMaxOn (value s i.1 i.2) (region s f i.1 i.2) (p i.1 i.2)) :
    Comparison s f p := by
  intro ε hε
  filter_upwards [h,pair_loss s f one_pos hε] with i hi hl
  let z := scores s i.1 i.2
  let x := p i.1 i.2
  have hmax := isMaxOn_iff.mp hi.2 (bestEnds f z,bestShape f z)
    ⟨hl.1,(fit_spec shapeInfo (shapes f) z.2.2).1⟩
  refine ⟨hi.1,le_trans (b := ε) ?_ (le_mul_of_one_le_right hε.le
    (by linarith [norm_nonneg (x.1 - bestEnds f z),sq_nonneg ‖x.2 - bestShape f z‖]))⟩
  have hv : -ε < poleGain s i.1 i.2 (bestEnds f z) + endCost z (bestEnds f z) :=
    (abs_lt.mp hl.2.1).1
  change -endCost z (bestEnds f z) - criterion J z.2.2 (bestShape f z) - value s i.1 i.2 x ≤ ε
  change poleGain s i.1 i.2 (bestEnds f z) - criterion J z.2.2 (bestShape f z) ≤
    value s i.1 i.2 x at hmax
  linarith

theorem comparison_limit (hm : ∀ n, AEMeasurable (p n) P)
    (hv : ∀ n, AEMeasurable (fun w ↦ value s n w (p n w)) P)
    (h : Comparison s f p) :
    TendstoInDistribution (fun n w ↦ (p n w, value s n w (p n w))) atTop
      (report f) (fun _ ↦ P) law := by
  refine limit_of_sub_tendstoInMeasure (projected_limit s f) (fun n ↦ (hm n).prodMk (hv n)) ?_
  rw [tendstoInMeasure_iff_norm]
  intro δ hδ
  suffices ∀ᶠ i in highProbability P,
      ‖(p i.1 i.2, value s i.1 i.2 (p i.1 i.2)) - report f (scores s i.1 i.2)‖ < δ by
    simpa only [sub_zero,not_lt] using highProbability_iff.mp this
  let t := min δ 1
  have ht : 0 < t := lt_min hδ one_pos
  have hc := half_pos shapeInfo.positive
  obtain ⟨ε,hε,ha⟩ := FKMLCritical.absorb ht hc
  let η := min ε (δ/4)
  have hη : 0 < η := lt_min hε (by positivity)
  have he : η ≤ ε := min_le_left _ _
  filter_upwards [h η hη,pair_loss s f ht hη] with i hi hl
  let z := scores s i.1 i.2
  let x := p i.1 i.2
  let d := ‖x.1 - bestEnds f z‖
  let a := ‖x.2 - bestShape f z‖
  let L := -endCost z (bestEnds f z) - poleGain s i.1 i.2 x.1
  let B := criterion J z.2.2 x.2 - criterion J z.2.2 (bestShape f z)
  have hd : 0 ≤ d := norm_nonneg _
  have hb : 0 ≤ a := norm_nonneg _
  have hg : shapeInfo.curvature/2 * a^2 ≤ B :=
    fit_growth shapeInfo (shapes f) z.2.2 x.2 hi.1.2
  have hval : (report f z).2 - value s i.1 i.2 x = L+B := by
    change -endCost z (bestEnds f z) - criterion J z.2.2 (bestShape f z) -
      (poleGain s i.1 i.2 x.1 - criterion J z.2.2 x.2) = _
    unfold L B
    ring
  have hu : L+B ≤ η*(1+d+a^2) := hval ▸ hi.2
  have hlo : t ≤ d → t/4*d - η ≤ L := (hl.2.2 _ hi.1.1).1
  have hhi : d < t → -η ≤ L := (hl.2.2 _ hi.1.1).2
  obtain ⟨hd',ha'⟩ := ha d a L B hb hg
    (hu.trans (mul_le_mul_of_nonneg_right he (by positivity)))
    (fun h ↦ by linarith [hlo h]) (fun h ↦ by linarith [hhi h])
  change ‖(x,value s i.1 i.2 x) - report f z‖ < δ
  rw [Prod.norm_def,max_lt_iff,Prod.fst_sub,Prod.snd_sub,Prod.norm_def,max_lt_iff,
    norm_eq_abs,abs_sub_comm,hval]
  refine ⟨⟨hd'.trans_le (min_le_left _ _),ha'.trans_le (min_le_left _ _)⟩,abs_lt.mpr ?_⟩
  have hδ' : η ≤ δ/4 := min_le_right _ _
  have hd1 : d ≤ 1 := hd'.le.trans (min_le_right _ _)
  have ha1 := pow_le_one₀ hb (ha'.le.trans (show t ≤ 1 from min_le_right _ _)) (n := 2)
  constructor
  · linarith only [hhi hd',hg,mul_nonneg hc.le (sq_nonneg a),hδ',hδ]
  · linarith only [hu,hδ',hδ,mul_le_mul_of_nonneg_left (show 1+d+a^2 ≤ 3 by linarith) hη.le]

end Asymptotics.FKMLDouble
