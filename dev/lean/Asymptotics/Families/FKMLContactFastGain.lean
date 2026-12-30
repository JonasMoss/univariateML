module

public import Asymptotics.Families.FKMLContactGaussianGain
public import Asymptotics.Families.FKMLContactTinyPole
public import Asymptotics.Families.FKMLContactRetreat
public import Asymptotics.Families.FKMLContactLocationGain
import all Asymptotics.Families.FKMLJointDerivative
import Mathlib.Tactic

set_option linter.style.header false

/-!
# A common likelihood expansion at a contact and a fast FKML endpoint

Return the opposite endpoint to its translated true value, then vary
both shapes while preserving this translated support. The resulting
Gaussian term uses the same two scores for every mask. At a fixed
location and scale the reference shapes are the truth.

## Deviations
Canonical units with the contact on the left. The opposite shape
ranges from one half up to but excluding one. This is a local uniform
comparison on bounded windows. The error is relative to the absolute
compensated log-gap objective plus one.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold
namespace Asymptotics.FKMLContact

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (s : IIDSample P unitLaw) {t B ε : ℝ}

def refShape (t a r : ℝ) := farShape t 0 0 a r

def refPair (t : ℝ) (n : ℕ) (a r : ℝ) : FKMLJoint.Pair :=
  (√(n:ℝ)*(a-1), √(n:ℝ)*(refShape t a r-t))

theorem far_translated (t e a r : ℝ) : farShape t e (t*e) a r = refShape t a r := by
  unfold refShape farShape
  congr 1
  ring

theorem translated_truth (t e : ℝ) : bothChart t e (t*e) 1 1 = shifted t e := by
  simp [bothChart,shifted,farShape,add_comm]

private theorem total_at {n : ℕ} {w : Ω} {a r : ℝ} (ht : 0 < t)
    (ha : 0 < a) (hr : 0 < r) (hb : 0 < refShape t a r) :
    let e := fixedEdge s t n w
    fullTotal s t n w (t*e) a (refShape t a r) =
      realTotal s t n w (bothChart t e (t*e) a r) := by
  intro e
  let b := refShape t a r
  have hd : 1-t*(r/a-1) = t*r/b := by
    simp only [b,refShape,farShape,add_zero,zero_add,div_div_eq_mul_div,
      mul_div_cancel_left₀ _ (mul_pos ht hr).ne']
  have hS : fullScale t e (t*e) a b = r := by
    rw [fullScale,div_eq_iff (by change 0 < b at hb; positivity)]
    change 0 < b at hb
    field_simp at hd ⊢
    linarith only [hd]
  unfold fullTotal bothTotal
  rw [hS]

variable [IsProbabilityMeasure P]

private theorem shape_reference (ht : t ∈ Ico (1/2:ℝ) 1) (hB : 0 < B) (hε : 0 < ε) :
    ∀ᶠ i in highProbability P,
      let n := i.1
      let w := i.2
      ∀ e a r : ℝ, e = fixedEdge s t n w ∨ (e = 0 ∧ a = 1 ∧ r = 1) →
      a ∈ Icc (1/2:ℝ) 1 → |e|+|r-1|+|a-1| ≤ B/√(n:ℝ) →
      |realTotal s t n w (bothChart t e (t*e) a r) - realTotal s t n w (shifted t e) -
        Both.gain t (normalizedScore s (FKMLJoint.score 1 t) n w) (refPair t n a r)| ≤ ε := by
  obtain ⟨δ,hδ,hgeo⟩ := both_geometry ht
  have hs : Tendsto (fun n : ℕ ↦ B/√(n:ℝ)) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop (tendsto_sqrt_atTop.comp (tendsto_natCast_atTop_atTop (R:=ℝ)))
  filter_upwards [Both.shape_window s ht (show 0 < 32*B by positivity) hε,
    highProbability_atTop P (hs.eventually (ge_mem_nhds hδ)),
    highProbability_atTop P (eventually_gt_atTop 0)] with i hw hd hn
  intro n w e a r he ha hb
  rcases he with he|⟨rfl,rfl,rfl⟩
  · subst e
    let e := fixedEdge s t n w
    have ht' : 0 < t := by linarith [ht.1]
    have h : |(0:ℝ)|+|0|+|r-1|+|a-1| ≤ B/√(n:ℝ) := by
      rw [abs_zero]; linarith only [hb,abs_nonneg (fixedEdge s t n w)]
    obtain ⟨h₁,_,h₂,_,_,h₃⟩ := hgeo a r 0 0 (h.trans hd)
    have hsn : 0 < √(n:ℝ) := sqrt_pos.mpr (Nat.cast_pos.mpr hn)
    have hpair : ‖refPair t n a r‖ ≤ 32*B := by
      simp only [refPair,Prod.norm_def,max_le_iff,norm_eq_abs,abs_mul,abs_of_pos hsn]
      rw [← le_div_iff₀' hsn,← le_div_iff₀' hsn,mul_div_assoc]
      exact ⟨by linarith only [h,abs_nonneg (r-1),abs_nonneg (0:ℝ),abs_nonneg (a-1)],h₂.trans
        (mul_le_mul_of_nonneg_left h (by norm_num))⟩
    have hbase := hw a (refShape t a r) ha.2 hpair
    have hx : refShape t 1 1 = t := by simp [refShape,farShape]
    have htrue := total_at s (n:=n) (w:=w) ht' one_pos one_pos (by rw [hx]; exact ht')
    dsimp only at htrue
    rw [hx,translated_truth] at htrue
    rw [total_at s ht' (by linarith [ha.1]) (by linarith [h₃.1])
      (by unfold refShape; linarith [h₁.1]),htrue] at hbase
    exact hbase
  rw [translated_truth]
  simp [refPair,refShape,farShape,Both.gain,FKMLJoint.project,hε.le]

theorem fast_window (ht : t ∈ Ico (1/2:ℝ) 1) (hB : 0 < B) (hε : 0 < ε) :
    ∀ᶠ i in highProbability P,
      let n := i.1
      let w := i.2
      ∀ e ∈ Icc 0 (fixedEdge s t n w), e ≤ B/n →
      ∀ a ∈ Icc (1/2:ℝ) 1, ∀ r H : ℝ,
        (e = fixedEdge s t n w ∨ (e = 0 ∧ a = 1 ∧ r = 1)) →
        |e|+|r-1|+|a-1| ≤ B/√(n:ℝ) → |H| ≤ B/profileRate t n →
        openAt s t n w H →
        |(realTotal s t n w (bothChart t e H a r) - realTotal s t n w (trueParam 1 t)) -
          (shiftGain s t e n w + poleGain s t n w H +
          Both.gain t (normalizedScore s (FKMLJoint.score 1 t) n w) (refPair t n a r))| ≤
          ε*(1+|poleGain s t n w H|) := by
  let η := min 1 (ε/5)
  have hη : 0 < η := by unfold η; positivity
  have hη' : 5*η ≤ ε := by linarith [show η ≤ ε/5 from min_le_right _ _]
  have hp : ∀ᶠ i in highProbability P, ∀ j, s.obs j i.2 ∈ Ioo (0:ℝ) 1 :=
    highProbability_of_ae (Eventually.of_forall fun _ ↦ sample_interior s)
  filter_upwards [hp,shape_reference s ht hB hη,pole_window s ht hB hη,
    tiny_pole s ht hB hη,highProbability_atTop P (profileRate_pos t),
    highProbability_atTop P ((profileRate_sublinear ht).eventually (ge_mem_nhds one_pos)),
    highProbability_atTop P (eventually_gt_atTop 0)]
    with i hp hg hw htiny hr hs hn
  intro n w e he hne a ha r H hmask hb hH ho
  have hn' : (0:ℝ) < i.1 := Nat.cast_pos.mpr hn
  have ht0 : 0 < t := by linarith [ht.1]
  have hte : t*e ∈ Icc 0 (B/(n:ℝ)) :=
    ⟨mul_nonneg ht0.le he.1,(mul_le_of_le_one_left he.1 ht.2.le).trans hne⟩
  have hte' : |t*e| ≤ B/profileRate t n := by
    rw [abs_of_nonneg hte.1]
    apply hte.2.trans
    exact div_le_div_of_nonneg_left hB.le hr (by
      rw [div_le_iff₀ hn',one_mul] at hs; exact hs)
  have hopen : openAt s t n w (t*e) :=
    fun j hj ↦ (open_zero s ht0 hp j hj).trans_le (add_le_add_right hte.1 _)
  have h₁ := hw e he a ha r H hb hH ho
  have h₂ := hw e he a ha r (t*e) hb hte' hopen
  have h₃ := htiny (t*e) hte
  have h₄ := hg e a r hmask ha hb
  have h₅ : shiftGain s t e n w = realTotal s t n w (shifted t e) -
      realTotal s t n w (trueParam 1 t) := by
    rw [shiftGain,realTotal,realTotal,← Finset.sum_sub_distrib]
    refine Finset.sum_congr rfl fun j _ ↦ ?_
    change ∀ j, s.obs j w ∈ Ioo (0:ℝ) 1 at hp
    simp [leftGaps,inside,(hp j).1,(hp j).2]
  have h₆ := mul_le_mul_of_nonneg_left (h₃.trans (show η ≤ 1 from min_le_left _ _)) hη.le
  have h₇ := mul_le_mul_of_nonneg_right (show η ≤ ε by linarith)
    (abs_nonneg (poleGain s t n w H))
  change |poleGain s t n w (t*e)| ≤ η at h₃
  change η*|poleGain s t n w (t*e)| ≤ η*1 at h₆
  rw [abs_le] at h₁ h₂ h₃ h₄ ⊢
  constructor <;> linarith only [h₁,h₂,h₃,h₄,h₅,h₆,h₇,hη']

end Asymptotics.FKMLContact
