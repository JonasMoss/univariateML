module

public import Asymptotics.Families.FKMLContactFastGain
public import Asymptotics.Families.FKMLContactVectorRatio
import all Asymptotics.Families.FKMLContactLocationGain
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Global FKML maximizers with a critical or fractional opposite shape

The optimized total and the retreated total differ by a vanishing
amount for every mask. The contact spacing appears only with a free
location or scale. The opposite endpoint is unchanged by the retreat.

## Deviations
Single left contact in canonical units, measurable maximizers and
correct holds. The comparison is uniform on the stated bounded windows
for the two regular coordinates and the faster endpoint displacement.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold
namespace Asymptotics.FKMLContact

open Asymptotics.FKMLContact.Vector (active anchor witness witness_bound)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {t B ε : ℝ} {Q : ℕ → Ω → Chart} {f : Free}

def spacingGain (t : ℝ) (f : Free) (n : ℕ) (w : Ω) :=
  if active f then spacing s t n w / 2 else 0

omit [IsProbabilityMeasure P] in
private theorem anchor_measurable (ht : t ∈ Ico (-1:ℝ) 1) (f : Free) (n : ℕ) :
    AEMeasurable (fun w ↦ shiftGain s t (anchor s t f n w) n w) P := by
  let M := fun n w ↦ shifted t (anchor s t f n w)
  have hm (n) : AEMeasurable (M n) P := by
    have hh := aemeasurable_sampleMin (leftGaps s 1 t) n
    unfold M shifted anchor fixedEdge
    cases active f <;> simp only [Bool.false_eq_true,ite_false,ite_true] <;> fun_prop
  apply (sampleGain_measurable s (trueParam 1 t) hm n).congr
  apply ae_of_all
  intro w
  have h₁ : M n w ∈ domain := (shifted_mem ht _).1
  have h₂ := (truth_mem (show t ∈ Icc (-1:ℝ) 1 from ⟨ht.1,ht.2.le⟩) f).1
  unfold sampleGain shiftGain
  refine Finset.sum_congr rfl fun j _ ↦ ?_
  simp only [logValue,mem_prod,mem_univ,true_and,h₁,h₂,ite_true,true_gap one_pos]
  rfl

theorem anchor_gain (ht : t ∈ Ico (-1:ℝ) 1) (f : Free) (hε : 0 < ε) :
    ∀ᶠ i in highProbability P,
      |shiftGain s t (anchor s t f i.1 i.2) i.1 i.2 - spacingGain s t f i.1 i.2| ≤ ε := by
  let := isProbabilityMeasure_expMeasure (by norm_num : 0 < (1/2:ℝ))
  have hg := gap_limit s (show t ∈ Icc (-1:ℝ) 1 from ⟨ht.1,ht.2.le⟩)
  apply highProbability_of_bounded (boundedInProbability_of_limit hg)
  intro R hR
  apply highProbability_of_ae_imp (fixed_nonneg s ht)
  · intro n
    have hS : AEMeasurable (spacingGain s t f n) P := by
      unfold spacingGain spacing
      have hh := aemeasurable_sampleMin (leftGaps s 1 t) n
      cases active f <;> simp only [Bool.false_eq_true,ite_false,ite_true] <;> fun_prop
    simp only [imp_iff_not_or,ofPred_or]
    exact (nullMeasurableSet_le (hg.forall_aemeasurable n).norm aemeasurable_const).compl.union
      (nullMeasurableSet_le ((anchor_measurable s ht f n).sub hS).norm aemeasurable_const)
  filter_upwards [shift_window s ht hR (show 0 < ε/2/R by positivity)] with w hw
  filter_upwards [hw,margin_cost_small.eventually (ge_mem_nhds (half_pos hε)),
    eventually_gt_atTop 0] with n hw hcost hn hm hR'
  let m := anchor s t f n w
  let M := sampleMin (leftGaps s 1 t) n w
  have hn' : (0:ℝ) < n := by positivity
  have hm' : m ∈ Icc 0 M := by
    have he : fixedEdge s t n w ≤ M := sub_le_self _ (margin_mem hn).1.le
    unfold m anchor
    split
    · exact ⟨hm,he⟩
    exact ⟨le_rfl,hm.trans he⟩
  have hnm := mul_le_mul_of_nonneg_left hm'.2 hn'.le
  have h₁ := hw m hm' (hnm.trans ((le_abs_self _).trans hR'))
  rw [mul_div_cancel₀ _ hR.ne',abs_le] at h₁
  have h₂ : (n:ℝ)*margin n ≤ ε/2 := by
    apply le_trans _ hcost
    unfold marginCost
    apply mul_le_mul_of_nonneg_left _ hn'.le
    nlinarith [mul_nonneg (margin_mem hn).1.le (abs_nonneg (log (margin n))),(margin_mem hn).1]
  unfold m anchor at h₁ hnm
  unfold spacingGain spacing anchor
  rw [abs_le]
  cases h : active f <;>
    simp only [h,ite_true,Bool.false_eq_true,ite_false,fixedEdge,M] at h₁ hnm ⊢ <;>
    constructor <;> linarith only [h₁,hnm,h₂,hε]

def fittedPair (t : ℝ) (f : Free) (Q : ℕ → Ω → Chart) (n : ℕ) (w : Ω) :=
  let y := witness s t f n w (Q n w)
  refPair t n y.2.1 y.1.2

def fittedPole (t : ℝ) (Q : ℕ → Ω → Chart) (n : ℕ) (w : Ω) :=
  poleGain s t n w (bothShift t (Q n w))

def fittedGaussian (t : ℝ) (f : Free) (Q : ℕ → Ω → Chart) (n : ℕ) (w : Ω) :=
  Both.gain t (normalizedScore s (FKMLJoint.score 1 t) n w) (fittedPair s t f Q n w)

theorem fit_open (ht : t ∈ Ico (1/2:ℝ) 1)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : GlobalFit s t f Q) :
    ∀ᶠ i in highProbability P, openAt s t i.1 i.2 (bothShift t (Q i.1 i.2)) := by
  have ht0 : 0 < t := by linarith [ht.1]
  have ht' : t ∈ Icc (-1:ℝ) 1 := ⟨by linarith,ht.2.le⟩
  have hc := highProbability_tendsto (tendstoInMeasure_of_tendsto_ae
    (fun n ↦ (hm n).aestronglyMeasurable) (fit_tendsto s ht' h))
  have hb : Tendsto (fun i ↦ (Q i.1 i.2).2.2) (highProbability P) (𝓝 t) :=
    hc.snd_nhds.snd_nhds
  have hfit : ∀ᶠ i in highProbability P, (∀ j, s.obs j i.2 ∈ Ioo (0:ℝ) 1) ∧
      Q i.1 i.2 ∈ domain ∧ viable s t i.1 i.2 (Q i.1 i.2) := by
    apply highProbability_of_ae
    filter_upwards [eventually_ge_atTop 3] with n hn
    filter_upwards [h,sample_interior s] with w hh hp
    exact ⟨hp,(hh n hn).1.1,fit_positive s ht' (hh n hn).1 (hh n hn).2⟩
  filter_upwards [hb.eventually (Ioo_mem_nhds ht0 ht.2),hfit] with i hfar hh
  let y := Q i.1 i.2
  apply (span_open_iff s ht0 hh.1).mpr
  intro j hj
  have hside : side y.1.2 y.2.2 ((leftGaps s 1 t).obs j i.2-y.1.1) :=
    ((density_pos_iff hh.2.1).mp (hh.2.2 j hj)).2
  change t*((leftGaps s 1 t).obs j i.2-1) < 1+bothShift t y
  rcases hside with h0|h1|h2
  · exact (hfar.1.not_ge h0).elim
  · unfold bothShift
    linarith only [mul_lt_mul_of_pos_left h1 ht0]
  exact (hfar.2.ne h2.2).elim

set_option maxHeartbeats 1200000 in
theorem fast_comparison (ht : t ∈ Ico (1/2:ℝ) 1)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : GlobalFit s t f Q)
    (hB : 0 < B) (hε : 0 < ε) :
    ∀ᶠ i in highProbability P,
      let n := i.1
      let w := i.2
      let y := witness s t f n w (Q n w)
      |y.1.2-1|+|y.2.1-1| ≤ B/√(n:ℝ) →
      |bothShift t (Q n w)| ≤ B/profileRate t n →
      |gapGain s t Q n w -
        (spacingGain s t f n w + fittedPole s t Q n w + fittedGaussian s t f Q n w)| ≤
        ε*(1+|fittedPole s t Q n w|) := by
  let := isProbabilityMeasure_expMeasure (by norm_num : 0 < (1/2:ℝ))
  have ht' : t ∈ Ico (-1:ℝ) 1 := ⟨by linarith [ht.1],ht.2⟩
  have hg := gap_limit s (show t ∈ Icc (-1:ℝ) 1 from ⟨ht'.1,ht'.2.le⟩)
  apply highProbability_of_bounded (boundedInProbability_of_limit hg)
  intro R hR
  let η := ε/3
  have hη : 0 < η := by unfold η; positivity
  have hp : ∀ᶠ i in highProbability P, (∀ j, s.obs j i.2 ∈ Ioo (0:ℝ) 1) ∧
      Q i.1 i.2 ∈ holds t f ∧ (active f = false → (Q i.1 i.2).2.1 = 1) := by
    have hi : ∀ᵐ w ∂P, ∀ n ≥ 3, active f = false → (Q n w).2.1 = 1 := by
      by_cases ha : active f = false
      · filter_upwards [Vector.inactive_shape s ht' h ha] with w hw n hn _ using hw n hn
      exact ae_of_all _ fun _ _ _ he ↦ (ha he).elim
    apply highProbability_of_ae
    filter_upwards [eventually_ge_atTop 3] with n hn
    filter_upwards [sample_interior s,h,hi] with w hp hh hi
    exact ⟨hp,(hh n hn).1,hi n hn⟩
  filter_upwards [hp,witness_bound s ht' hm h,witness_total s ht' hm h,anchor_gain s ht' f hη,
    fit_open s ht hm h,fast_window s ht (show 0 < B+R by positivity) hη,
    highProbability_atTop P (margin_cost_small.eventually (ge_mem_nhds hη)),
    highProbability_atTop P (eventually_gt_atTop 0),fixed_nonneg s ht',highProbability_atTop P (profileRate_pos t)]
    with i hp hy hc hs ho hw hmarg hn hm₀ hpr hR'
  intro n w y hb hH
  let e := anchor s t f n w
  let q := Q n w
  obtain ⟨hmem,_,ha,he,hphys,hslow,_,_⟩ := hy
  change y.1 = q.1 at hphys
  change y.2.2 = q.2.2 at hslow
  have he' : e ∈ Icc 0 (fixedEdge s t n w) := by
    unfold e anchor
    split
    · exact ⟨hm₀,le_rfl⟩
    exact ⟨le_rfl,hm₀⟩
  have heq : e = fixedEdge s t n w ∨ (e = 0 ∧ y.2.1 = 1 ∧ y.1.2 = 1) := by
    cases hact : active f with
    | true => exact .inl (by simp [e,anchor,hact])
    | false =>
      have hscale : f.scale = false := (Bool.or_eq_false_iff.mp hact).2
      refine .inr ⟨by simp [e,anchor,hact],?_,?_⟩
      · simp only [y,witness,hact,Bool.false_eq_true,ite_false]
        exact hp.2.2 hact
      rw [hphys]
      exact hp.2.1.2.2.1 hscale
  have hn' : 0 < (n:ℝ) := Nat.cast_pos.mpr hn
  have hne : e ≤ R/n := by
    apply he'.2.trans
    apply (sub_le_self _ (margin_mem hn).1.le).trans
    rw [le_div_iff₀' hn']
    exact (le_abs_self _).trans hR'
  have hne' : e ≤ R/√(n:ℝ) :=
    hne.trans (div_le_div_of_nonneg_left hR.le (sqrt_pos.mpr hn')
      (by
        have h₁ : 1 ≤ (n:ℝ) := by exact_mod_cast (show 1 ≤ n from hn)
        exact sqrt_le_iff.mpr ⟨hn'.le,by nlinarith⟩))
  have hsb : |e|+|y.1.2-1|+|y.2.1-1| ≤ (B+R)/√(n:ℝ) := by
    rw [abs_of_nonneg he'.1,add_div]
    linarith only [hb,hne']
  have h₁ := hw e he' (hne.trans (div_le_div_of_nonneg_right (by linarith) hn'.le))
    y.2.1 ⟨ha,hmem.1.2.1.2⟩ y.1.2 (bothShift t q) heq hsb
    (hH.trans (div_le_div_of_nonneg_right (by linarith) hpr.le)) ho
  have hrec := both_recovers (by linarith [ht.1] : 0 < t) (show 0 < y.1.2 from hmem.1.1)
  have he'' : bothShift t y = bothShift t q := by simp only [bothShift,hphys,hslow]
  change edge y = e at he
  rw [he,he''] at hrec
  rw [hrec] at h₁
  have h₂ : gapGain s t Q n w = realTotal s t n w q - realTotal s t n w (trueParam 1 t) := by
    unfold q
    rw [gapGain,realTotal,realTotal,← Finset.sum_sub_distrib]
    refine Finset.sum_congr rfl fun j _ ↦ ?_
    have hobs : ∀ j, s.obs j w ∈ Ioo (0:ℝ) 1 := hp.1
    simp [leftGaps,inside,(hobs j).1,(hobs j).2]
  change |realTotal s t n w q - realTotal s t n w y| ≤ marginCost n at hc
  change |shiftGain s t e n w - spacingGain s t f n w| ≤ η at hs
  change |realTotal s t n w y - realTotal s t n w (trueParam 1 t) -
    (shiftGain s t e n w + fittedPole s t Q n w + fittedGaussian s t f Q n w)| ≤
    η*(1+|fittedPole s t Q n w|) at h₁
  change marginCost n ≤ η at hmarg
  have hη' : ε = 3*η := by unfold η; ring
  rw [hη',abs_le]
  rw [abs_le] at hc hs h₁
  constructor <;> linarith only [hc,hs,h₁,h₂,hmarg,mul_nonneg hη.le
    (abs_nonneg (fittedPole s t Q n w))]

open Asymptotics.FKMLMixed (orient MultiFit)

/-- The same canonical sample is used for all restrictions of a physical fit. -/
theorem physical_window (d : Bool) {q : Chart} (hq : q ∈ domain)
    (ha : (orient d q).2.1 = 1) (ht : (orient d q).2.2 ∈ Ico (1/2:ℝ) 1)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : MultiFit s hq d f Q) :
    let u := sideSample s d
    let t := (orient d q).2.2
    ∃ M : ℕ → Ω → Chart, (∀ n, AEMeasurable (M n) P) ∧ GlobalFit u t f M ∧
      ∀ B > (0:ℝ), ∀ ε > (0:ℝ), ∀ᶠ i in highProbability P,
        let n := i.1
        let w := i.2
        let y := witness u t f n w (M n w)
        |y.1.2-1|+|y.2.1-1| ≤ B/√(n:ℝ) →
        |bothShift t (M n w)| ≤ B/profileRate t n →
        |sampleGain s q Q n w -
          (spacingGain u t f n w + fittedPole u t M n w + fittedGaussian u t f M n w)| ≤
          ε*(1+|fittedPole u t M n w|) := by
  intro u t
  obtain ⟨M,hM,hfit,he⟩ := contact_choice s d hq ha ⟨by linarith [ht.1],ht.2⟩ hm h
  refine ⟨M,hM,hfit,?_⟩
  intro B hB ε hε
  have he' : ∀ᶠ i in highProbability P, 3 ≤ i.1 → sampleGain s q Q i.1 i.2 = gapGain u t M i.1 i.2 := by
    apply highProbability_of_ae_imp (Eventually.of_forall fun _ ↦ True.intro)
    · intro n
      by_cases hn : 3 ≤ n
      · have hmeas : AEMeasurable (gapGain u t M n) P := by
          apply (sampleGain_measurable u (trueParam 1 t) hM n).congr
          filter_upwards [hfit] with w hw
          have h₁ : M n w ∈ domain := (hw n hn).1.1
          have h₂ := (truth_mem (show t ∈ Icc (-1:ℝ) 1 from
            ⟨by unfold t; linarith [ht.1],ht.2.le⟩) f).1
          unfold sampleGain gapGain
          refine Finset.sum_congr rfl fun j _ ↦ ?_
          simp only [logValue,mem_prod,mem_univ,true_and,h₁,h₂,ite_true,true_gap one_pos]
        simp only [hn,true_implies]
        exact nullMeasurableSet_eq_fun (sampleGain_measurable s q hm n) hmeas
      · simp [hn]
    filter_upwards [he] with w he
    filter_upwards [he] with n hn _ _ using hn
  filter_upwards [fast_comparison u ht hM hfit hB hε,he',highProbability_atTop P (eventually_ge_atTop 3)] with i hi he hn
  dsimp only
  rw [he hn]
  exact hi

end Asymptotics.FKMLContact
