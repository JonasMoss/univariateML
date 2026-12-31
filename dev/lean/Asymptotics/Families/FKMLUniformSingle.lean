module

public import Asymptotics.Families.FKMLUniformRates
public import Asymptotics.Basic.PathwiseTransfer
import all Asymptotics.Families.FKMLUniform
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Joint MLE law for the centered uniform with one free shape

The sign convention uses inward errors on the two radii, scale and
shape shortfalls and twice the gain over truth. Distances are physical.

## Deviations
Correctly held center and opposite shape, fixed uniform truth, ideal
global maximizers almost surely eventually. The likelihood report is
totalized for invalid estimates before attainment.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory ProbabilityTheory Filter Topology
open Asymptotics.FKMLFractional Asymptotics.Threshold
namespace Asymptotics.FKMLGlobal.Uniform

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {m S : ℝ} (y : IIDSample P (Strong.law (param m S)))

def spacing (n : ℕ) (w : Ω) :=
  ((n:ℝ) * (sampleMin y n w - (m - S)),(n:ℝ) * (m + S - sampleMax y n w))

def pick (b : Bool) (e : ℝ × ℝ) := if b then e.2 else e.1

def singleLimit (b : Bool) (S : ℝ) (e : ℝ × ℝ) :=
  let a := min (pick b e) (pick (!b) e)
  let d := pick (!b) e
  (d,a,(d - a) / S,(a + d) / S)

open Classical in
def safe (q : Chart) : Chart := if q ∈ domain then q else param 0 1

/-- n times the scale, free radius and free shape shortfalls, then twice
the total log likelihood gain over the true uniform. -/
def report (b : Bool) (q : ℕ → Ω → Chart) (n : ℕ) (w : Ω) :=
  ((n:ℝ) * (S - (q n w).1.2),(n:ℝ) * (S - reach b (q n w)),
    (n:ℝ) * (1 - shape b (q n w)),2 * gain y S n w (safe (q n w)))

omit [IsProbabilityMeasure P] in
private theorem picked (b : Bool) (n : ℕ) (w : Ω) :
    pick b (spacing y n w) = (n:ℝ) * (S - radius y m b n w) := by
  cases b <;> simp only [pick,spacing,radius,Bool.false_eq_true,ite_false,ite_true] <;> ring

private theorem shape_cont (b : Bool) : Continuous (shape b) := by
  unfold shape; cases b <;> simp only [ Bool.false_eq_true,ite_false,ite_true] <;> fun_prop

private theorem pick_cont (b : Bool) : Continuous (pick b) := by
  unfold pick; cases b <;> simp only [ Bool.false_eq_true,ite_false,ite_true] <;> fun_prop

private theorem path (b : Bool) (hS : 0 < S) (q : ℕ → Ω → Chart)
    (hf : ∀ᵐ w ∂P, ∀ᶠ n in atTop, q n w ∈ single b m ∧
      IsMaxOn (extendedTotal y logE n w) (single b m) (q n w)) :
    ∀ᵐ w ∂P, ∀ N : ℕ → ℕ, StrictMono N → ∀ e,
      Tendsto (fun j ↦ spacing y (N j) w) atTop (𝓝 e) →
      Tendsto (fun j ↦ report y b q (N j) w) atTop (𝓝 (singleLimit b S e)) := by
  have ht : param m S ∈ single b m := by
    refine ⟨mem m hS,⟨rfl,trivial⟩,?_,?_⟩ <;> unfold mask <;> split <;> simp [allowed,param]
  filter_upwards [regular_sample y b hS,hf,Strong.consistent (mem m hS) y]
    with w hw hfit hcon N hN e he
  obtain ⟨hx,hD,hE⟩ := hw
  have hq := hcon (fun n ↦ q n w) (fun _ ↦ 0) tendsto_const_nhds (by
    filter_upwards [hfit] with n hn
    exact ⟨hn.1.1,by simpa using isMaxOn_iff.mp hn.2 _ ht⟩)
  have hn := hN.tendsto_atTop
  let z (j : ℕ) := q (N j) w
  let r (j : ℕ) := radius y m (!b) (N j) w
  let M (j : ℕ) := max (radius y m b (N j) w) (r j)
  let s (j : ℕ) := (z j).1.2
  let L (j : ℕ) := reach b (z j)
  let G (j : ℕ) := gain y S (N j) w (z j)
  let A := min (pick b e) (pick (!b) e)
  let B := pick (!b) e
  have hn' : Tendsto (fun j ↦ (N j : ℝ)) atTop atTop := tendsto_natCast_atTop_atTop.comp hn
  have hz : Tendsto z atTop (𝓝 (param m S)) := hq.comp hn
  have hs : Tendsto s atTop (𝓝 S) := (continuous_fst.snd.tendsto _).comp hz
  have ha : Tendsto (fun j ↦ shape b (z j)) atTop (𝓝 1) := by
    simpa only [show shape b (param m S) = 1 by cases b <;> rfl] using!
      ((shape_cont b).tendsto _).comp hz
  have hL : Tendsto L atTop (𝓝 S) := by simpa only [div_one] using! hs.div ha one_ne_zero
  have hB : Tendsto (fun j ↦ (N j:ℝ) * (S - r j)) atTop (𝓝 B) :=
    (((pick_cont (!b)).tendsto e).comp he).congr fun j ↦ picked y (!b) _ _
  have hA : Tendsto (fun j ↦ (N j:ℝ) * (S - M j)) atTop (𝓝 A) := by
    refine ((((pick_cont b).tendsto e).comp he).min hB).congr fun j ↦ ?_
    simp only [Function.comp_apply,picked,M,← mul_min_of_nonneg _ _ (Nat.cast_nonneg _)]
    congr 1
    rcases le_total (radius y m b (N j) w) (r j) with h|h
    · rw [max_eq_right h,min_eq_right (by linarith)]
    rw [max_eq_left h,min_eq_left (by linarith)]
  have hr : Tendsto r atTop (𝓝 S) := by
    have h := (tendsto_const_nhds (x := S)).sub (hB.div_atTop hn')
    rw [sub_zero] at h
    refine h.congr' ?_
    filter_upwards [hn'.eventually (eventually_gt_atTop 0)] with j hj
    rw [mul_div_cancel_left₀ _ hj.ne',sub_sub_cancel]
  have hvalid := (hn.eventually hfit).and (hn.eventually (eventually_gt_atTop 0))
  have H := pin (G := G) (E := fun j d ↦ empiricalMean y (err b m S d) (N j) w)
    hS hn' hA hB (.of_forall fun _ ↦ le_max_right _ _) (hD.comp hn) (hE N hn)
    (by
      filter_upwards [hvalid,hr.eventually (lt_mem_nhds hS)] with j hj hrj l c hl hc hmc
      exact lower y hj.2 hS hrj hl hx hc
        ((add_le_add_left (le_max_left _ _) _).trans hmc) le_rfl hj.1.1 hj.1.2)
    hs hL (by
      filter_upwards [hvalid,ha.eventually (lt_mem_nhds zero_lt_one)] with j hj haj
      obtain ⟨⟨hk,hm⟩,hnj⟩ := hj
      have hp := (compare_gain y (S := S) hk hm ht (fun i ↦
        (pos hS).mpr ⟨(hx i).1.le,(hx i).2.le⟩)).1
      obtain ⟨h1,h2⟩ := radii y hnj hk haj hp
      obtain ⟨h3,h4⟩ := represent hk haj
      refine ⟨h1,h2,?_⟩
      have h5 : Positive y (N j) w (fit b m (s j) (L j)) := h4 ▸ hp
      exact (congrArg (gain y S (N j) w) h4).trans_le (upper y hnj hS hk.1.1 h3 hx h5))
  obtain ⟨h1,h2,h3⟩ := H
  have h4 : Tendsto (fun j ↦ (N j:ℝ) * (1 - shape b (z j))) atTop (𝓝 ((B - A) / S)) := by
    refine ((h1.sub h2).div hL hS.ne').congr' ?_
    filter_upwards [hs.eventually (lt_mem_nhds hS),ha.eventually (lt_mem_nhds zero_lt_one)]
      with j hsj haj
    change 0 < (z j).1.2 at hsj
    simp only [Pi.div_apply,s,L,reach]
    field_simp
    ring
  have h5 : Tendsto (fun j ↦ 2 * gain y S (N j) w (safe (z j))) atTop (𝓝 ((A + B) / S)) := by
    rw [show (A + B) / S = 2 * ((A + B) / (2 * S)) by ring]
    refine (h3.const_mul 2).congr' ?_
    filter_upwards [hvalid] with j hj
    rw [safe,ite_eq_left (show z j ∈ domain from hj.1.1.1)]
  exact h1.prodMk_nhds (h2.prodMk_nhds (h4.prodMk_nhds h5))

omit [IsProbabilityMeasure P] in
private theorem report_meas (b : Bool) (q : ℕ → Ω → Chart) (hq : ∀ n, Measurable (q n))
    (n : ℕ) : AEMeasurable (report y b q n) P := by
  classical
  have hdom : MeasurableSet domain := by
    obtain ⟨U,Z,hu,hz,he⟩ := domain_locallyClosed
    rw [he]
    exact hu.measurableSet.inter hz.measurableSet
  have hm : Measurable safe := Measurable.ite hdom
    measurable_id measurable_const
  have hmem (v : Chart) : safe v ∈ domain := by
    unfold safe
    split
    · assumption
    exact mem 0 one_pos
  let z := fun w ↦ (⟨safe (q n w),hmem _⟩ : domain)
  have hz : Measurable z := (hm.comp (hq n)).subtype_mk
  have hd : Measurable (fun p : ℝ × domain ↦ density p.1 p.2.val) := by
    apply UpperSemicontinuous.measurable
    apply upperSemicontinuousOn_univ_iff.mp
    exact density_usc.comp (g := fun p : ℝ × domain ↦ (p.1,p.2.val))
      (by fun_prop) (fun p _ ↦ ⟨trivial,p.2.property⟩)
  have hp : AEMeasurable (fun w ↦ ∏ i : Fin n, density (y.obs i w) (safe (q n w))) P :=
    Finset.aemeasurable_fun_prod _ fun i _ ↦
      hd.comp_aemeasurable ((y.law i).aemeasurable.prodMk hz.aemeasurable)
  have ha := (shape_cont b).measurable.comp (hq n)
  have hl : Measurable (fun w ↦ reach b (q n w)) := (hq n).fst.snd.div ha
  exact (aemeasurable_const.mul (aemeasurable_const.sub (hq n).fst.snd.aemeasurable)).prodMk
    ((aemeasurable_const.mul (aemeasurable_const.sub hl.aemeasurable)).prodMk
      ((aemeasurable_const.mul (aemeasurable_const.sub ha.aemeasurable)).prodMk
        (aemeasurable_const.mul ((Real.measurable_log.comp_aemeasurable hp).add_const _))))

/-- Joint law for every measurable, almost surely eventually maximizing sequence.
The two input spacings are independent exponentials of rate 1 / (2S). -/
theorem single_law (b : Bool) (hS : 0 < S) (q : ℕ → Ω → Chart)
    (hq : ∀ n, Measurable (q n))
    (hf : ∀ᵐ w ∂P, ∀ᶠ n in atTop, q n w ∈ single b m ∧
      IsMaxOn (extendedTotal y logE n w) (single b m) (q n w)) :
    let := isProbabilityMeasure_expMeasure (one_div_pos.mpr (show 0 < 2 * S by positivity))
    TendstoInDistribution (report y b q) atTop (singleLimit b S) (fun _ ↦ P)
      ((expMeasure (1 / (2 * S))).prod (expMeasure (1 / (2 * S)))) := by
  let := isProbabilityMeasure_expMeasure (one_div_pos.mpr (show 0 < 2 * S by positivity))
  have hx := spacings y hS rfl
  have hm (n) : AEMeasurable (spacing y n) P := hx.forall_aemeasurable n
  have ha := report_meas y b q hq
  let X := fun n ↦ (hm n).mk (spacing y n)
  let Y := fun n ↦ (ha n).mk (report y b q n)
  have hx' := hx.congr (fun n ↦ (hm n).ae_eq_mk) (ae_of_all _ fun _ ↦ rfl)
  have hc : Continuous (singleLimit b S) := by
    have h1 := pick_cont b
    have h2 := pick_cont (!b)
    unfold singleLimit
    fun_prop
  have h : TendstoInDistribution Y atTop (singleLimit b S ∘ id) (fun _ ↦ P)
      ((expMeasure (1 / (2 * S))).prod (expMeasure (1 / (2 * S)))) := by
    refine limit_of_pathwise_subsequences hc hx' (fun n ↦ (hm n).measurable_mk)
      (fun n ↦ (ha n).measurable_mk) ?_
    filter_upwards [path y b hS q hf,ae_all_iff.mpr (fun n ↦ (hm n).ae_eq_mk),
      ae_all_iff.mpr (fun n ↦ (ha n).ae_eq_mk)] with w hw hX hY N hn e he
    exact (hw N hn e (he.congr fun j ↦ (hX _).symm)).congr fun j ↦ hY _
  exact h.congr (fun n ↦ (ha n).ae_eq_mk.symm) (ae_of_all _ fun _ ↦ rfl)

theorem exists_single_mle (b : Bool) (hS : 0 < S) :
    let := isProbabilityMeasure_expMeasure (one_div_pos.mpr (show 0 < 2 * S by positivity))
    ∃ q : EstimatorSequence Ω Chart,
      (∀ᵐ w ∂P, ∀ n ≥ 3, q.estimate n w ∈ single b m ∧
        IsMaxOn (extendedTotal y logE n w) (single b m) (q.estimate n w)) ∧
      TendstoInDistribution (report y b q.estimate) atTop (singleLimit b S) (fun _ ↦ P)
        ((expMeasure (1 / (2 * S))).prod (expMeasure (1 / (2 * S)))) := by
  obtain ⟨q,hq,_⟩ := exists_centered_mle y hS (fun j ↦ j == b)
  refine ⟨q,hq.mono (fun _ h ↦ h.1),single_law y b hS _ q.measurable_estimate ?_⟩
  filter_upwards [hq] with w hw
  exact (eventually_ge_atTop 3).mono fun _ hn ↦ hw.1 _ hn

end Asymptotics.FKMLGlobal.Uniform
