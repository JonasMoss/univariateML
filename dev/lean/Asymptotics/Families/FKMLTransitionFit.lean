module

public import Asymptotics.Families.FKMLTransitionSeparation
import all Asymptotics.Families.FKMLTransitionCandidate
import Asymptotics.Families.FKMLRegularWindow
import Asymptotics.Families.FKMLStrongSelection
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-! # Recovering critical–fractional trial coordinates from held global fits

Issue #142. Work in true left gap units with the critical endpoint first.
-/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory Real
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint Asymptotics.Face
open Asymptotics.FKMLGlobal Asymptotics.Endpoint
namespace Asymptotics.FKMLTransition

local notation "c" => (1/2 : ℝ)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (s : IIDSample P unitLaw) {t : ℝ} {f : Free} (ht : t ∈ Ioo c 1)
    (hf : FKMLDouble.twoFree f) {n : ℕ} {w : Ω} {q : Chart}

def coords (n : ℕ) (q : Chart) : Coordinates :=
  ((physicalCoords t n q).1, √(n:ℝ) • ((encode t q).2 - liftShape ht hf (encode t q).1))

theorem coords_mem (n : ℕ) (hq : q ∈ holds t f) (hl : 0 < q.2.1) (hr : 0 < q.2.2) :
    (coords ht hf n q).2 ∈ shapes t f := by
  have ht0 : 0 < t := by linarith [ht.1]
  have h := encode_mem ht0 hq hl hr
  have he : ((encode t q).1,liftShape ht hf (encode t q).1) ∈ directions t f :=
    (section_exists ht0 hf).choose_spec _
  apply Submodule.smul_mem
  change (0,(encode t q).2-liftShape ht hf (encode t q).1) ∈ directions t f
  simpa only [Prod.mk_sub_mk,sub_self] using (directions t f).sub_mem
    (show ((encode t q).1,(encode t q).2) ∈ directions t f from h) he

theorem trial_coords (hn : 1 < n) (hs : 0 < q.1.2) (hl : 0 < q.2.1) (hr : 0 < q.2.2) :
    trial ht hf n (coords ht hf n q) = q := by
  have ha : 0 < √(n:ℝ) := by positivity
  have hb : 0 < √(log (n:ℝ)) := sqrt_pos.mpr (log_pos (by exact_mod_cast hn))
  have he : correction (rates t n) (coords ht hf n q) = √(n:ℝ) • (encode t q).1 := by
    apply Prod.ext <;> simp only [correction,rates,FKMLDouble.rates,coords,physicalCoords,
      encode,criticalRate,sqrt_mul (by positivity : 0 ≤ (n:ℝ)),Prod.smul_fst,Prod.smul_snd,
      smul_eq_mul] <;> field_simp
  have hu : assemble ht hf (rates t n) (coords ht hf n q) = encode t q := by
    rw [assemble,he,map_smul]
    apply Prod.ext
    · exact inv_smul_smul₀ ha.ne' _
    change (√(n:ℝ))⁻¹ • (√(n:ℝ) • ((encode t q).2 - liftShape ht hf (encode t q).1) + _) = _
    rw [← smul_add,sub_add_cancel,inv_smul_smul₀ ha.ne']
  rw [trial,hu,decode_encode (by linarith [ht.1]) hs hl hr]

def logTotal (t : ℝ) (n : ℕ) (w : Ω) := extendedTotal (leftGaps s c t) logE n w

def GlobalFit (t : ℝ) (f : Free) (Q : ℕ → Ω → Chart) :=
  ∀ᵐ w ∂P, ∀ n ≥ 3, Q n w ∈ holds t f ∧ IsMaxOn (logTotal s t n w) (holds t f) (Q n w)

include ht in
theorem truth_mem (f : Free) : trueParam c t ∈ holds t f :=
  ⟨⟨by norm_num [trueParam],FKMLDouble.half_domain,domain_mem ht⟩,
    fun _ ↦ rfl,fun _ ↦ rfl,fun _ ↦ rfl,fun _ ↦ rfl⟩

include ht in
private theorem total_eq (hs : 0 < q.1.2) (hl : q.2.1 ∈ Ioo (0:ℝ) 1)
    (hr : q.2.2 ∈ Ioo (0:ℝ) 1) :
    logTotal s t n w q = likelihood s c t n w (toChart c t q) := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hm : toChart c t q ∈ localSet c t := by
    refine ⟨hl,hr,?_⟩
    have he : spanUnits c t (toChart c t q) = q.1.2 * (1/q.2.1 + 1/q.2.2) := by
      simp only [spanUnits,toChart]
      field_simp
      ring
    rw [he]
    have ha := hl.1
    have hb := hr.1
    positivity
  rw [← likelihood_fromChart s hm,fromChart_toChart (by norm_num) ht0 hl.1 hr.1]
  rfl

theorem feasible_of_truth (hn : 1 < n) (hq : q ∈ holds t f) (hl : q.2.1 ∈ Ioo (0:ℝ) 1)
    (hr : q.2.2 ∈ Ioo (0:ℝ) 1) (h : logTotal s t n w (trueParam c t) ≤ logTotal s t n w q) :
    coords ht hf n q ∈ feasible s (shapes t f) t n w ∧
    logTotal s t n w q = ↑(∑ j ∈ Finset.range n, log (densityAt c t (s.obs j w) (toChart c t q))) := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hc : c ∈ Ioo (0:ℝ) 1 := by constructor <;> norm_num
  rw [total_eq s ht hq.1.1 hl hr] at h ⊢
  rw [total_eq s ht (q := trueParam c t) hc.1 hc ⟨ht0,ht.2⟩,toChart_true hc.1 ht0] at h
  have hu := supported hc.1 ht0 s h
  refine ⟨⟨⟨?_,?_⟩,coords_mem ht hf n hq hl.1 hr.1⟩,finite_sum s hu⟩
  · intro j hj
    change 0 < criticalRate n * _ + criticalRate n * (toChart c t q).1.1
    rw [← mul_add]
    exact mul_pos (FKMLDouble.rate_pos hn) (hu j hj).1
  intro j hj
  let z := toChart c t q
  let x := inside (s.obs j w)
  have hspan := Gain.span_eq hc.1 ht0 x z.1.2 z.1.1
  unfold Gain.span at hspan
  have hh : gap c t x + z.1.1 < 1+c/t+z.1.1+c/t*z.1.2 := (hu j hj).2
  have hp : 0 < gap t c (1-x) + z.1.2 :=
    pos_of_mul_pos_right (by linarith only [hspan,hh] : 0 < c/t*(gap t c (1-x)+z.1.2))
      (by positivity)
  rw [rate]
  change 0 < (n:ℝ)^t * gap t c (1-x) + (n:ℝ)^t * z.1.2
  rw [← mul_add]
  exact mul_pos (by positivity) hp

theorem fit_feasible (hn : 1 < n) (hq : q ∈ holds t f) (hl : q.2.1 ∈ Ioo (0:ℝ) 1)
    (hr : q.2.2 ∈ Ioo (0:ℝ) 1) (hm : IsMaxOn (logTotal s t n w) (holds t f) q) :
    coords ht hf n q ∈ feasible s (shapes t f) t n w ∧
    logTotal s t n w q = ↑(∑ j ∈ Finset.range n, log (densityAt c t (s.obs j w) (toChart c t q))) :=
  feasible_of_truth s ht hf hn hq hl hr (hm (truth_mem ht f))

variable [IsProbabilityMeasure P] {Q : ℕ → Ω → Chart}

omit [IsProbabilityMeasure P] in
private theorem observed_eq (hd : trueParam c t ∈ domain)
    (hp : ∀ j, s.obs j w ∈ Ioo (0:ℝ) 1) (n : ℕ) :
    extendedTotal (FKMLRegular.observed s hd) logE n w = logTotal s t n w := by
  funext z
  unfold logTotal extendedTotal
  refine Finset.sum_congr rfl fun j _ ↦ ?_
  change logE (physical (trueParam c t) (s.obs j w)) z =
    logE (gap c t (inside (s.obs j w))) z
  rw [true_gap (by norm_num),inside,ite_eq_left (hp j)]

include ht in
theorem exists_fit (f : Free) :
    ∃ m : EstimatorSequence Ω Chart, GlobalFit s t f m.estimate ∧
      ∀ᵐ w ∂P, Tendsto (fun n ↦ m.estimate n w) atTop (𝓝 (trueParam c t)) := by
  let S : Set Chart := {q | (f.loc = false → q.1.1 = 1) ∧ (f.scale = false → q.1.2 = c) ∧
    (f.slow = false → q.2.1 = c) ∧ (f.fast = false → q.2.2 = t)}
  have hc : IsClosed S := by
    unfold S
    simp only [Set.ofPred_and]
    repeat' apply IsClosed.inter
    case h₁ => cases f.loc <;> simp; apply isClosed_eq <;> fun_prop
    · cases f.scale <;> simp; apply isClosed_eq <;> fun_prop
    · cases f.slow <;> simp; apply isClosed_eq <;> fun_prop
    · cases f.fast <;> simp; apply isClosed_eq <;> fun_prop
  have htS : trueParam c t ∈ S := ⟨fun _ ↦ rfl,fun _ ↦ rfl,fun _ ↦ rfl,fun _ ↦ rfl⟩
  have hd := (truth_mem ht f).1
  obtain ⟨m,h⟩ := Strong.selection hd (FKMLRegular.observed s hd) hc htS
  refine ⟨m,?_,h.mono fun _ hw ↦ hw.2⟩
  filter_upwards [h,FKMLRegular.sample_interior s] with w hw hp n hn
  have hm := hw.1 n hn
  rw [observed_eq s hd hp n] at hm
  exact hm

include ht in
theorem fit_consistent (hm : ∀ n, AEMeasurable (Q n) P) (h : GlobalFit s t f Q) :
    Consistent P Q (trueParam c t) := by
  have hq := truth_mem ht f
  let X := FKMLRegular.observed s hq.1
  apply tendstoInMeasure_of_tendsto_ae (fun n ↦ (hm n).aestronglyMeasurable)
  filter_upwards [Strong.consistent hq.1 X,h,FKMLRegular.sample_interior s] with w hw hfit hp
  apply hw _ (fun _ ↦ 0) tendsto_const_nhds
  filter_upwards [eventually_ge_atTop 3] with n hn
  have he := observed_eq s hq.1 hp n
  rw [he,mul_zero,EReal.coe_zero,add_zero]
  exact ⟨(hfit n hn).1.1,(hfit n hn).2 hq⟩

theorem fit_event_of_subset {g : Free} (hsu : holds t g ⊆ holds t f)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : GlobalFit s t g Q) :
    ∀ᶠ i in highProbability P,
      let q := Q i.1 i.2
      let p := coords ht hf i.1 q
      p ∈ feasible s (shapes t f) t i.1 i.2 ∧ trial ht hf i.1 p = q ∧
      logTotal s t i.1 i.2 q =
        ↑(∑ j ∈ Finset.range i.1, log (densityAt c t (s.obs j i.2) (toChart c t q))) ∧
      IsMaxOn (logTotal s t i.1 i.2) (holds t g) q := by
  have hc := highProbability_tendsto (fit_consistent s ht hm h)
  have hd : ∀ᶠ q in 𝓝 (trueParam c t), q.2 ∈ Ioo (0:ℝ) 1 ×ˢ Ioo (0:ℝ) 1 :=
    continuous_snd.continuousAt.eventually ((isOpen_Ioo.prod isOpen_Ioo).mem_nhds
      ⟨by constructor <;> norm_num [trueParam],show t ∈ Ioo (0:ℝ) 1 from ⟨by linarith [ht.1],ht.2⟩⟩)
  have ha : ∀ᶠ i in highProbability P, Q i.1 i.2 ∈ holds t g ∧
      IsMaxOn (logTotal s t i.1 i.2) (holds t g) (Q i.1 i.2) := by
    apply highProbability_of_ae
    filter_upwards [eventually_ge_atTop 3] with n hn
    filter_upwards [h] with w hw using hw n hn
  filter_upwards [ha,hc.eventually hd,highProbability_atTop P (eventually_gt_atTop 1)]
    with i hi hs hn
  have he := feasible_of_truth s ht hf hn (hsu hi.1) hs.1 hs.2 (hi.2 (truth_mem ht g))
  exact ⟨he.1,trial_coords ht hf hn hi.1.1.1 hs.1.1 hs.2.1,he.2,hi.2⟩

theorem fit_event (hm : ∀ n, AEMeasurable (Q n) P) (h : GlobalFit s t f Q) :
    ∀ᶠ i in highProbability P,
      let q := Q i.1 i.2
      let p := coords ht hf i.1 q
      p ∈ feasible s (shapes t f) t i.1 i.2 ∧ trial ht hf i.1 p = q ∧
      logTotal s t i.1 i.2 q =
        ↑(∑ j ∈ Finset.range i.1, log (densityAt c t (s.obs j i.2) (toChart c t q))) ∧
      IsMaxOn (logTotal s t i.1 i.2) (holds t f) q :=
  fit_event_of_subset s ht hf (Subset.refl _) hm h

end Asymptotics.FKMLTransition
