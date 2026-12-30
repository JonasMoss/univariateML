module

public import Asymptotics.Families.FKMLContactFastFaceFit
import all Asymptotics.Families.FKMLWindows
import Mathlib.Tactic

set_option linter.style.header false

/-!
# A directional inequality at slack FKML shape fits

The fitted score along the fixed interval vanishes at slackness.
Transport back to the regularized contact gives an upper bound on
the directional derivative used in the Gaussian comparison.

## Deviations
The spacing event is separated out for the final almost sure
transfer. The other conditions hold in high probability.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold Asymptotics.Endpoint
namespace Asymptotics.FKMLContact

open Asymptotics.FKMLJoint (Pair ShapeRange trialProb component numerator)
namespace FastFace

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {t : ℝ} {f : Free} {Q : ℕ → Ω → Chart}

variable {n : ℕ} {w : Ω} {q : Chart}

def gradient (t : ℝ) (i : ℕ × Ω) (q : Chart) :=
  (√(i.1:ℝ))⁻¹ • jointSum s t i.1 i.2 (bothShift t q) q.2.1 q.2.2

private theorem upper_eq (ht : 0 < t) (q : Chart) :
    1+(1+bothShift t q)/t = upper q := by
  unfold bothShift upper
  field_simp
  ring

omit [IsProbabilityMeasure P] in
private theorem gradient_eq (ht : 0 < t) (hp : ∀ j, s.obs j w ∈ Ioo (0:ℝ) 1)
    (k : ℝ) :
    directional k (gradient s t (n,w) q) =
      (√(n:ℝ))⁻¹ * sumSlope s t n w q.2.1 q.2.2 k (upper q) (fixedEdge s t n w) := by
  simp only [directional,gradient,jointSum,Prod.smul_fst,Prod.smul_snd,smul_eq_mul,
    Prod.fst_sum,Prod.snd_sum,upper_eq ht,Finset.mul_sum,← Finset.sum_add_distrib,sumSlope]
  refine Finset.sum_congr rfl fun j _ ↦ ?_
  simp only [slopeTerm,directional,leftGaps,inside,ite_eq_left (hp j),
    show ∀ x : ℝ, x-fixedEdge s t n w+(upper q-x) = upper q-fixedEdge s t n w by intro;ring]
  ring

private theorem floor (ht : t ∈ Ico (1/2:ℝ) 1) {p : ℝ}
    (hh : (n:ℝ)^(-2:ℝ) ≤ gap t 1 (1-p)+bothShift t q) :
    ((n:ℝ)^2)⁻¹ ≤ upper q-gap 1 t p := by
  have ht₀ : 0 < t := by linarith [ht.1]
  have he : gap t 1 (1-p)+bothShift t q = t*(upper q-gap 1 t p) := by
    simp only [gap,FKMLWindows.opposite,one_ne_zero,ht₀.ne',↓reduceIte,rpow_one,
      bothShift,upper]
    field_simp
    ring
  rw [he,rpow_neg (Nat.cast_nonneg _),rpow_two] at hh
  exact le_of_mul_le_mul_left ((mul_le_of_le_one_left (by positivity) ht.2.le).trans hh) ht₀

private theorem coeff_bound (f : Free) {a b : ℝ} (ha : 1/2 ≤ a) (hb : b ∈ ShapeRange) :
    |coeff f a b| ≤ 4 := by
  have ha₀ : 0 < a := by linarith
  have hb₀ : 0 < b := by linarith [hb.1]
  unfold coeff heldSlope
  split
  · norm_num
  split
  · rw [abs_div,abs_neg,abs_of_pos (by positivity : 0 < b^2),
      abs_of_pos (by positivity : 0 < a^2),div_le_iff₀ (by positivity)]
    nlinarith [hb.2]
  rw [abs_of_pos (by positivity : 0 < b/a),div_le_iff₀ ha₀]
  linarith [hb.2]

private theorem width (ht : t ∈ Ico (1/2:ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t f Q) :
    ∀ᶠ i in highProbability P, upper (Q i.1 i.2) - edge (Q i.1 i.2) ∈ Ioo (1/2:ℝ) 5 := by
  have ht₀ : 0 < t := by linarith [ht.1]
  have hc := Clearance.fit_limit s (range ht) hm h
  have hμ := hc.fst_nhds.fst_nhds
  have hs := hc.fst_nhds.snd_nhds
  have h₁ := (hμ.add (hs.div hc.snd_nhds.snd_nhds ht₀.ne')).sub
    (hμ.sub (hs.div hc.snd_nhds.fst_nhds one_ne_zero))
  apply h₁.eventually
  change Ioo (1/2:ℝ) 5 ∈ 𝓝 (1+1/t-(1-1/1))
  apply Ioo_mem_nhds <;> linarith [one_div_pos.mpr ht₀,
    (div_le_iff₀ ht₀).mpr (show 1 ≤ 2*t by linarith [ht.1])]

theorem slack_bound (ht : t ∈ Ico (1/2:ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t f Q) (hf : f.fast = true) (hu : Adjustable f) :
    ∀ᶠ i in highProbability P, (∃ j, Clearance.Separated s i.1 i.2 t j) →
      (Q i.1 i.2).2.1 ≠ 1 →
      directional (coeff f (Q i.1 i.2).2.1 (Q i.1 i.2).2.2)
        (gradient s t i (Q i.1 i.2)) ≤ (√(i.1:ℝ))⁻¹ * cost i.1 := by
  have ht₀ : 0 < t := by linarith [ht.1]
  have hi : ∀ᶠ i in highProbability P,
      (∀ j, s.obs j i.2 ∈ Ioo (0:ℝ) 1) ∧ Q i.1 i.2 ∈ holds t f ∧
      IsMaxOn (logTotal s t i.1 i.2) (holds t f) (Q i.1 i.2) := by
    apply highProbability_of_ae
    filter_upwards [eventually_ge_atTop 3] with n hn
    filter_upwards [h,sample_interior s] with w hw hp
    exact ⟨hp,hw n hn⟩
  have hc := Clearance.fit_limit s (range ht) hm h
  have hb : ∀ᶠ i in highProbability P, (Q i.1 i.2).2.2 ∈ ShapeRange :=
    hc.snd_nhds.snd_nhds.eventually (Ioo_mem_nhds (show 1/3 < t by linarith [ht.1]) ht.2)
  filter_upwards [hi,hb,width s ht hm h,(endpoint_data s ht hm h hf hu).1,
    hc.eventually (Metric.ball_mem_nhds _ (by norm_num : (0:ℝ)<1/2)),
    free_rate s (range ht) hm h hf hu.movable,pin_iff s (range ht) hm h hf hu.movable,
    highProbability_atTop P (margin_small.eventually (ge_mem_nhds (by norm_num : (0:ℝ)<1/16)))]
    with i hfit hb hw hfloor hnear hd hpin hm' hj hne
  obtain ⟨n,w⟩ := i
  obtain ⟨hp,hq,hmax⟩ := hfit
  obtain ⟨j,hj⟩ := hj
  have ha := (near_scale hnear).2.2
  have ha' := lt_of_le_of_ne hq.1.2.1.2 hne
  have hb₀ : 0 < (Q n w).2.2 := by linarith [hb.1]
  have ha₀ : 0 < (Q n w).2.1 := by linarith
  have hy (k) (hk : k < n) :
      (leftGaps s 1 t).obs k w ∈ Ioo (edge (Q n w)) (upper (Q n w)) := by
    have hh := (density_pos_iff hq.1).mp
      (fit_positive s ⟨(range ht).1,ht.2.le⟩ hq hmax k hk)
    unfold edge upper
    constructor <;> unfold side at hh <;> rcases hh with ⟨h|h|h,h'|h'|h'⟩ <;>
      linarith [hb.2]
  have hzero := stationary s (range ht) hq hmax hf hu ⟨ha₀,ha'⟩ ⟨hb₀,hb.2⟩ hy
  have hr (k) (hk : k < n) :
      ((n:ℝ)^2)⁻¹ ≤ upper (Q n w)-(leftGaps s 1 t).obs k w := by
    simp only [leftGaps,inside,ite_eq_left (hp k)]
    exact floor ht (hfloor k hk)
  have hdl : sampleMin (leftGaps s 1 t) n w - edge (Q n w) ∈ Ioc 0 (margin n) :=
    ⟨lt_of_le_of_ne hd.1 (Ne.symm (mt hpin.mp hne)),hd.2⟩
  have hx : upper (Q n w)-fixedEdge s t n w ≤ 6 := by
    unfold fixedEdge
    linarith [hw.2,hdl.1]
  have hg := sum_change s ⟨by linarith,ha'⟩ hb (coeff_bound f ha hb)
    hj hr hx hw.1.le hm' hdl
  rw [hzero,sub_zero] at hg
  rw [gradient_eq s ht₀ hp]
  exact mul_le_mul_of_nonneg_left hg (by positivity)

end FastFace
end Asymptotics.FKMLContact
