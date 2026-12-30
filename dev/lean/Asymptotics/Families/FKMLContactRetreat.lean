module

public import Asymptotics.Families.FKMLContactGapVectorMax
public import Asymptotics.Families.FKMLContactLeftScore
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Two-sided FKML value transfer at a single contact

The retreated fit may violate a held shape. Starting from shape one,
the deficit along the retreat is at most twice the current clearance.
This cancels the inverse distance in the derivative, giving the reverse
likelihood bound even when the original fit is pinned.

## Deviations
Canonical units and one contact. The opposite shape can be anywhere in
the closed square below one. The reported margin is a high probability
bound for measurable global maximizers under correct holds.
-/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
open Asymptotics.Threshold Asymptotics.Face
namespace Asymptotics.FKMLContact

variable {q : Chart} {m l x d : ℝ}

theorem trial_reverse (hs : 0 < q.1.2) (hb : q.2.2 ∈ Ico (-1:ℝ) 1)
    (hd : q.1.2 = q.1.1-m+l) (hl : 0 ≤ l) (hx : m ≤ x)
    (hr : q.2.2 ≤ 0 ∨ x-q.1.1 < q.1.2/q.2.2)
    (hs₀ : 1/2 ≤ q.1.2) (hs₂ : q.1.2 ≤ 2) (hd' : d ∈ Ioc (0:ℝ) 1)
    (hld : l ≤ d) (ha : q.1.1-m+d ≤ 2*q.1.2) :
    log (density x (trial q m d)) ≤ log (density x (trial q m l)) + 500*d*(2+|log d|) := by
  suffices h : -log (density x (trial q m l)) ≤ -log (density x (trial q m d)) +
      500*d*(2+|log d|) by linarith
  refine left_cost (F:=fun u ↦ -log (density x (trial q m u))) hl hd' hld
    ((trial_interval hs hb hd.le hl hx hr (.inr hd.symm)).2.mono Icc_subset_Ici_self).neg ?_
  intro u hu
  obtain ⟨v,hv,hv',hD⟩ := trial_deriv hs hb hd.le hl hx hr hu.1
  refine ⟨_,hD.neg,?_⟩
  have hs' : q.1.2 ≤ q.1.1-m+u := by linarith [hu.1]
  have hp := hs.trans_le hs'
  have hq := trial_domain hs hb hs'
  have ha' : 1/2 ≤ (trial q m u).2.1 := by
    change 1/2 ≤ q.1.2/(q.1.1-m+u)
    rw [le_div_iff₀ hp]
    linarith [hu.2]
  have hc : u ≤ physical (trial q m u) v -
      ((trial q m u).1.1-(trial q m u).1.2/(trial q m u).2.1) := by
    rw [hv']
    change u ≤ x - (q.1.1-q.1.2/(q.1.2/(q.1.1-m+u)))
    rw [div_div_eq_mul_div,mul_div_cancel_left₀ _ hs.ne']
    linarith
  let a := (trial q m u).2.1
  let D := physical (trial q m u) v -
    ((trial q m u).1.1-(trial q m u).1.2/a)
  have hu₀ := hl.trans_lt hu.1
  have hD₀ : 0 < D := hu₀.trans_le hc
  have hupp : 1-a ≤ 2*u := by
    change 1-q.1.2/(q.1.1-m+u) ≤ 2*u
    rw [sub_le_comm,le_div_iff₀ hp]
    nlinarith only [hd,hl,mul_le_mul_of_nonneg_left (hs₀.trans hs') hu₀.le]
  have huD : (1-a)*D⁻¹ ≤ 2 := by
    rw [← div_eq_mul_inv,div_le_iff₀ hD₀]
    exact hupp.trans (mul_le_mul_of_nonneg_left hc (by norm_num))
  have hscore : -250 ≤ leftScore a q.2.2 v := by
    have hl' := (left_score_lower hq hs₂ ha' hv).2
    have hp' := left_log_pos (a:=a) (b:=q.2.2) hv
    change 1/2 ≤ a at ha'
    change v^(a-1)*log v*displacement a q.2.2 v - 100*(1-a)*(1+D⁻¹) ≤ leftScore a q.2.2 v at hl'
    linarith only [ha',hl',hp',huD]
  have hscale : q.1.2/(q.1.1-m+u)^2 ≤ 2 := by
    rw [div_le_iff₀ (by positivity)]
    nlinarith [pow_le_pow_left₀ hs.le hs' 2]
  rw [neg_mul,neg_neg]
  apply le_trans (b:=q.1.2/(q.1.1-m+u)^2*(-250))
  · linarith only [hscale,abs_nonneg (log u)]
  exact mul_le_mul_of_nonneg_left hscore (by positivity)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {t : ℝ} {f : Free} {Q : ℕ → Ω → Chart}

open Asymptotics.FKMLContact.Vector

omit [IsProbabilityMeasure P] in
private theorem held_slice {n : ℕ} {w : Ω} (ht : t ∈ Ico (-1:ℝ) 1)
    (hn : 0 < n) (hp : ∀ j, s.obs j w ∈ Ioo (0:ℝ) 1)
    (hq : q ∈ holds t f) (hmax : IsMaxOn (logTotal s t n w) (holds t f) q)
    (ha : q.2.1 = 1) (hb : q.2.2 < 1) (hs : q.1.2 ∈ Icc (1/2:ℝ) 2)
    (hsmall : margin n ≤ 1/2)
    (hr : sampleMin (leftGaps s 1 t) n w - edge q ≤ margin n) :
    realTotal s t n w (slice s t n w q) ≤ realTotal s t n w q + marginCost n := by
  let m := sampleMin (leftGaps s 1 t) n w
  let l := m-edge q
  have hd : q.1.2 = q.1.1-m+l := by simp [l,edge,ha]
  have hb' : q.2.2 ∈ Ico (-1:ℝ) 1 := ⟨hq.1.2.2.1,hb⟩
  obtain ⟨hl,_,_,he,hobs⟩ := trial_fit s ht hn hp hq hmax (by simp [ha]) hb
  have hu : q.1.1-m+margin n ≤ 2*q.1.2 := by
    change 0 ≤ l at hl
    linarith only [hs.1,hd,hl,hsmall]
  have hbound (j : ℕ) (hj : j ∈ Finset.range n) := trial_reverse hq.1.1 hb' hd hl
    (hobs j (Finset.mem_range.mp hj)).1 (hobs j (Finset.mem_range.mp hj)).2
    hs.1 hs.2 (margin_mem hn) hr hu
  have hh := Finset.sum_le_sum hbound
  change trial q m l = q at he
  rw [he,Finset.sum_add_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul] at hh
  exact hh

theorem witness_total (ht : t ∈ Ico (-1:ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t f Q) :
    ∀ᶠ i in highProbability P,
      let n := i.1
      let w := i.2
      let q := Q n w
      |realTotal s t n w q - realTotal s t n w (witness s t f n w q)| ≤ marginCost n := by
  have hdata : ∀ᶠ i in highProbability P, 0 < i.1 ∧ (∀ j, s.obs j i.2 ∈ Ioo (0:ℝ) 1) ∧
      Q i.1 i.2 ∈ holds t f ∧ IsMaxOn (logTotal s t i.1 i.2) (holds t f) (Q i.1 i.2) ∧
      (Q i.1 i.2).1.2 ∈ Icc (1/2:ℝ) 2 ∧ (Q i.1 i.2).2.2 < 1 := by
    have hc := highProbability_tendsto (tendstoInMeasure_of_tendsto_ae
      (fun n ↦ (hm n).aestronglyMeasurable) (fit_tendsto s ⟨ht.1,ht.2.le⟩ h))
    have hs : Tendsto (fun i ↦ (Q i.1 i.2).1.2) (highProbability P) (𝓝 1) :=
      hc.fst_nhds.snd_nhds
    have hb : Tendsto (fun i ↦ (Q i.1 i.2).2.2) (highProbability P) (𝓝 t) :=
      hc.snd_nhds.snd_nhds
    have hh : ∀ᶠ i in highProbability P, 0 < i.1 ∧ (∀ j, s.obs j i.2 ∈ Ioo (0:ℝ) 1) ∧
        Q i.1 i.2 ∈ holds t f ∧ IsMaxOn (logTotal s t i.1 i.2) (holds t f) (Q i.1 i.2) := by
      apply highProbability_of_ae
      filter_upwards [eventually_ge_atTop 3] with n hn
      filter_upwards [sample_interior s,h] with w hp hw
      exact ⟨by omega,hp,hw n hn⟩
    filter_upwards [hh,hs.eventually (Icc_mem_nhds (by norm_num : (1:ℝ)/2 < 1)
      (by norm_num : (1:ℝ)<2)),hb.eventually_lt_const ht.2] with i hi hσ hb'
    exact ⟨hi.1,hi.2.1,hi.2.2.1,hi.2.2.2,hσ,hb'⟩
  have hr : ∀ᶠ i in highProbability P, active f = true →
      sampleMin (leftGaps s 1 t) i.1 i.2 - edge (Q i.1 i.2) ≤ margin i.1 := by
    by_cases ha : active f = true
    · filter_upwards [moving_rate s ht hm h (by simpa [active] using ha)] with i hi _
      exact hi.2
    exact Eventually.of_forall fun _ he ↦ (ha he).elim
  filter_upwards [witness_bound s ht hm h,hdata,hr,
    highProbability_atTop P (margin_small.eventually
      (ge_mem_nhds (by norm_num : (0:ℝ)<1/2)))] with i hi hh hr' hsmall
  intro n w q
  let y := witness s t f n w q
  obtain ⟨hn,hp,hq,hmax,hs,hb⟩ := hh
  obtain ⟨hy,hv,_,_,_,_,_,hu⟩ := hi
  have hc : 0 ≤ marginCost n := by unfold marginCost margin; positivity
  have hl : realTotal s t n w y ≤ realTotal s t n w q + marginCost n := by
    cases ha : active f with
    | false =>
      simpa only [y,witness,ha,Bool.false_eq_true,ite_false] using
        le_add_of_nonneg_right (a:=realTotal s t n w q) hc
    | true =>
      cases hf : f.fast with
      | true =>
        have hmem : y ∈ holds t f := ⟨hy.1,hy.2.1,hy.2.2.1,by simp [hf],hy.2.2.2.2⟩
        exact (real_max s ht hq hmax hmem hv).trans (le_add_of_nonneg_right hc)
      | false =>
        simp only [y,witness,ha,ite_true]
        exact held_slice s ht hn hp hq hmax (hq.2.2.2.1 hf) hb hs hsmall (hr' ha)
  change realTotal s t n w q ≤ realTotal s t n w y + marginCost n at hu
  rw [abs_le]
  change -marginCost n ≤ realTotal s t n w q-realTotal s t n w y ∧
    realTotal s t n w q-realTotal s t n w y ≤ marginCost n
  constructor <;> linarith only [hl,hu]

end Asymptotics.FKMLContact
