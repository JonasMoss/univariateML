module

public import Asymptotics.Families.FKMLContactGapBothPath
public import Asymptotics.Families.FKMLContactGapSpanFit
import all Asymptotics.Families.FKMLContactGapSpanFit
import Mathlib.Tactic

set_option linter.style.header false

/-! # Approximate maximization with both FKML shapes free, issue #142 -/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold
namespace Asymptotics.FKMLContact

def bothShift (t : ℝ) (q : Chart) := t*(q.1.1-1+q.1.2/q.2.2)-1

variable {t : ℝ} {q : Chart}

theorem both_recovers (ht : 0 < t) (hs : 0 < q.1.2) :
    bothChart t (edge q) (bothShift t q) q.2.1 q.1.2 = q := by
  have hd : 1+bothShift t q-t*(edge q+q.1.2/q.2.1-1) = t*q.1.2/q.2.2 := by
    unfold edge bothShift
    ring
  simp only [bothChart,farShape,hd,div_div_eq_mul_div,mul_div_cancel_left₀ _ (mul_pos ht hs).ne']
  simp [edge]

private theorem both_shift_bound {D : ℝ} (ht : t ∈ Ico (1/2:ℝ) 1)
    (hμ : |q.1.1-1| ≤ D) (hs : |q.1.2-1| ≤ D) (hb : |q.2.2-t| ≤ D) (hd : D ≤ 1/4) :
    |bothShift t q| ≤ 9*D := by
  have ht₀ : 0 < t := by linarith [ht.1]
  have hD := (abs_nonneg _).trans hμ
  have hb' : 1/4 ≤ q.2.2 := by linarith [ht.1,(abs_le.mp hb).1]
  have hb₀ : 0 < q.2.2 := by linarith
  have h (x : ℝ) (hx : |x| ≤ D) : |t*x| ≤ D := by
    rw [abs_mul,abs_of_pos ht₀]
    exact (mul_le_of_le_one_left (abs_nonneg _) ht.2.le).trans hx
  rw [show bothShift t q = t*(q.1.1-1)+(t*(q.1.2-1)-(q.2.2-t))/q.2.2 by
    unfold bothShift; field_simp; ring]
  apply (abs_add_le _ _).trans
  rw [abs_div,abs_of_pos hb₀]
  refine (add_le_add (h _ hμ) (show |t*(q.1.2-1)-(q.2.2-t)|/q.2.2 ≤ 8*D from ?_)).trans
    (by linarith)
  rw [div_le_iff₀ hb₀]
  apply (abs_sub _ _).trans
  nlinarith [h _ hs]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} (s : IIDSample P unitLaw)

def bothTotal (t : ℝ) (n : ℕ) (w : Ω) (a σ H : ℝ) :=
  realTotal s t n w (bothChart t (fixedEdge s t n w) H a σ)

variable [IsProbabilityMeasure P] {Q : ℕ → Ω → Chart} {f : Free}

theorem both_fit (ht : t ∈ Ico (1/2:ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t f Q) (hf : f.fast = true) (hb : f.slow = true)
    (hu : f.loc = true ∨ f.scale = true) :
    ∃ B > (0:ℝ), ∀ᶠ i in highProbability P,
      let n := i.1
      let w := i.2
      let e := fixedEdge s t n w
      let H := bothShift t (Q n w)
      let a := spanShape s t Q n w
      let σ := (Q n w).1.2
      a ∈ Icc (1/2:ℝ) 1 ∧ 1-a ≤ B*logWindow n ∧ |σ-1| ≤ B*logWindow n ∧
        |H| ≤ B*logWindow n ∧ openAt s t n w H ∧
        (f.loc = false → e+σ/a = 1) ∧ (f.scale = false → σ = 1) ∧
        ∀ b ∈ Ioc (0:ℝ) 1, ∀ r > (0:ℝ), ∀ K : ℝ, openAt s t n w K →
          farShape t e K b r ∈ Ioo (0:ℝ) 1 → (f.loc = false → e+r/b = 1) →
          (f.scale = false → r = 1) →
          bothTotal s t n w b r K ≤ bothTotal s t n w a σ H + marginCost n := by
  have ht₀ : 0 < t := by linarith [ht.1]
  have ht' : t ∈ Ico (-1:ℝ) 1 := ⟨by linarith,ht.2⟩
  obtain ⟨B,hB,hw⟩ := fit_window s ht' hm h
  have hp : ∀ᶠ i in highProbability P,
      (∀ j, s.obs j i.2 ∈ Ioo (0:ℝ) 1) ∧ Q i.1 i.2 ∈ holds t f := by
    apply highProbability_of_ae
    filter_upwards [eventually_ge_atTop 3] with n hn
    filter_upwards [sample_interior s,h] with w hp' hh
    exact ⟨hp',(hh n hn).1⟩
  have hsmall := (logWindow_tendsto.const_mul B).eventually (ge_mem_nhds
    (show B*0 < min (1/4) (1-t)/2 by
      rw [mul_zero]
      exact half_pos (lt_min (by norm_num) (sub_pos.mpr ht.2))))
  refine ⟨9*B+2,by positivity,?_⟩
  filter_upwards [slice_max s ht' hm h hf hu,free_rate s ht' hm h hf hu,
    hp,hw,highProbability_atTop P (eventually_gt_atTop 0),highProbability_atTop P margin_window,
    highProbability_atTop P hsmall] with i hi hr hobs hw hn hm' hs'
  intro n w e H a σ
  let q := Q n w
  let y := slice s t n w q
  obtain ⟨hy,hv,ha,he,hopt⟩ := hi
  have ha' : a ∈ Icc (1/2:ℝ) 1 := ⟨ha,hy.1.2.1.2⟩
  have ha₀ : 0 < a := by linarith [ha'.1]
  change ‖q-trueParam 1 t‖ ≤ B*logWindow n at hw
  simp only [Prod.norm_def,Prod.fst_sub,Prod.snd_sub,trueParam,norm_eq_abs,max_le_iff] at hw
  change B*logWindow n ≤ min (1/4) (1-t)/2 at hs'
  have hd : B*logWindow n ≤ 1/4 := by linarith [min_le_left (1/4:ℝ) (1-t)]
  have hs : 1/2 ≤ q.1.2 := by linarith [(abs_le.mp hw.1.2).1]
  have hq : q.2.1 ∈ Ioc (0:ℝ) 1 :=
    ⟨by linarith [(abs_le.mp hw.2.1).1],hobs.2.1.2.1.2⟩
  have hfar : y.2.2 ∈ Ioo (0:ℝ) 1 := by
    change q.2.2 ∈ Ioo (0:ℝ) 1
    exact ⟨by linarith [ht.1,(abs_le.mp hw.2.2).1],by
      linarith [ht.2,(abs_le.mp hw.2.2).2,min_le_right (1/4:ℝ) (1-t)]⟩
  have hW : 0 ≤ logWindow n := sqrt_nonneg _
  have hBW := mul_nonneg hB.le hW
  have hrec := both_recovers ht₀ (show 0 < y.1.2 from hy.1.1)
  change edge y = e at he
  rw [he] at hrec
  change bothChart t e H a σ = y at hrec
  refine ⟨ha',?_,?_,?_,?_,?_,hy.2.2.1,?_⟩
  · have h₀ := hq.1
    have hident : (q.2.1-a)*q.1.2 = (edge q-edge y)*(q.2.1*a) := by
      change (q.2.1-a)*q.1.2 = (q.1.1-q.1.2/q.2.1-(q.1.1-q.1.2/a))*(q.2.1*a)
      field_simp
      ring
    have hle : edge q-edge y ≤ margin n := by
      change edge y = sampleMin (leftGaps s 1 t) n w - margin n at he
      have hh : 0 ≤ sampleMin (leftGaps s 1 t) n w - edge q := hr.1
      linarith
    have haq : q.2.1*a ≤ 1 := (mul_le_of_le_one_right h₀.le ha'.2).trans hq.2
    have hdiff : q.2.1-a ≤ 2*logWindow n := by
      apply le_of_mul_le_mul_right _ (show 0 < q.1.2 by linarith)
      rw [hident]
      apply (mul_le_mul_of_nonneg_right (hle.trans hm') (by positivity : 0 ≤ q.2.1*a)).trans
      nlinarith
    linarith [(abs_le.mp hw.2.1).1]
  · exact hw.1.2.trans (by linarith)
  · exact (both_shift_bound ht hw.1.1 hw.1.2 hw.2.2 hd).trans (by linarith)
  · apply (span_open_iff s ht₀ hobs.1).mpr
    intro j hj
    have hside : side y.1.2 y.2.2 ((leftGaps s 1 t).obs j w-y.1.1) :=
      ((density_pos_iff hy.1).mp (hv j hj)).2
    change t*((leftGaps s 1 t).obs j w-1) < 1+bothShift t y
    rcases hside with h0|h1|h2
    · exact (hfar.1.not_ge h0).elim
    · unfold bothShift
      linarith only [mul_lt_mul_of_pos_left h1 ht₀]
    exact (hfar.2.ne h2.2).elim
  · change f.loc = false → (bothChart t e H a σ).1.1 = 1
    rw [hrec]
    exact hy.2.1
  intro b hb' r hr' K hk hk' hl hs''
  unfold bothTotal
  change _ ≤ realTotal s t n w (bothChart t e H a σ) + marginCost n
  rw [hrec]
  apply hopt
  · refine ⟨⟨hr',⟨by change -1 ≤ b; linarith [hb'.1],hb'.2⟩,
      by change -1 ≤ farShape t e K b r; linarith [hk'.1],hk'.2.le⟩,
      hl,hs'',by simp [hf],by simp [hb]⟩
  intro j hj
  have hx : e < (leftGaps s 1 t).obs j w := by
    apply lt_of_lt_of_le (sub_lt_self _ (margin_mem hn).1)
    rw [sampleMin,dite_eq_left (Finset.nonempty_range_iff.mpr hn.ne')]
    exact Finset.inf'_le _ (Finset.mem_range.mpr hj)
  obtain ⟨_,_,hpos,_⟩ := both_deriv ⟨ht₀,ht.2⟩ hb' hr' hk' hx
    ((span_open_iff s ht₀ hobs.1).mp hk j hj)
  exact hpos

end Asymptotics.FKMLContact
