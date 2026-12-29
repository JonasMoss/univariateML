module

public import Asymptotics.Families.FKMLContactGapSpan
public import Asymptotics.Families.FKMLContactProfileSum
import Mathlib.Tactic

set_option linter.style.header false

/-! # Approximate maximization over the endpoint span and contact shape, issue #142 -/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold
namespace Asymptotics.FKMLContact

def spanMask : Free := ⟨true,true,true,false⟩

variable {t : ℝ}

theorem span_recovers {q : Chart} (ht : 0 < t) (hq : q ∈ holds t spanMask)
    (ha : 0 < q.2.1) : spanChart t (edge q) (shift t q) q.2.1 = q := by
  have hs : spanScale t (edge q) (shift t q) q.2.1 = q.1.2 := by
    unfold spanScale edge shift
    field_simp
    ring
  simp only [spanChart,hs]
  simp [edge,hq.2.2.2.2 rfl,Prod.ext_iff]

private theorem margin_window : ∀ᶠ n : ℕ in atTop, margin n ≤ logWindow n := by
  filter_upwards [tendsto_natCast_atTop_atTop.eventually (eventually_ge_atTop (1 : ℝ)),
    (tendsto_log_atTop.comp tendsto_natCast_atTop_atTop).eventually
      (eventually_ge_atTop (1 : ℝ))] with n hn hl
  change 1 ≤ log (n:ℝ) at hl
  calc
    _ ≤ (n:ℝ)^(-(1:ℝ)) := rpow_le_rpow_of_exponent_le hn (by norm_num)
    _ = (n:ℝ)⁻¹ := by rw [rpow_neg (by positivity),rpow_one]
    _ ≤ logWindow n := by
      apply le_sqrt_of_sq_le
      rw [sq,← div_eq_mul_inv]
      exact div_le_div_of_nonneg_right ((inv_le_one_of_one_le₀ hn).trans hl) (by positivity)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} (s : IIDSample P unitLaw)

def spanShape (t : ℝ) (Q : ℕ → Ω → Chart) (n : ℕ) (w : Ω) :=
  (slice s t n w (Q n w)).2.1

def spanTotal (t : ℝ) (n : ℕ) (w : Ω) (a H : ℝ) :=
  realTotal s t n w (spanChart t (fixedEdge s t n w) H a)

theorem span_open_iff {n : ℕ} {w : Ω} {H : ℝ} (ht : 0 < t)
    (hp : ∀ j, s.obs j w ∈ Ioo (0:ℝ) 1) : openAt s t n w H ↔
    ∀ j < n, t*((leftGaps s 1 t).obs j w-1) < 1+H := by
  unfold openAt
  refine forall_congr' fun j ↦ forall_congr' fun _ ↦ ?_
  have he : (leftGaps s 1 t).obs j w = gap 1 t (s.obs j w) := by
    change gap 1 t (inside (s.obs j w)) = _
    rw [inside,ite_eq_left (hp j)]
  rw [he]
  have hh := contact_gap_complement ht (1-s.obs j w)
  rw [sub_sub_cancel] at hh
  constructor <;> intro h <;> linarith

variable [IsProbabilityMeasure P] {Q : ℕ → Ω → Chart}

theorem span_fit (ht : t ∈ Ico (1/2:ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t spanMask Q) :
    ∃ B > (0:ℝ), ∀ᶠ i in highProbability P,
      let n := i.1
      let w := i.2
      let e := fixedEdge s t n w
      let H := shift t (Q n w)
      let a := spanShape s t Q n w
      a ∈ Icc (1/2:ℝ) 1 ∧ 1-a ≤ B*logWindow n ∧ |H| ≤ B*logWindow n ∧
        openAt s t n w H ∧ ∀ b ∈ Ioc (0:ℝ) 1, ∀ K : ℝ, openAt s t n w K →
          0 < spanScale t e K b → spanTotal s t n w b K ≤ spanTotal s t n w a H + marginCost n := by
  have ht₀ : 0 < t := by linarith [ht.1]
  have ht' : t ∈ Ico (-1:ℝ) 1 := ⟨by linarith,ht.2⟩
  obtain ⟨B,hB,hw⟩ := fit_window s ht' hm h
  have hp : ∀ᶠ i in highProbability P,
      (∀ j, s.obs j i.2 ∈ Ioo (0:ℝ) 1) ∧ Q i.1 i.2 ∈ holds t spanMask := by
    apply highProbability_of_ae
    filter_upwards [eventually_ge_atTop 3] with n hn
    filter_upwards [sample_interior s,h] with w hu hh
    exact ⟨hu,(hh n hn).1⟩
  have hsmall := (logWindow_tendsto.const_mul B).eventually (ge_mem_nhds
    (show B*0 < 1/4 by simp))
  refine ⟨2*B+2,by positivity,?_⟩
  filter_upwards [slice_max s ht' hm h rfl (.inl rfl),free_rate s ht' hm h rfl (.inl rfl),
    hp,hw,highProbability_atTop P (eventually_gt_atTop 0),highProbability_atTop P margin_window,
    highProbability_atTop P hsmall] with i hi hr hu hw hn hm' hs'
  intro n w e H a
  let q := Q n w
  let y := slice s t n w q
  obtain ⟨hy,hv,ha,he,hopt⟩ := hi
  have ha' : a ∈ Icc (1/2:ℝ) 1 := ⟨ha,hy.1.2.1.2⟩
  have ha₀ : 0 < a := by linarith [ha'.1]
  change ‖q-trueParam 1 t‖ ≤ B*logWindow n at hw
  simp only [Prod.norm_def,Prod.fst_sub,Prod.snd_sub,trueParam,norm_eq_abs,max_le_iff] at hw
  change B*logWindow n ≤ 1/4 at hs'
  have hs : 1/2 ≤ q.1.2 := by linarith [(abs_le.mp hw.1.2).1]
  have hq : q.2.1 ∈ Ioc (0:ℝ) 1 :=
    ⟨by linarith [(abs_le.mp hw.2.1).1],hu.2.1.2.1.2⟩
  have hW : 0 ≤ logWindow n := sqrt_nonneg _
  have hBW := mul_nonneg hB.le hW
  refine ⟨ha',?_,?_,?_,?_⟩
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
    have hb : q.2.1-a ≤ 2*logWindow n := by
      apply le_of_mul_le_mul_right _ (show 0 < q.1.2 by linarith)
      rw [hident]
      apply (mul_le_mul_of_nonneg_right (hle.trans hm') (by positivity : 0 ≤ q.2.1*a)).trans
      nlinarith
    linarith [(abs_le.mp hw.2.1).1]
  · change |t*(q.1.1-1)+(q.1.2-1)| ≤ _
    apply (abs_add_le _ _).trans
    rw [abs_mul,abs_of_pos ht₀]
    linarith [(mul_le_of_le_one_left (abs_nonneg (q.1.1-1)) ht.2.le).trans hw.1.1,hw.1.2]
  · apply (span_open_iff s ht₀ hu.1).mpr
    intro j hj
    have hb : y.2.2 = t := hy.2.2.2.2 rfl
    have hside : side y.1.2 y.2.2 ((leftGaps s 1 t).obs j w-y.1.1) :=
      ((density_pos_iff hy.1).mp (hv j hj)).2
    rw [hb] at hside
    change t*((leftGaps s 1 t).obs j w-1) < 1+shift t y
    rcases hside with h0|h1|h2
    · exact (ht₀.not_ge h0).elim
    · unfold shift
      linarith [(lt_div_iff₀ ht₀).mp h1]
    exact (ht.2.ne h2.2).elim
  intro b hb K hk hk'
  have hrec := span_recovers ht₀ hy ha₀
  rw [he] at hrec
  change spanChart t e H a = y at hrec
  unfold spanTotal
  change _ ≤ realTotal s t n w (spanChart t e H a) + marginCost n
  rw [hrec]
  apply hopt
  · refine ⟨⟨hk',⟨by change -1 ≤ b; linarith [hb.1],hb.2⟩,ht'.1,ht.2.le⟩,
      by simp [spanMask],by simp [spanMask],by simp [spanMask],fun _ ↦ rfl⟩
  intro j hj
  have hx : e < (leftGaps s 1 t).obs j w := by
    apply lt_of_lt_of_le (sub_lt_self _ (margin_mem hn).1)
    rw [sampleMin,dite_eq_left (Finset.nonempty_range_iff.mpr hn.ne')]
    exact Finset.inf'_le _ (Finset.mem_range.mpr hj)
  obtain ⟨_,_,_,hpos,_⟩ := span_deriv ⟨ht₀,ht.2⟩ hb hk' hx
    ((span_open_iff s ht₀ hu.1).mp hk j hj)
  exact hpos

end Asymptotics.FKMLContact
