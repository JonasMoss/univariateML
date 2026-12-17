module

public import Asymptotics.Families.HalfNormalSelectionWidth
public import Asymptotics.Families.SkewNormalChart

set_option linter.style.header false

/-! # Exact profile of the global skew-normal fit at a half-normal edge

For positive inward slant the Gaussian width can be profiled while
holding the transition width fixed. The hard competitor has its join
at the first observation. Every global fit in the indicated neighbourhood
maximizes the same chart, with the same gain over this competitor.

## Deviations

The bridge assumes a positive sample with the variance floor inactive,
positive inward slant and a local upper bound on the join. The probability
of these conditions is treated separately.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.SkewNormalProfile
open HalfNormalSelectionConfine HalfNormalSelectionRate HalfNormalSelectionWidth
open HalfStudentNormalConfine (Q kernel_pos)
open Twopiece4GedProfilePath (first first_le first_witness)
open LeftEMGEdgeWindow (chart Point)
open LeftEMGEdgeRace (loss)
open SkewNormalChart
open UnivariateML.SkewLSGaussian (Φ cdf_pos)

variable {n : ℕ} {b : ℝ}

noncomputable def likelihood (y : Fin n → ℝ) (q : V) :=
  ∏ i, density (y i) q

private noncomputable def K := log 2 + log (TwoPieceStudentRegular.kernel 0 0)

private theorem log_density {x : ℝ} {q : V} (hq : q ∈ D)
    (hp : 0 < selection (q 2) ((x - q 0) / q 1)) :
    log (density x q) =
      (K - log (q 1)) - (x - q 0)^2 / (2 * (q 1)^2) +
        log (selection (q 2) ((x - q 0) / q 1)) := by
  unfold density K
  rw [log_mul (mul_pos (div_pos two_pos hq.1) (kernel_pos _ _)).ne' hp.ne',
    log_mul (div_pos two_pos hq.1).ne' (kernel_pos _ _).ne', log_div two_ne_zero hq.1.ne',
    HalfStudentNormalRate.kernel_log (by norm_num : (0 : ℝ) ∈ Icc 0 1) ((x - q 0) / q 1)]
  simp [Twopiece2HalfJoint.studentLoss]
  ring

private theorem density_pos {x : ℝ} {q : V} (hq : q ∈ D)
    (hp : 0 < selection (q 2) ((x - q 0) / q 1)) : 0 < density x q :=
  mul_pos (mul_pos (div_pos two_pos hq.1) (kernel_pos _ _)) hp

private theorem hard_selection {x : ℝ} {q : V} (hq : q ∈ D) (hs : q 2 = 1)
    (hx : q 0 ≤ x) : selection (q 2) ((x - q 0) / q 1) = 1 := by
  simp [hs, selection, div_nonneg (sub_nonneg.mpr hx) hq.1.le]

private theorem hard_support (hn : 0 < n) {y : Fin n → ℝ} {q : V} (hq : q ∈ D)
    (hs : q 2 = 1) (hp : 0 < likelihood y q) : q 0 ≤ first hn y := by
  obtain ⟨i, hi⟩ := first_witness hn y
  rw [hi]
  by_contra! hh
  have hz : density (y i) q = 0 := by
    simp [density, hs, selection, not_le.mpr (div_neg_of_neg_of_pos (sub_neg.mpr hh) hq.1)]
  exact hp.ne' (Finset.prod_eq_zero (Finset.mem_univ i) hz)

noncomputable def hard (n : ℕ) (y : Fin n → ℝ) : V :=
  WithLp.toLp 2 ![low n y, sqrt (rss (avg n y) (sq n y) (low n y)), 1]

noncomputable def point (b : ℝ) (n : ℕ) (y : Fin n → ℝ) (q : V) : Point :=
  (n*c b*(q 0 - low n y), n*c b*transition q)

theorem likelihood_measurable :
    Measurable (fun z : (Fin n → ℝ) × V ↦ likelihood z.1 z.2) := by
  have hk : Measurable (TwoPieceStudentRegular.kernel 0) := by
    rw [funext HalfStudentNormalConfine.kernel_normal]
    fun_prop
  have hΦ := UnivariateML.SkewLSGaussian.cdf_continuous.measurable
  have hs : Measurable (fun z : ℝ × ℝ ↦ selection z.1 z.2) := by
    unfold selection alpha
    apply Measurable.ite (measurableSet_eq_fun measurable_fst measurable_const)
    · exact Measurable.ite (measurableSet_le measurable_const measurable_snd)
        measurable_const measurable_const
    apply Measurable.ite (measurableSet_eq_fun measurable_fst measurable_const)
    · exact Measurable.ite (measurableSet_le measurable_snd measurable_const)
        measurable_const measurable_const
    fun_prop
  unfold likelihood density
  apply Finset.measurable_prod
  intro i _
  refine Measurable.mul (by fun_prop) (hs.comp (f := fun z : (Fin n → ℝ) × V ↦
    (z.2 2, (z.1 i - z.2 0) / z.2 1)) ?_)
  fun_prop

theorem hard_measurable (n : ℕ) : Measurable (hard n) := by
  have hl := low_cont n
  apply Continuous.measurable
  unfold hard rss avg SkewNormalChart.sq
  fun_prop

private theorem rss_sum (hn : 0 < n) (y : Fin n → ℝ) (l : ℝ) :
    (∑ i, (y i - l)^2) = n * rss (avg n y) (sq n y) l := by
  have hn' : (n : ℝ) ≠ 0 := Nat.cast_ne_zero.mpr hn.ne'
  simp_rw [show ∀ i, (y i - l)^2 = (y i)^2 - 2*l*y i + l^2 from fun i ↦ by ring]
  rw [Finset.sum_add_distrib, Finset.sum_sub_distrib, ← Finset.mul_sum,
    Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul]
  unfold rss avg SkewNormalChart.sq
  field_simp

private theorem rss_floor {y : Fin n → ℝ} (hv : b ^ 2 / 8 ≤ sq n y - (avg n y) ^ 2) (l : ℝ) :
    b^2/8 ≤ rss (avg n y) (sq n y) l := by
  unfold rss
  nlinarith [sq_nonneg (avg n y - l)]

private theorem rss_pos (hb : 0 < b) {y : Fin n → ℝ}
    (hv : b ^ 2 / 8 ≤ sq n y - (avg n y) ^ 2) (l : ℝ) :
    0 < rss (avg n y) (sq n y) l :=
  lt_of_lt_of_le (by positivity) (rss_floor hv l)

private theorem log_likelihood (hn : 0 < n) {y : Fin n → ℝ} {q : V} (hq : q ∈ D)
    (hp : ∀ i, 0 < selection (q 2) ((y i - q 0) / q 1)) :
    log (likelihood y q) =
      n * (K - log (q 1)) - n * rss (avg n y) (sq n y) (q 0) / (2 * (q 1)^2) +
      ∑ i, log (selection (q 2) ((y i - q 0) / q 1)) := by
  rw [likelihood, log_prod (fun i _ ↦ (density_pos hq (hp i)).ne')]
  simp_rw [log_density hq (hp _)]
  rw [Finset.sum_add_distrib, Finset.sum_sub_distrib, Finset.sum_const, Finset.card_univ,
    Fintype.card_fin, nsmul_eq_mul, ← Finset.sum_div, rss_sum hn]

private theorem profiled (hn : 0 < n) {y : Fin n → ℝ} {q : V} (hq : q ∈ D)
    (hp : ∀ i, 0 < selection (q 2) ((y i - q 0) / q 1))
    (hr : (q 1) ^ 2 = rss (avg n y) (sq n y) (q 0)) :
    log (likelihood y q) =
      n * (K - 1/2) - n/2 * log (rss (avg n y) (sq n y) (q 0)) +
      ∑ i, log (selection (q 2) ((y i - q 0) / q 1)) := by
  rw [log_likelihood hn hq hp, ← hr, log_pow]
  have hq1 := hq.1.ne'
  push_cast
  field_simp
  ring

theorem hard_mem (hb : 0 < b) {y : Fin n → ℝ}
    (hv : b ^ 2 / 8 ≤ sq n y - (avg n y) ^ 2) : hard n y ∈ D := by
  exact ⟨sqrt_pos.mpr (rss_pos hb hv _), by norm_num [hard]⟩

private theorem hard_sel (hb : 0 < b) (hn : 0 < n) {y : Fin n → ℝ}
    (hv : b ^ 2 / 8 ≤ sq n y - (avg n y) ^ 2) (i : Fin n) :
    selection (hard n y 2) ((y i - hard n y 0) / hard n y 1) = 1 := by
  apply hard_selection (hard_mem hb hv) rfl
  change low n y ≤ y i
  simpa [low, hn] using first_le hn y i

theorem hard_pos (hb : 0 < b) (hn : 0 < n) {y : Fin n → ℝ}
    (hv : b ^ 2 / 8 ≤ sq n y - (avg n y) ^ 2) : 0 < likelihood y (hard n y) :=
  Finset.prod_pos fun i _ ↦ density_pos (hard_mem hb hv) (by rw [hard_sel hb hn hv]; norm_num)

private theorem hard_log (hb : 0 < b) (hn : 0 < n) {y : Fin n → ℝ}
    (hv : b ^ 2 / 8 ≤ sq n y - (avg n y) ^ 2) :
    log (likelihood y (hard n y)) =
      n * (K - 1/2) - n/2 * log (rss (avg n y) (sq n y) (low n y)) := by
  have hr : (hard n y 1)^2 = rss (avg n y) (sq n y) (hard n y 0) :=
    sq_sqrt (rss_pos hb hv _).le
  rw [profiled hn (hard_mem hb hv) (fun i ↦ by rw [hard_sel hb hn hv]; norm_num) hr]
  simp only [hard_sel hb hn hv, log_one, Finset.sum_const_zero, add_zero]
  rfl

private theorem width_bound {r u : ℝ} (hr : 0 < r) (hu : 0 < u) :
    K - log r - u / (2*r^2) ≤ K - 1/2 - 1/2 * log u := by
  have h := log_le_sub_one_of_pos (div_pos hu (sq_pos_of_pos hr))
  rw [log_div hu.ne' (sq_pos_of_pos hr).ne', log_pow] at h
  push_cast at h
  rw [show u / (2*r^2) = (u/r^2)/2 by ring]
  linarith

/-- On the positive hard face the profile maximum occurs at first contact. -/
theorem hard_max (hb : 0 < b) (hn : 0 < n) {y : Fin n → ℝ}
    (hv : b ^ 2 / 8 ≤ sq n y - (avg n y) ^ 2) (hm : low n y < avg n y)
    {q : V} (hq : q ∈ D) (hs : q 2 = 1) :
    likelihood y q ≤ likelihood y (hard n y) := by
  rcases le_or_gt (likelihood y q) 0 with h | hp
  · exact h.trans (hard_pos hb hn hv).le
  have hl := hard_support hn hq hs hp
  have he (i : Fin n) := hard_selection hq hs (hl.trans (first_le hn y i))
  have hl' : q 0 ≤ low n y := by simpa [low, hn] using hl
  have hcmp : rss (avg n y) (sq n y) (low n y) ≤ rss (avg n y) (sq n y) (q 0) := by
    unfold rss
    nlinarith [mul_nonneg (sub_nonneg.mpr hl') (sub_nonneg.mpr hm.le), sq_nonneg (low n y - q 0)]
  have hB := width_bound hq.1 (rss_pos hb hv (q 0))
  have hL := log_le_log (rss_pos hb hv _) hcmp
  apply (log_le_log_iff hp (hard_pos hb hn hv)).mp
  rw [log_likelihood hn hq (fun i ↦ by rw [he]; norm_num), hard_log hb hn hv]
  simp only [he, log_one, Finset.sum_const_zero, add_zero]
  rw [mul_div_assoc]
  have hN := Nat.cast_nonneg (α := ℝ) n
  linarith only [mul_le_mul_of_nonneg_left hB hN, mul_le_mul_of_nonneg_left hL hN]

private theorem hard_location (hb : 0 < b) (hn : 0 < n) {y : Fin n → ℝ}
    (hv : b ^ 2 / 8 ≤ sq n y - (avg n y) ^ 2) (hm : low n y < avg n y)
    {q : V} (hq : q ∈ D) (hs : q 2 = 1)
    (hr : (q 1) ^ 2 = rss (avg n y) (sq n y) (q 0))
    (hfit : likelihood y (hard n y) ≤ likelihood y q) : q 0 = low n y := by
  have hl := hard_support hn hq hs ((hard_pos hb hn hv).trans_le hfit)
  have he (i : Fin n) := hard_selection hq hs (hl.trans (first_le hn y i))
  have hl' : q 0 ≤ low n y := by simpa [low, hn] using hl
  apply hl'.eq_or_lt.resolve_right
  intro hh
  have hcmp : rss (avg n y) (sq n y) (low n y) < rss (avg n y) (sq n y) (q 0) := by
    unfold rss
    nlinarith [mul_pos (sub_pos.mpr hh) (sub_pos.mpr hm), sq_nonneg (low n y - q 0)]
  have hL := log_lt_log (rss_pos hb hv _) hcmp
  have hlog := log_le_log (hard_pos hb hn hv) hfit
  rw [hard_log hb hn hv, profiled hn hq (fun i ↦ by rw [he]; norm_num) hr] at hlog
  simp only [he, log_one, Finset.sum_const_zero, add_zero] at hlog
  linarith only [mul_lt_mul_of_pos_left hL (Nat.cast_pos.mpr hn : (0 : ℝ) < n), hlog]

private theorem smooth_gain (hb : 0 < b) (hn : 0 < n) {y : Fin n → ℝ}
    (hv : b ^ 2 / 8 ≤ sq n y - (avg n y) ^ 2) {q : V} (hq : q ∈ D)
    (hs : q 2 ∈ Ioo (0 : ℝ) 1)
    (hr : (q 1) ^ 2 = rss (avg n y) (sq n y) (q 0)) :
    0 < likelihood y q ∧ objective b n y (point b n y q) =
      log (likelihood y q) - log (likelihood y (hard n y)) := by
  have hc : 0 < n * c b := mul_pos (Nat.cast_pos.mpr hn) (c_pos hb)
  have ht : 0 < transition q :=
    div_pos (mul_pos hq.1 (sub_pos.mpr hs.2)) hs.1
  have hp (i : Fin n) : 0 < selection (q 2) ((y i - q 0) / q 1) := by
    rw [selection_transition hq hs]
    exact cdf_pos _
  refine ⟨Finset.prod_pos fun i _ ↦ density_pos hq (hp i), ?_⟩
  have he (i : Fin n) :
      (n*c b*(y i - low n y) - n*c b*(q 0 - low n y)) / (n*c b*transition q) =
      (y i - q 0) / transition q := by
    rw [← mul_sub, sub_sub_sub_cancel_right, mul_div_mul_left _ _ hc.ne']
  have hl : low n y + n*c b*(q 0 - low n y)/(n*c b) = q 0 := by
    rw [mul_div_cancel_left₀ _ hc.ne']
    ring
  rw [profiled hn hq hp hr, hard_log hb hn hv]
  simp only [objective, point, ite_eq_left (mul_pos hc ht), gain, hl,
    max_eq_right (rss_floor hv _), he, selection_transition hq hs, loss, Finset.sum_neg_distrib]
  ring

/-- Every chart trial is an actual physical competitor. -/
theorem realize (hb : 0 < b) (hn : 0 < n) {y : Fin n → ℝ}
    (hv : b ^ 2 / 8 ≤ sq n y - (avg n y) ^ 2) {p : Point}
    (hp : p ∈ insert (0 : Point) (chart n)) :
    ∃ q ∈ D, 0 < likelihood y q ∧ objective b n y p =
      log (likelihood y q) - log (likelihood y (hard n y)) := by
  rcases hp with rfl | hp
  · exact ⟨hard n y, hard_mem hb hv, hard_pos hb hn hv, by simp [objective]⟩
  let C := n*c b
  have hc : 0 < C := mul_pos (Nat.cast_pos.mpr hn) (c_pos hb)
  let l := low n y + p.1/C
  let r := sqrt (rss (avg n y) (sq n y) l)
  let t := p.2/C
  let q : V := WithLp.toLp 2 ![l, r, r/(r+t)]
  have hr : 0 < r := sqrt_pos.mpr (rss_pos hb hv l)
  have ht : 0 < t := div_pos hp.1 hc
  have hrt : 0 < r+t := by positivity
  have hs : q 2 ∈ Ioo (0 : ℝ) 1 :=
    ⟨div_pos hr hrt, (div_lt_one hrt).mpr (lt_add_of_pos_right _ ht)⟩
  have hq : q ∈ D := ⟨hr, le_trans (by norm_num : (-1 : ℝ) ≤ 0) hs.1.le, hs.2.le⟩
  have htr : transition q = t := by
    change r*(1-r/(r+t))/(r/(r+t)) = t
    field_simp
    ring
  have he : point b n y q = p := by
    apply Prod.ext
    · change C*(low n y + p.1/C - low n y) = p.1
      rw [add_sub_cancel_left, mul_div_cancel₀ _ hc.ne']
    · change C*transition q = p.2
      rw [htr, show t = p.2/C from rfl, mul_div_cancel₀ _ hc.ne']
  refine ⟨q, hq, ?_⟩
  rw [← he]
  exact smooth_gain hb hn hv hq hs (sq_sqrt (rss_pos hb hv l).le)

private theorem physical_chart (hb : 0 < b) (hn : 0 < n) {y : Fin n → ℝ}
    (hv : b ^ 2 / 8 ≤ sq n y - (avg n y) ^ 2) (hm : low n y < avg n y)
    (hl : 0 ≤ low n y) {q : V} (hq : q ∈ D)
    (hfit : ∀ p ∈ D, likelihood y p ≤ likelihood y q)
    (hs : 0 < q 2) (hc : c b * q 0 ≤ 1 / 40)
    (hr : (q 1) ^ 2 = rss (avg n y) (sq n y) (q 0)) :
    point b n y q ∈ insert (0 : Point) (chart n) ∧
      (point b n y q = 0 ↔ q 2 = 1) ∧
      objective b n y (point b n y q) =
        log (likelihood y q) - log (likelihood y (hard n y)) := by
  have hN : (0 : ℝ) < n := Nat.cast_pos.mpr hn
  have hC := mul_pos hN (c_pos hb)
  rcases hq.2.2.eq_or_lt with he | he
  · have H := hfit _ (hard_mem hb hv)
    have hlq := hard_location hb hn hv hm hq he hr H
    have ht := (transition_zero_iff hq hs).mpr he
    have hzero : point b n y q = 0 := by simp [point, hlq, ht]
    have heq := le_antisymm (hard_max hb hn hv hm hq he) H
    exact ⟨hzero ▸ Set.mem_insert _ _, iff_of_true hzero he, by simp [hzero, heq, objective]⟩
  · have ht : 0 < (point b n y q).2 :=
      mul_pos hC (div_pos (mul_pos hq.1 (sub_pos.mpr he)) hs)
    have hd : (point b n y q).1 ≤ (n : ℝ)/40 := by
      change n*c b*(q 0 - low n y) ≤ (n : ℝ)/40
      linarith only [mul_le_mul_of_nonneg_left hc hN.le, mul_nonneg hC.le hl]
    have hne : point b n y q ≠ 0 := fun h ↦ ht.ne' (congrArg Prod.snd h)
    exact ⟨Or.inr ⟨ht, hd⟩, iff_of_false hne he.ne, (smooth_gain hb hn hv hq ⟨hs, he⟩ hr).2⟩

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- All global fits satisfying the local conditions solve the chart exactly,
including at the hard endpoint. -/
theorem profile (hb : 0 < b) (s : IIDSample P (Q b)) (hn : 0 < n) (ω : Ω)
    (hx : ∀ i, 0 < s.obs i ω) {q : V} (hf : globalFit s n ω q)
    (hs : 0 < q 2) (hc : c b * q 0 ≤ 1 / 40) :
    let y := fun i : Fin n ↦ s.obs i ω
    b^2/8 ≤ sq n y - (avg n y)^2 → low n y < avg n y →
    point b n y q ∈ insert (0 : Point) (chart n) ∧
    IsMaxOn (objective b n y) (insert 0 (chart n)) (point b n y q) ∧
    (point b n y q = 0 ↔ q 2 = 1) ∧
    objective b n y (point b n y q) = log (likelihood y q) - log (likelihood y (hard n y)) := by
  intro y hv hm
  have hl : 0 ≤ low n y := by
    obtain ⟨i, hi⟩ := first_witness hn y
    rw [low, dite_eq_left hn, hi]
    exact (hx i).le
  have hfit (p : V) (hp : p ∈ D) : likelihood y p ≤ likelihood y q := by
    unfold likelihood y
    rw [Fin.prod_univ_eq_prod_range (fun i ↦ density (s.obs i ω) p) n,
      Fin.prod_univ_eq_prod_range (fun i ↦ density (s.obs i ω) q) n]
    exact hf.2 p hp
  have hr : (q 1)^2 = rss (avg n y) (sq n y) (q 0) := by
    have h := profile_eq s hn ω hx hf hs
    unfold HalfNormalProfileRate.quadraticMean empiricalMean at h
    simp only [smul_eq_mul, id_eq] at h
    unfold rss avg SkewNormalChart.sq y
    rw [Fin.sum_univ_eq_sum_range (fun i ↦ (s.obs i ω)^2) n,
      Fin.sum_univ_eq_sum_range (fun i ↦ s.obs i ω) n]
    linarith only [h]
  obtain ⟨hmem, he, hgain⟩ := physical_chart hb hn hv hm hl hf.1 hfit hs hc hr
  refine ⟨hmem, ?_, he, hgain⟩
  intro p hp
  obtain ⟨v, hvD, hpv, heq⟩ := realize hb hn hv hp
  change objective b n y p ≤ objective b n y (point b n y q)
  rw [hgain, heq]
  exact sub_le_sub (log_le_log hpv (hfit v hvD)) le_rfl

end Asymptotics.SkewNormalProfile
