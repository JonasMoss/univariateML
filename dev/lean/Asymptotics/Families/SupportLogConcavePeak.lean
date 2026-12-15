module

public import Mathlib.Analysis.Convex.Function
public import Mathlib.MeasureTheory.Measure.Lebesgue.Basic
import Mathlib.Analysis.SpecialFunctions.Pow.Asymptotics
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Ring
public import Mathlib.MeasureTheory.Integral.Bochner.Set

set_option linter.style.header false

/-!
# Peak bounds for competing log-concave densities

Separated sample windows force a common height bound above each likelihood
benchmark. The bound is uniform in the lower endpoint of the support.

## Deviations

The sample must be strictly inside the candidate support and have the
stated lower bound for mean absolute deviation about every point.
-/

@[expose] public section
open Real Set MeasureTheory Filter Topology
open scoped ENNReal
namespace Asymptotics.SupportLogConcavePeak
theorem peak_mul_distance_le_on {f : ℝ → ℝ} {a m y : ℝ}
    (hconc : ConcaveOn ℝ (Ioi a) f) (hm0 : a < m) (hy0 : a < y) (hm : f y ≤ f m)
    (hi : IntegrableOn (fun z ↦ exp (f z)) (Ioi a) volume)
    (hn : (∫ z in Ioi a, exp (f z)) = 1) :
    exp (f m) * |y - m| ≤ exp 1 * (1 + (f m - f y)) := by
  let d := f m - f y
  have hd : 0 ≤ d := sub_nonneg.mpr hm
  have hden : 0 < 1 + d := by linarith
  let t := (1 + d)⁻¹
  have ht : 0 < t := inv_pos.mpr hden
  let b := m + t * (y - m)
  let S := Icc (min m b) (max m b)
  have hlower (z : ℝ) (hz : z ∈ S) : exp (f m - 1) ≤ exp (f z) := by
    by_cases he : y = m
    · have hz' : z = m := by simpa [S, b, he] using hz
      rw [hz']
      exact exp_le_exp.mpr (by linarith)
    let u := (z - m) / (y - m)
    have hub : 0 ≤ u ∧ u ≤ t := by
      rcases lt_or_gt_of_ne he with hy | hy
      · have hb : b ≤ m := by
          dsimp [b]
          linarith [mul_nonpos_of_nonneg_of_nonpos ht.le (sub_nonpos.mpr hy.le)]
        have hz' : b ≤ z ∧ z ≤ m := by simpa [S, min_eq_right hb, max_eq_left hb] using hz
        refine ⟨div_nonneg_of_nonpos (sub_nonpos.mpr hz'.2) (sub_nonpos.mpr hy.le),
          (div_le_iff_of_neg (sub_neg.mpr hy)).mpr ?_⟩
        exact le_sub_iff_add_le.mpr (by simpa [b, add_comm] using hz'.1)
      · have hb : m ≤ b := by
          dsimp [b]
          linarith [mul_nonneg ht.le (sub_nonneg.mpr hy.le)]
        have hz' : m ≤ z ∧ z ≤ b := by simpa [S, min_eq_left hb, max_eq_right hb] using hz
        refine ⟨div_nonneg (sub_nonneg.mpr hz'.1) (sub_nonneg.mpr hy.le),
          (div_le_iff₀ (sub_pos.mpr hy)).mpr ?_⟩
        linarith only [show z ≤ m + t * (y - m) from hz'.2]
    have ht1 : t ≤ 1 := (inv_le_one₀ hden).mpr (by linarith)
    have hz' : (1 - u) * m + u * y = z := by
      dsimp [u]
      field_simp [sub_ne_zero.mpr he]
      ring
    have h := hconc.2 hm0 hy0
      (sub_nonneg.mpr (hub.2.trans ht1)) hub.1 (show 1 - u + u = 1 by ring)
    change (1 - u) * f m + u * f y ≤ f ((1 - u) * m + u * y) at h
    rw [hz'] at h
    have htd : t * d ≤ 1 := by
      dsimp [t]
      rw [← div_eq_inv_mul, div_le_iff₀ hden]
      linarith
    apply exp_le_exp.mpr
    nlinarith only [h, (mul_le_mul_of_nonneg_right hub.2 hd).trans htd,
      show d = f m - f y from rfl]
  have ht1 : t ≤ 1 := (inv_le_one₀ hden).mpr (by linarith)
  have hb0 : a<b := by
    dsimp [b]
    nlinarith only [mul_nonneg (sub_nonneg.mpr ht1) (sub_nonneg.mpr hm0.le),
      mul_pos ht (sub_pos.mpr hy0)]
  have hS : S⊆Ioi a := fun z hz ↦ (lt_min hm0 hb0).trans_le hz.1
  have hiS := hi.mono_set hS
  have hle := setIntegral_mono_on (μ := volume)
    (integrableOn_const (by simp [S] : volume S ≠ ⊤))
    hiS (measurableSet_Icc (a := min m b) (b := max m b)) hlower
  have hmass := setIntegral_mono_set hi (ae_of_all _ fun z ↦ (exp_pos (f z)).le)
    (Filter.Eventually.of_forall hS)
  rw [hn] at hmass
  have hlen : max m b - min m b = t * |y - m| := by
    rw [max_sub_min_eq_abs]
    rw [show b - m = t * (y - m) by dsimp [b]; ring, abs_mul, abs_of_pos ht]
  rw [setIntegral_const, measureReal_def, volume_Icc,
    ENNReal.toReal_ofReal (sub_nonneg.mpr (le_trans (min_le_left _ _) (le_max_left _ _))),
    hlen, smul_eq_mul, exp_sub] at hle
  have hbound := hle.trans hmass
  dsimp [t] at hbound
  have he := exp_pos (1 : ℝ)
  rw [show (1 + d)⁻¹ * |y - m| * (exp (f m) / exp 1) =
      (exp (f m) * |y - m|) / (exp 1 * (1 + d)) by
        field_simp [he.ne', hden.ne']] at hbound
  simpa using (div_le_iff₀ (mul_pos he hden)).mp hbound


theorem peak_mul_distance_le {f : ℝ → ℝ} {m y : ℝ}
    (hconc : ConcaveOn ℝ (Ioi 0) f) (hm0 : 0 < m) (hy0 : 0 < y) (hm : f y ≤ f m)
    (hi : IntegrableOn (fun z ↦ exp (f z)) (Ioi 0) volume)
    (hn : (∫ z in Ioi 0, exp (f z)) = 1) :
    exp (f m) * |y - m| ≤ exp 1 * (1 + (f m - f y)) :=
  peak_mul_distance_le_on hconc hm0 hy0 hm hi hn

theorem uniform_peak_at_sample_dominator_on {c d : ℝ} (hd : 0 < d) :
    ∃ B M : ℝ, ∀ (a : ℝ) {n : ℕ} (y : Fin n → ℝ) (_hn : 0<n)
      (f : ℝ→ℝ) (m : ℝ), a<m → (∀ i,a<y i) →
      ConcaveOn ℝ (Ioi a) f → IntegrableOn (fun z ↦ exp (f z)) (Ioi a) volume →
      (∫ z in Ioi a, exp (f z))=1 → (∀ i,f (y i)≤f m) →
      (∀ m : ℝ, d*(1+|m|) ≤ (∑ i, |y i-m|)/n) →
      c ≤ (∑ i, f (y i))/n →
      exp c ≤ exp (f m) ∧
      exp (f m) ≤ B ∧ |m|≤M := by
  let R (H : ℝ) := exp 1*((1-c)/H+log H/H)
  have hlog : Tendsto (fun H : ℝ ↦ log H/H) atTop (𝓝 0) := by
    simpa using tendsto_pow_log_div_mul_add_atTop 1 0 1 one_ne_zero
  have hR : Tendsto R atTop (𝓝 0) := by
    simpa [R,div_eq_mul_inv] using
      (((tendsto_inv_atTop_zero.const_mul (1-c)).add hlog).const_mul (exp 1))
  obtain ⟨B₀,hB₀⟩ := eventually_atTop.mp (hR.eventually (Iio_mem_nhds hd))
  let B := max B₀ (exp c)
  have hB : 0<B := (exp_pos c).trans_le (le_max_right _ _)
  refine ⟨B, exp 1*(1+log B-c)/(exp c*d), ?_⟩
  intro a n y hn f m hm0 hy0 hconc hi hnorm hmode hdev hc
  let H := exp (f m)
  have hH : 0<H := exp_pos _
  have hn' : (0:ℝ)<n := by exact_mod_cast hn
  have hm : c≤f m := by
    have h := Finset.sum_le_sum (s:=Finset.univ) (fun i _ ↦ hmode i)
    simp only [Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul] at h
    exact (mul_le_mul_iff_right₀ hn').mp (by
      simpa only [mul_comm] using ((le_div_iff₀ hn').mp hc).trans h)
  have hcl : exp c≤H := exp_le_exp.mpr hm
  have hh (i : Fin n) : H*|y i-m|≤exp 1*(1+(f m-f (y i))) :=
    peak_mul_distance_le_on hconc hm0 (hy0 i) (hmode i) hi hnorm
  have hs := Finset.sum_le_sum (s:=Finset.univ) (fun i _ ↦ hh i)
  simp only [← Finset.mul_sum,Finset.sum_add_distrib,Finset.sum_sub_distrib,
    Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,mul_one] at hs
  have hz : H*(d*(1+|m|))≤exp 1*(1+log H-c) := by
    rw [show log H=f m from log_exp _]
    have hsum := (le_div_iff₀ hn').mp (hdev m)
    have ht : H*(d*(1+|m|)*(n:ℝ))≤H*(∑ i,|y i-m|) :=
      mul_le_mul_of_nonneg_left hsum hH.le
    have hc' := mul_le_mul_of_nonneg_left ((le_div_iff₀ hn').mp hc) (exp_pos 1).le
    have he : H*(d*(1+|m|))*(n:ℝ)≤(exp 1*(1+f m-c))*(n:ℝ) := by
      change exp 1*(c*(n:ℝ))≤exp 1*(∑ i, f (y i)) at hc'
      calc
        _ = H*(d*(1+|m|)*(n:ℝ)) := by ring
        _ ≤ _ := ht
        _ ≤ _ := hs
        _ ≤ _ := by nlinarith only [hc']
    exact (mul_le_mul_iff_left₀ hn').mp he
  have hpeak : H≤B := by
    by_contra! hb
    have hRlt : R H<d := hB₀ H ((le_max_left _ _).trans hb.le)
    have hsmall : H*d≤H*(d*(1+|m|)) :=
      mul_le_mul_of_nonneg_left (by nlinarith only [mul_nonneg hd.le (abs_nonneg m)]) hH.le
    have h : d≤exp 1*(1+log H-c)/H :=
      (le_div_iff₀ hH).mpr (by simpa only [mul_comm d H] using hsmall.trans hz)
    have he : R H=exp 1*(1+log H-c)/H := by dsimp [R]; ring
    exact hRlt.not_ge (he ▸ h)
  refine ⟨hcl,hpeak,?_⟩
  have hr : exp c*d*|m|≤H*(d*(1+|m|)) := by
    calc
      _ ≤ H*d*|m| := by gcongr
      _ ≤ _ := by nlinarith only [mul_nonneg hH.le hd.le]
  apply (le_div_iff₀ (mul_pos (exp_pos c) hd)).mpr
  rw [mul_comm |m|]
  exact (hr.trans hz).trans (by gcongr)


theorem uniform_peak_at_sample_dominator {c d : ℝ} (hd : 0 < d) :
    ∃ B M : ℝ, ∀ {n : ℕ} (y : Fin n → ℝ) (_hn : 0<n)
      (f : ℝ→ℝ) (m : ℝ), 0<m → (∀ i,0<y i) →
      ConcaveOn ℝ (Ioi 0) f → IntegrableOn (fun z ↦ exp (f z)) (Ioi 0) volume →
      (∫ z in Ioi 0, exp (f z))=1 → (∀ i,f (y i)≤f m) →
      (∀ m : ℝ, d*(1+|m|) ≤ (∑ i, |y i-m|)/n) →
      c ≤ (∑ i, f (y i))/n →
      exp c ≤ exp (f m) ∧
      exp (f m) ≤ B ∧ |m|≤M := by
  obtain ⟨B,M,h⟩ := uniform_peak_at_sample_dominator_on (c:=c) hd
  exact ⟨B,M,h 0⟩

/-- All positive-gap densities on a normalized log-concave superlevel
have a common peak bound, even without assuming a mode is attained. -/
theorem uniform_peak_on {c d : ℝ} (hd : 0 < d) :
    ∃ B>0, ∀ (a : ℝ) {n : ℕ} (y : Fin n→ℝ) (_hn : 0<n)
      (f : ℝ→ℝ), (∀ i,a<y i) →
      ConcaveOn ℝ (Ioi a) f → IntegrableOn (fun z ↦ exp (f z)) (Ioi a) volume →
      (∫ z in Ioi a, exp (f z))=1 →
      (∀ m : ℝ, d*(1+|m|) ≤ (∑ i, |y i-m|)/n) →
      c ≤ (∑ i, f (y i))/n →
      ∀ m>a,exp (f m)≤B := by
  obtain ⟨B,M,hB⟩ := uniform_peak_at_sample_dominator_on (c:=c) hd
  refine ⟨max B 1,lt_of_lt_of_le zero_lt_one (le_max_right _ _),?_⟩
  intro a n y hn f hy hc hi hN hdev hL m hm
  by_cases h : ∀ i,f (y i)≤f m
  · exact ((hB a y hn f m hm hy hc hi hN h hdev hL).2.1).trans (le_max_left _ _)
  · push Not at h
    obtain ⟨i,hi'⟩ := h
    obtain ⟨j,hj,hmax⟩ := Finset.exists_max_image Finset.univ (fun i : Fin n ↦ f (y i))
      ⟨i,Finset.mem_univ i⟩
    have hdom (i : Fin n) : f (y i)≤f (y j) := hmax i (Finset.mem_univ i)
    exact (exp_le_exp.mpr (hi'.le.trans (hdom i))).trans
      (((hB a y hn f (y j) (hy j) hy hc hi hN hdom hdev hL).2.1).trans (le_max_left _ _))

theorem uniform_peak {c d : ℝ} (hd : 0 < d) :
    ∃ B>0, ∀ {n : ℕ} (y : Fin n→ℝ) (_hn : 0<n)
      (f : ℝ→ℝ), (∀ i,0<y i) →
      ConcaveOn ℝ (Ioi 0) f → IntegrableOn (fun z ↦ exp (f z)) (Ioi 0) volume →
      (∫ z in Ioi 0, exp (f z))=1 →
      (∀ m : ℝ, d*(1+|m|) ≤ (∑ i, |y i-m|)/n) →
      c ≤ (∑ i, f (y i))/n →
      ∀ m>0,exp (f m)≤B := by
  obtain ⟨B,hB,h⟩ := uniform_peak_on (c:=c) hd
  exact ⟨B,hB,h 0⟩

end Asymptotics.SupportLogConcavePeak
