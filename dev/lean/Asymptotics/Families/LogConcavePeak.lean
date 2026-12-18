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

A lower bound on mean absolute deviation forces a common density bound
above each likelihood benchmark, uniformly over convex supports.

## Deviations

Observations must belong to the support. Included endpoints are allowed.
The candidate must integrate to one with respect to Lebesgue measure.
-/

@[expose] public section
open Real Set MeasureTheory Filter Topology
open scoped ENNReal
namespace Asymptotics.LogConcaveFit

theorem peak_mul_distance_le {D : Set ℝ} {f : ℝ → ℝ} {m y : ℝ}
    (hconc : ConcaveOn ℝ D f) (hm0 : m ∈ D) (hy0 : y ∈ D) (hm : f y ≤ f m)
    (hi : IntegrableOn (fun z ↦ exp (f z)) D volume)
    (hn : (∫ z in D, exp (f z)) = 1) :
    exp (f m) * |y - m| ≤ exp 1 * (1 + (f m - f y)) := by
  let d := f m - f y
  have hd : 0 ≤ d := sub_nonneg.mpr hm
  have hden : 0 < 1 + d := by linarith
  let t := (1 + d)⁻¹
  have ht : 0 < t := inv_pos.mpr hden
  let b := m + t * (y - m)
  let S := Icc (min m b) (max m b)
  have ht1 : t ≤ 1 := (inv_le_one₀ hden).mpr (by linarith)
  have hb : (1 - t) • m + t • y = b := by simp only [smul_eq_mul, b]; ring
  have hb0 : b ∈ D := hb ▸ hconc.1 hm0 hy0 (sub_nonneg.mpr ht1) ht.le (sub_add_cancel _ _)
  have hfb : f m - 1 ≤ f b := by
    have hc := hconc.2 hm0 hy0 (sub_nonneg.mpr ht1) ht.le (sub_add_cancel _ _)
    rw [hb, smul_eq_mul, smul_eq_mul] at hc
    have htd : t * d ≤ 1 := by
      dsimp [t]
      rw [← div_eq_inv_mul, div_le_iff₀ hden]
      linarith
    dsimp [d] at htd
    linarith only [hc, htd]
  have hseg : segment ℝ m b = S := segment_eq_uIcc m b
  have hS : S ⊆ D := hseg ▸ hconc.1.segment_subset hm0 hb0
  have hlower (z : ℝ) (hz : z ∈ S) : exp (f m - 1) ≤ exp (f z) := by
    rw [← hseg] at hz
    obtain ⟨u, v, hu, hv, huv, rfl⟩ := hz
    apply exp_le_exp.mpr
    refine le_trans ?_ (hconc.2 hm0 hb0 hu hv huv)
    simp only [smul_eq_mul]
    calc
      f m - 1 = (u + v) * (f m - 1) := by rw [huv, one_mul]
      _ ≤ _ := by rw [add_mul]; gcongr; linarith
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


theorem uniform_peak_at_sample_dominator {c d : ℝ} (hd : 0 < d) :
    ∃ B M : ℝ, ∀ {n : ℕ} (y : Fin n → ℝ) (_hn : 0<n)
      (D : Set ℝ) (f : ℝ→ℝ) (m : ℝ), m ∈ D → (∀ i,y i ∈ D) →
      ConcaveOn ℝ D f → IntegrableOn (fun z ↦ exp (f z)) D volume →
      (∫ z in D, exp (f z))=1 → (∀ i,f (y i)≤f m) →
      d ≤ (∑ i, |y i-m|)/n →
      c ≤ (∑ i, f (y i))/n →
      exp c ≤ exp (f m) ∧
      exp (f m) ≤ B ∧ (∑ i, |y i-m|)/n ≤ M := by
  let R (H : ℝ) := exp 1*((1-c)/H+log H/H)
  have hlog : Tendsto (fun H : ℝ ↦ log H/H) atTop (𝓝 0) := by
    simpa using tendsto_pow_log_div_mul_add_atTop 1 0 1 one_ne_zero
  have hR : Tendsto R atTop (𝓝 0) := by
    simpa [R,div_eq_mul_inv] using
      (((tendsto_inv_atTop_zero.const_mul (1-c)).add hlog).const_mul (exp 1))
  obtain ⟨B₀,hB₀⟩ := eventually_atTop.mp (hR.eventually (Iio_mem_nhds hd))
  let B := max B₀ (exp c)
  have hB : 0<B := (exp_pos c).trans_le (le_max_right _ _)
  refine ⟨B, exp 1*(1+log B-c)/exp c, ?_⟩
  intro n y hn D f m hm0 hy0 hconc hi hnorm hmode hdev hc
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
    peak_mul_distance_le hconc hm0 (hy0 i) (hmode i) hi hnorm
  have hs := Finset.sum_le_sum (s:=Finset.univ) (fun i _ ↦ hh i)
  simp only [← Finset.mul_sum,Finset.sum_add_distrib,Finset.sum_sub_distrib,
    Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,mul_one] at hs
  let r := (∑ i, |y i-m|)/n
  have hz : H*r≤exp 1*(1+log H-c) := by
    rw [show log H=f m from log_exp _]
    have hsum : r * (n:ℝ) = ∑ i, |y i-m| := div_mul_cancel₀ _ hn'.ne'
    have ht : H*(r*(n:ℝ))≤H*(∑ i,|y i-m|) :=
      mul_le_mul_of_nonneg_left hsum.le hH.le
    have hc' := mul_le_mul_of_nonneg_left ((le_div_iff₀ hn').mp hc) (exp_pos 1).le
    have he : H*r*(n:ℝ)≤(exp 1*(1+f m-c))*(n:ℝ) := by
      change exp 1*(c*(n:ℝ))≤exp 1*(∑ i, f (y i)) at hc'
      calc
        _ = H*(r*(n:ℝ)) := by ring
        _ ≤ _ := ht
        _ ≤ _ := hs
        _ ≤ _ := by nlinarith only [hc']
    exact (mul_le_mul_iff_left₀ hn').mp he
  have hpeak : H≤B := by
    by_contra! hb
    have hRlt : R H<d := hB₀ H ((le_max_left _ _).trans hb.le)
    have hsmall : H*d≤H*r :=
      mul_le_mul_of_nonneg_left hdev hH.le
    have h : d≤exp 1*(1+log H-c)/H :=
      (le_div_iff₀ hH).mpr (by simpa only [mul_comm d H] using hsmall.trans hz)
    have he : R H=exp 1*(1+log H-c)/H := by dsimp [R]; ring
    exact hRlt.not_ge (he ▸ h)
  refine ⟨hcl,hpeak,?_⟩
  apply (le_div_iff₀ (exp_pos c)).mpr
  rw [mul_comm]
  have hr : 0 ≤ r := hd.le.trans hdev
  exact ((mul_le_mul_of_nonneg_right hcl hr).trans hz).trans (by gcongr)

/-- All positive-gap densities on a normalized log-concave superlevel
have a common peak bound, even without assuming a mode is attained. -/
theorem uniform_peak {c d : ℝ} (hd : 0 < d) :
    ∃ B>0, ∀ {n : ℕ} (y : Fin n→ℝ) (_hn : 0<n)
      (D : Set ℝ) (f : ℝ→ℝ), (∀ i,y i ∈ D) →
      ConcaveOn ℝ D f → IntegrableOn (fun z ↦ exp (f z)) D volume →
      (∫ z in D, exp (f z))=1 →
      (∀ m : ℝ, d ≤ (∑ i, |y i-m|)/n) →
      c ≤ (∑ i, f (y i))/n →
      ∀ m ∈ D,exp (f m)≤B := by
  obtain ⟨B,M,hB⟩ := uniform_peak_at_sample_dominator (c:=c) hd
  refine ⟨max B 1,lt_of_lt_of_le zero_lt_one (le_max_right _ _),?_⟩
  intro n y hn D f hy hc hi hN hdev hL m hm
  by_cases h : ∀ i,f (y i)≤f m
  · exact ((hB y hn D f m hm hy hc hi hN h (hdev m) hL).2.1).trans (le_max_left _ _)
  · push Not at h
    obtain ⟨i,hi'⟩ := h
    obtain ⟨j,hj,hmax⟩ := Finset.exists_max_image Finset.univ (fun i : Fin n ↦ f (y i))
      ⟨i,Finset.mem_univ i⟩
    have hdom (i : Fin n) : f (y i)≤f (y j) := hmax i (Finset.mem_univ i)
    exact (exp_le_exp.mpr (hi'.le.trans (hdom i))).trans
      (((hB y hn D f (y j) (hy j) hy hc hi hN hdom (hdev (y j)) hL).2.1).trans (le_max_left _ _))

end Asymptotics.LogConcaveFit
