module

public import Asymptotics.Families.GEVRegular
public import Asymptotics.Families.FrechetMajorant
public import UnivariateML.Family.Weibull

set_option linter.style.header false

public section

open Set Filter Topology

namespace Asymptotics.GEVRegular

/-- The negative-shape chart is an ordinary shifted Weibull law on
reflected observations. The shape is the positive inverse edge index. -/
@[expose] noncomputable def negativeShape (p : Param) : ℝ := -p.2.2⁻¹

@[expose] noncomputable def negativeScale (p : Param) : ℝ := -p.2.1/p.2.2

theorem negative_supportArg_eq {p : Param} (hp : p ∈ Endpoint.GEV.fitDomain)
    (hξ : p.2.2 < 0) (d : ℝ) :
    supportArg d p=(d-endpoint p)/negativeScale p := by
  unfold supportArg endpoint negativeScale
  field_simp [hp.1.ne',hξ.ne]
  <;> ring

theorem negative_log_eq_weibull {p : Param} (hp : p ∈ Endpoint.GEV.fitDomain)
    (hξ : p.2.2 < 0) {d : ℝ} (hd : endpoint p < d) :
    finiteLog d p=UnivariateML.Weibull.logDensity (negativeShape p)
      (negativeScale p) (d-endpoint p) := by
  have hk : 0<negativeShape p := neg_pos.mpr (inv_lt_zero.mpr hξ)
  have hs : 0<negativeScale p := div_pos_of_neg_of_neg (neg_neg_of_pos hp.1) hξ
  have hm : negativeScale p/negativeShape p=p.2.1 := by
    unfold negativeScale negativeShape
    field_simp [hξ.ne]
  unfold finiteLog UnivariateML.Weibull.logDensity
  rw [negative_supportArg_eq hp hξ,Real.rpow_def_of_pos (div_pos (sub_pos.mpr hd) hs),
    ← hm,Real.log_div hs.ne' hk.ne']
  unfold negativeShape
  simp only [div_eq_mul_inv,one_mul]
  ring

/-- On the regular negative stratum alpha>2, the log-Weibull density
increases on the interval up to half its scale. -/
theorem weibull_monotone_small_gap {a s : ℝ} (ha : 2 ≤ a) (hs : 0 < s) :
    MonotoneOn (UnivariateML.Weibull.logDensity a s) (Ioc 0 (s/2)) := by
  have hd (y : ℝ) (hy : 0 < y) : HasDerivAt (UnivariateML.Weibull.logDensity a s)
      ((a-1-a*(y/s)^a)/y) y := by
    have hb := div_pos hy hs
    have h := ((hasDerivAt_id y).div_const s)
    have hlog := h.log hb.ne'
    have hpow := h.rpow_const (p:=a) (Or.inl hb.ne')
    have H := ((hlog.const_mul (a-1)).const_add (Real.log a-Real.log s)).sub hpow
    convert H using 1
    · rfl
    · simp only [id_eq]
      rw [Real.rpow_sub hb,Real.rpow_one]
      field_simp [hy.ne',hs.ne']
  apply monotoneOn_of_deriv_nonneg (convex_Ioc _ _)
  · intro y hy
    exact (hd y hy.1).continuousAt.continuousWithinAt
  · intro y hy
    exact (hd y (interior_subset hy).1).differentiableAt.differentiableWithinAt
  · intro y hy
    have hyy : y ∈ Ioc 0 (s/2) := interior_subset hy
    rw [(hd y hyy.1).deriv]
    have hb : 0<y/s := div_pos hyy.1 hs
    have hc : y/s≤1/2 := by rw [div_le_iff₀ hs]; linarith [hyy.2]
    have he : (y/s)^a≤1/4 := by
      calc
        _ ≤ (1/2:ℝ)^a := Real.rpow_le_rpow hb.le hc (by linarith)
        _ ≤ (1/2:ℝ)^(2:ℝ) := Real.rpow_le_rpow_of_exponent_ge (by norm_num) (by norm_num) ha
        _ = _ := by norm_num [Real.rpow_two]
    apply div_nonneg _ hyy.1.le
    nlinarith

/-- The same smooth-gap construction supplies an upper extension for
feasible negative-shape GEV competitors in the regular Weibull chart. -/
theorem negative_log_le_majorant {a s h y : ℝ} (ha : 2 ≤ a)
    (hs : 0<s) (hh : 0<h) (hcut : h≤s/2) (hy : 0<y) :
    UnivariateML.Weibull.logDensity a s y ≤
      UnivariateML.Weibull.logDensity a s (Frechet.smoothGap h y) := by
  by_cases hhy : h≤y
  · rw [Frechet.smoothGap_eq hh hhy]
  · exact weibull_monotone_small_gap ha hs
      ⟨hy,(le_of_not_ge hhy).trans hcut⟩
      ⟨Frechet.smoothGap_pos hh y,(Frechet.smoothGap_le_cutoff hh hy.le
        (le_of_not_ge hhy)).trans hcut⟩ (Frechet.smoothGap_ge hh y)

end Asymptotics.GEVRegular

end
