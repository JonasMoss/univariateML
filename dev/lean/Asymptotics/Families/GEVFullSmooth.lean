module

public import Asymptotics.Families.GEVFullDefs
public import Asymptotics.Families.GEVFullMoment
import Asymptotics.Local.MovingSupport
import all Asymptotics.Endpoint.GEVScore

set_option linter.style.header false

/-!
# Quadratic expansion after optimizing the GEV distance scale

At the true endpoint, optimizing adds a smooth function of the empirical
power mean. Expand that function on the segment between its values at
the true and fitted exponents. Both the linear and quadratic errors then
vanish at the lower bound, even if the empirical mean differs from one.

## Deviations

At the true endpoint the error is uniform on a one-sided neighborhood
when the normalized mean fluctuation is bounded.
-/

@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory

namespace Asymptotics.Endpoint.GEV.UnitFull

open Face

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {n : ℕ} {a C δ c p v d : ℝ}

private theorem near_ratio (c : ℝ) (C : ℝ) (hδ : 0 < δ) :
    ∃ r > (0 : ℝ), ∀ p v u : ℝ, |p - 1| < r → |v - c| < r → |u| < r →
      0 < p + u * v ∧ |v / (p + u * v) - c| * C ≤ δ ∧
        |(v / (p + u * v)) ^ 2 - c ^ 2| ≤ δ := by
  let f (x : ℝ × ℝ × ℝ) := x.1 + x.2.2 * x.2.1
  let g (x : ℝ × ℝ × ℝ) := x.2.1 / f x
  let x₀ : ℝ × ℝ × ℝ := (1,c,0)
  have hf : ContinuousAt f x₀ := by unfold f; fun_prop
  have hf₀ : f x₀ = 1 := by simp [f,x₀]
  have hg : ContinuousAt g x₀ := by unfold g; fun_prop (disch := simp [hf₀])
  have hg₀ : g x₀ = c := by simp [g,x₀,f]
  have h₁ : ContinuousAt (fun x ↦ |g x - c| * C) x₀ := by fun_prop
  have h₂ : ContinuousAt (fun x ↦ |(g x) ^ 2 - c ^ 2|) x₀ := by fun_prop
  have h : ∀ᶠ x in 𝓝 x₀, 0 < f x ∧ |g x - c| * C ≤ δ ∧ |(g x) ^ 2 - c ^ 2| ≤ δ := by
    filter_upwards [hf.eventually (Ioi_mem_nhds (by simp [hf₀] : 0 < f x₀)),
      h₁.eventually (Iio_mem_nhds (show |g x₀ - c| * C < δ by simpa [hg₀] using hδ)),
      h₂.eventually (Iio_mem_nhds (show |(g x₀) ^ 2 - c ^ 2| < δ by simpa [hg₀] using hδ))]
      with x h₀ h₁' h₂'
    exact ⟨h₀,le_of_lt h₁',le_of_lt h₂'⟩
  obtain ⟨r,hr,he⟩ := Metric.mem_nhds_iff.mp h
  refine ⟨r,hr,fun x y z hx hy hz ↦ he (a := (x,y,z)) ?_⟩
  simpa only [Metric.mem_ball, Prod.dist_eq, Real.dist_eq, x₀, sub_zero, max_lt_iff]
    using And.intro hx (And.intro hy hz)

private theorem correction (hδ : 0 < δ)
    (h : ∀ x ∈ Icc (0 : ℝ) 1, 0 < p + x * d * v ∧ |v / (p + x * d * v) - c| * C ≤ δ ∧
      |(v / (p + x * d * v)) ^ 2 - c ^ 2| ≤ δ) :
    |(p + d * v - 1 - log (p + d * v)) - (p - 1 - log p) -
      (p - 1) * (v / p) * d - c ^ 2 * d ^ 2 / 2| ≤ δ * d ^ 2 := by
  let y (x : ℝ) := p + x * d * v
  have dy (x) : HasDerivAt y (d * v) x := by
    simpa only [one_mul] using ((((hasDerivAt_id' x).mul_const d).mul_const v).const_add p)
  have H := MovingSupport.scalar_segment_remainder
    (f := fun x ↦ y x - 1 - log (y x))
    (g := fun x ↦ (y x - 1) * (v / y x) * d)
    (h := fun x ↦ (v / y x) ^ 2 * d ^ 2)
    (c := c ^ 2 * d ^ 2) (ε := δ * d ^ 2) (by positivity)
    (by
      intro x hx
      have hy : 0 < y x := (h x hx).1
      convert ((dy x).sub_const 1).sub ((dy x).log hy.ne') using 1
      field_simp)
    (by
      intro x hx
      have hy : 0 < y x := (h x hx).1
      convert (((dy x).sub_const 1).mul ((hasDerivAt_const x v).div (dy x) hy.ne')).mul_const d
        using 1
      simp only [Pi.div_apply]
      field_simp
      ring)
    (by
      intro x hx
      rw [← sub_mul, abs_mul, abs_of_nonneg (sq_nonneg d)]
      exact mul_le_mul_of_nonneg_right (h x hx).2.2 (sq_nonneg _))
  simpa only [y, zero_mul, one_mul, add_zero] using H

private theorem scaled_correction {y : ℝ} (hδ : 0 < δ) (hd : 0 ≤ d) (hy : |y| ≤ C)
    (hp : sqrt n * (p - 1) = y)
    (h : ∀ x ∈ Icc (0 : ℝ) 1, 0 < p + x * d * v ∧ |v / (p + x * d * v) - c| * C ≤ δ ∧
      |(v / (p + x * d * v)) ^ 2 - c ^ 2| ≤ δ) :
    let t := sqrt n * d
    |2 * (n * (p + d * v - 1 - log (p + d * v)) - n * (p - 1 - log p)) -
      (2 * y * c * t + c ^ 2 * t ^ 2)| ≤ 2 * δ * t ^ 2 + 2 * δ * t := by
  intro t
  have ht : 0 ≤ t := by unfold t; positivity
  have h₀ : |v / p - c| * C ≤ δ := by
    simpa only [zero_mul, add_zero] using (h 0 ⟨le_rfl,zero_le_one⟩).2.1
  have h₁ : |2 * y * (v / p - c) * t| ≤ 2 * δ * t := by
    rw [abs_mul, abs_mul, abs_mul, abs_of_nonneg ht, abs_of_pos (by norm_num : (0 : ℝ) < 2),
      mul_assoc 2, mul_comm |y|]
    exact mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_left
      ((mul_le_mul_of_nonneg_left hy (abs_nonneg _)).trans h₀) (by norm_num)) ht
  have h₂ := mul_le_mul_of_nonneg_left (correction hδ h)
    (show (0 : ℝ) ≤ 2 * n by positivity)
  rw [← abs_of_nonneg (show (0 : ℝ) ≤ 2 * n by positivity), ← abs_mul,
    abs_of_nonneg (show (0 : ℝ) ≤ 2 * n by positivity)] at h₂
  have h₃ : 2 * (n : ℝ) * (δ * d ^ 2) = 2 * δ * t ^ 2 := by
    unfold t
    rw [mul_pow, sq_sqrt (by positivity)]
    ring
  rw [h₃] at h₂
  refine le_trans ?_ (add_le_add h₂ h₁)
  refine le_trans ?_ (abs_add_le _ _)
  apply le_of_eq
  congr 1
  rw [← hp]
  unfold t
  rw [← sq_sqrt (show (0 : ℝ) ≤ n by positivity), sqrt_sq (sqrt_nonneg _)]
  ring

private theorem combine {B F I J t u z y : ℝ} (ht : 0 ≤ t) (hδ : 0 < δ)
    (hI : I = J - c ^ 2) (hz : I * z = J * u + c * y)
    (hB : |2 * B - J * (2 * u * t - t ^ 2)| ≤ 2 * δ * t ^ 2)
    (hF : |2 * F - (2 * y * c * t + c ^ 2 * t ^ 2)| ≤ 2 * δ * t ^ 2 + 2 * δ * t) :
    |2 * (B + F) - I * (2 * z * t - t ^ 2)| ≤ 4 * δ * (t + t ^ 2) := by
  rw [show 2 * (B + F) - I * (2 * z * t - t ^ 2) =
      2 * B - J * (2 * u * t - t ^ 2) + (2 * F - (2 * y * c * t + c ^ 2 * t ^ 2)) by
        linear_combination -2 * t * hz + t ^ 2 * hI]
  exact (abs_add_le _ _).trans ((add_le_add hB hF).trans (by linarith [mul_nonneg hδ.le ht]))

theorem uniform_expansion [IsProbabilityMeasure P] (ha : 0 < a)
    (s : IIDSample P (distanceLaw a 1)) {C ε : ℝ} (hC : 0 < C) (hε : 0 < ε) :
    ∃ η > (0 : ℝ), ∀ᶠ nw in highProbability P,
      let D := fun i : Fin nw.1 ↦ s.obs i nw.2
      |base s nw.1 nw.2 / a| ≤ C → ∀ b : ℝ, 1 ≤ b → b < 1 + η →
        let t := sqrt nw.1 * (b - 1)
        |2 * (objective D a 0 b - objective D a 0 1) -
          info a * (2 * step s nw.1 nw.2 * t - t ^ 2)| ≤ ε * (t + t ^ 2) := by
  let δ := ε / 4
  have hδ : 0 < δ := by positivity
  obtain ⟨r,hr,hr'⟩ := near_ratio (cross a) C hδ
  obtain ⟨ρ,hρ,hvar⟩ := uniform_moment ha s (r / 2) (half_pos hr)
  obtain ⟨R,hR,hcur⟩ := UnitLocation.uniform_curvature ha s hδ
  obtain ⟨_,_,hdep⟩ := UnitScale.uniform_drift ha s
  obtain ⟨_,_,hdata⟩ := hdep 1 one_pos
  let η := min (min ρ R) r
  have hηρ : η ≤ ρ := (min_le_left _ _).trans (min_le_left _ _)
  have hηR : η ≤ R := (min_le_left _ _).trans (min_le_right _ _)
  have hηr : η ≤ r := min_le_right _ _
  refine ⟨η, by unfold η; positivity, ?_⟩
  have hN := Real.tendsto_sqrt_atTop.comp (tendsto_natCast_atTop_atTop (R := ℝ))
  filter_upwards [hvar, hcur, hdata, highProbability_atTop P (eventually_gt_atTop (0 : ℕ)),
    highProbability_atTop P (hN.eventually (eventually_gt_atTop (C / r)))]
    with nw hvar' hcur' hdata' hn hsize
  rcases nw with ⟨n,w⟩
  dsimp only [Function.comp_apply] at *
  intro hy b hb hb'
  let D := fun i : Fin n ↦ s.obs i w
  let p := moment D a 0 1
  have hp : sqrt n * (p - 1) = base s n w / a := base_moment ha s n hn w
  have hp' : |p - 1| < r := by
    have hN' : 0 < sqrt (n : ℝ) := (div_pos hC hr).trans hsize
    apply lt_of_mul_lt_mul_left _ hN'.le
    rw [← abs_of_pos hN', ← abs_mul, hp, abs_of_pos hN']
    exact hy.trans_lt ((div_lt_iff₀ hr).mp hsize)
  obtain ⟨v,hv,hb0⟩ := hvar' b hb (by linarith only [hb',hηρ])
  have hF := scaled_correction (c := cross a) (v := v) hδ (sub_nonneg.mpr hb) hy hp
    (by
      intro x hx
      apply hr' p v _ hp' (hv.trans_lt (half_lt_self hr))
      rw [abs_of_nonneg (mul_nonneg hx.1 (sub_nonneg.mpr hb))]
      exact (mul_le_of_le_one_left (sub_nonneg.mpr hb) hx.2).trans_lt
        (by linarith only [hb',hηr]))
  have hB := UnitLocation.fixed_expansion ha s hn w hdata'.1 hb hδ
    (fun x hx ↦ hcur' x hx.1 (by linarith only [hx.2,hb',hηR]))
  have hz : info a * step s n w = UnitLocation.info a * UnitLocation.step s n w +
      cross a * (base s n w / a) := by
    rw [step_eq ha, UnitLocation.step, mul_div_cancel₀ _ (UnitLocation.info_pos ha).ne']
  have h := combine (mul_nonneg (sqrt_nonneg (n : ℝ)) (sub_nonneg.mpr hb)) hδ
    (show info a = UnitLocation.info a - cross a ^ 2 from rfl) hz hB hF
  rw [show 4 * δ = ε by unfold δ; ring] at h
  simp only [objective, add_zero, hb0, D, p] at h ⊢
  rwa [add_sub_add_comm]

end Asymptotics.Endpoint.GEV.UnitFull

end
