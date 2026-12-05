module

public import Asymptotics.Families.NIGNormalConeChart

set_option linter.style.header false

public section

open Filter Topology Real
namespace Asymptotics.NIGHeldNormalCompatibility
open NIGNormalConeChart

/-- The normal trace with finite held tilt and location has mean constrained
to mu + beta * variance. This is an exact compatibility condition on the
limiting normal, not a statement of LAN. -/
theorem held_normal_center {α δ γ : ℕ → ℝ} {β μ c v : ℝ}
    (ha : ∀ n, 0<α n) (hd : ∀ n, 0<δ n) (hg : ∀ n, 0<γ n)
    (h : ∀ n, (α n)^2=β^2+(γ n)^2)
    (hv : Tendsto (fun n ↦ variance (α n) (δ n) (γ n)) atTop (𝓝 v))
    (hc : Tendsto (fun n ↦ center β (δ n) (γ n) μ) atTop (𝓝 c))
    (hB : Tendsto (fun n ↦ B (α n) (δ n) (γ n)) atTop (𝓝 0)) :
    c = μ+β*v := by
  have hl := (hc.sub_const μ).mul (tendsto_const_nhds (x := (1:ℝ)) |>.add
    ((hv.const_mul (β^2)).mul hB))
  have hr := hv.const_mul β
  have he : (fun n ↦ (center β (δ n) (γ n) μ-μ)*
      (1+β^2*variance (α n) (δ n) (γ n)*B (α n) (δ n) (γ n))) =
      (fun n ↦ β*variance (α n) (δ n) (γ n)) := by
    funext n
    exact doubly_held_relation (ha n) (hd n) (hg n) (h n)
  rw [he] at hl
  have hh := tendsto_nhds_unique hl hr
  simp at hh
  linarith

/-- Even with free tilt, a fixed physical location couples the two shape
coordinates: at a normal apex with positive limiting variance, the ratio
A/(A²+B) must converge to the standardized center displacement. -/
theorem held_mu_shape_ratio {α β δ γ : ℕ → ℝ} {μ c v : ℝ}
    (ha : ∀ n, 0<α n) (hd : ∀ n, 0<δ n) (hg : ∀ n, 0<γ n)
    (h : ∀ n, (α n)^2=(β n)^2+(γ n)^2) (hv0 : 0<v)
    (hv : Tendsto (fun n ↦ variance (α n) (δ n) (γ n)) atTop (𝓝 v))
    (hc : Tendsto (fun n ↦ center (β n) (δ n) (γ n) μ) atTop (𝓝 c)) :
    Tendsto (fun n ↦ A (α n) (β n) (δ n) (γ n) /
      ((A (α n) (β n) (δ n) (γ n))^2+B (α n) (δ n) (γ n))) atTop
      (𝓝 ((c-μ)/sqrt v)) := by
  have hlim := (hc.sub_const μ).div (continuous_sqrt.continuousAt.tendsto.comp hv)
    (sqrt_ne_zero'.mpr hv0)
  apply hlim.congr
  intro n
  have hvs : 0<sqrt (variance (α n) (δ n) (γ n)) := by
    rw [variance_sqrt (ha n) (hd n) (hg n)]
    positivity [ha n,hd n,hg n]
  have hbs : 0<(A (α n) (β n) (δ n) (γ n))^2+B (α n) (δ n) (γ n) :=
    add_pos_of_nonneg_of_pos (sq_nonneg _) (B_pos (ha n) (hd n) (hg n))
  apply (div_eq_div_iff hvs.ne' hbs.ne').mpr
  rw [held_location_relation (ha n) (hd n) (hg n) (h n)]
  ring

end Asymptotics.NIGHeldNormalCompatibility
end
