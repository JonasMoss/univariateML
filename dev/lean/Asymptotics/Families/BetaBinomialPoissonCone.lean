module

public import Asymptotics.Families.BetaBinomialPoissonEffective
public import Asymptotics.Families.GrowingSizeCone
import all Asymptotics.Families.GrowingSizeTopology
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Ring

set_option linter.style.header false

@[expose] public section
open Real Set Filter Topology
namespace Asymptotics.BetaBinomialPoissonEffective
noncomputable section

/-- The exact continuous inverse of the effective coordinates.  It is
valid at every positive product, including cancellation. -/
def inverseK (m d s : ℝ) : ℝ :=
  (sqrt ((d+(m+1)*s)^2+4*s)-(d+(m+1)*s))/2
def inverseU (m d s : ℝ) : ℝ :=
  (sqrt ((d+(m+1)*s)^2+4*s)+(d+(m+1)*s))/2

theorem inverse_positive {m d s : ℝ} (hs : 0<s) :
    0 < inverseK m d s ∧ 0 < inverseU m d s := by
  let b := d+(m+1)*s
  have h : |b|<sqrt (b^2+4*s) := by
    have h1 : 0≤b^2+4*s := by positivity
    have h2 := sq_sqrt h1
    have h3 : |b|^2=b^2 := sq_abs b
    by_contra! hn
    have h4 := mul_nonneg (sub_nonneg.mpr hn) (add_nonneg (abs_nonneg b) (sqrt_nonneg (b^2+4*s)))
    nlinarith
  unfold inverseK inverseU
  change 0<(sqrt (b^2+4*s)-b)/2 ∧ 0<(sqrt (b^2+4*s)+b)/2
  constructor <;> linarith [le_abs_self b,neg_abs_le b]

theorem inverse_exact {m d s : ℝ} (hs : 0≤s) :
    effectiveChart m (inverseU m d s) (inverseK m d s)=(m,d,s) := by
  let b := d+(m+1)*s
  have hsq : (sqrt (b^2+4*s))^2=b^2+4*s := sq_sqrt (by positivity)
  have hprod : inverseU m d s*inverseK m d s=s := by
    unfold inverseU inverseK
    change (sqrt (b^2+4*s)+b)/2*((sqrt (b^2+4*s)-b)/2)=s
    nlinarith only [hsq]
  have hdiff : inverseU m d s-inverseK m d s=b := by
    unfold inverseU inverseK b
    ring
  unfold effectiveChart
  rw [hprod,hdiff]
  congr 1
  apply Prod.ext
  · dsimp [b]; ring
  · rfl

/-- Exact rational effective-coordinate ratio, suitable for a smooth
extension through the Poisson point. No inverse square root remains. -/
def chartRatio (m d s j : ℝ) : ℝ :=
  m*(1+(d+(m+1)*s)*j-s*j^2)/
    (1+m*(d+(m+1)*s)-m*s*(j+1))

theorem chartRatio_eq (m u k j : ℝ) :
    chartRatio m (effectiveChart m u k).2.1 (effectiveChart m u k).2.2 j =
      scaledRatio m u k j := by
  unfold chartRatio effectiveChart scaledRatio
  dsimp only
  congr 1 <;> ring

theorem chartRatio_poisson (m j : ℝ) : chartRatio m 0 0 j=m := by
  simp [chartRatio]

/-- The two shape directions of the adjacent log ratio agree with the
Charlier differences, including the sign of the cubic direction. -/
theorem chartRatio_increment {m d s j : ℝ}
    (h : 1+m*(d+(m+1)*s)-m*s*(j+1)≠0) :
    chartRatio m d s j-m =
      m*(d*quadraticScoreDifference m j+s*cubicScoreDifference m j)/
        (1+m*(d+(m+1)*s)-m*s*(j+1)) := by
  apply (eq_div_iff h).mpr
  unfold chartRatio
  rw [sub_mul,div_mul_cancel₀ _ h]
  unfold quadraticScoreDifference cubicScoreDifference
  ring

/-- Recovery of the continuous (unrounded-size) cone at root-n scale.
The corresponding lattice recovery is a separate requirement. -/
theorem continuous_cone_recovery {m d s : ℝ} (hm : 0<m) (hs : 0<s) :
    ∀ ε>0, ∃ u>0, ∃ k>0,
      effectiveChart m u k=(m,ε*d,ε*s) := by
  intro ε hε
  obtain ⟨hk,hu⟩ := inverse_positive (m:=m) (d:=ε*d) (s:=ε*s) (mul_pos hε hs)
  exact ⟨_,hu,_,hk,inverse_exact (mul_nonneg hε.le hs.le)⟩

open DiscreteGrowingSizeFace

/-- Interior directions of the effective halfspace are approximable by
actual integer sizes. The dilation S is the fourth-root sample scale;
the signed dispersion is matched exactly and the product coordinate
converges on the S² scale. -/
theorem lattice_recovery_positive {m d s : ℝ} (hm : 0<m) (hs : 0<s)
    (S : ℕ→ℝ) (hS : ∀ n,0<S n) (hlim : Tendsto S atTop atTop) :
    ∃ k u : ℕ→ℝ, (∀ n,k n∈inverseSize) ∧
      (∀ᶠ n in atTop, 0<k n ∧ 0<u n ∧ m*k n<1 ∧
        (effectiveChart m (u n) (k n)).2.1=d/(S n)^2) ∧
      Tendsto (fun n ↦ (S n)^2*(u n*k n)) atTop (𝓝 s) := by
  let b := sqrt s
  have hb : 0<b := sqrt_pos.mpr hs
  choose k hk hk0 hk1 hkerr using fun n ↦ rounded_inverse (hS n) hb.le
  have hsk : Tendsto (fun n ↦ S n*k n) atTop (𝓝 b) := by
    apply tendsto_iff_dist_tendsto_zero.mpr
    have he := (tendsto_inv_atTop_zero.comp hlim).const_mul (b^2)
    simp only [mul_zero] at he
    apply squeeze_zero' (Eventually.of_forall fun _ ↦ dist_nonneg) ?_ he
    exact Eventually.of_forall fun n ↦ by
      rw [Real.dist_eq,abs_of_nonpos (sub_nonpos.mpr (hk1 n)),neg_sub]
      change b-S n*k n≤b^2*(S n)⁻¹
      rw [← div_eq_mul_inv]
      exact hkerr n
  have hkzero : Tendsto k atTop (𝓝 0) := by
    have he := hsk.mul (tendsto_inv_atTop_zero.comp hlim)
    simp only [mul_zero] at he
    apply he.congr
    intro n
    change S n*k n*(S n)⁻¹=k n
    field_simp [(hS n).ne']
  let u (n : ℕ) := (k n+d/(S n)^2)/(1-(m+1)*k n)
  have hden : Tendsto (fun n ↦ 1-(m+1)*k n) atTop (𝓝 1) := by
    simpa using (hkzero.const_mul (m+1)).const_sub 1
  have hnum : Tendsto (fun n ↦ S n*k n+d/(S n)) atTop (𝓝 b) := by
    have hh := (tendsto_inv_atTop_zero.comp hlim).const_mul d
    simpa [div_eq_mul_inv] using hsk.add hh
  have hsu : Tendsto (fun n ↦ S n*u n) atTop (𝓝 b) := by
    have hh := hnum.div hden (by norm_num : (1:ℝ)≠0)
    rw [div_one] at hh
    apply hh.congr
    intro n
    change (S n*k n+d/S n)/(1-(m+1)*k n)=S n*((k n+d/(S n)^2)/(1-(m+1)*k n))
    rw [← mul_div_assoc,mul_add]
    congr 1
    field_simp [(hS n).ne']
  refine ⟨k,u,hk,?_,?_⟩
  · filter_upwards [hsk.eventually (isOpen_Ioi.mem_nhds (show b∈Ioi 0 from hb)),
      hsu.eventually (isOpen_Ioi.mem_nhds (show b∈Ioi 0 from hb)),hden.eventually (isOpen_Ioi.mem_nhds (show (1:ℝ)∈Ioi 0 from zero_lt_one)),
      (hkzero.const_mul m).eventually (isOpen_Iio.mem_nhds (show m*0∈Iio 1 by simp))] with n h1 h2 h3 h4
    refine ⟨pos_of_mul_pos_right h1 (hS n).le,pos_of_mul_pos_right h2 (hS n).le,h4,?_⟩
    change u n-k n-(m+1)*(u n*k n)=d/(S n)^2
    have he : u n*(1-(m+1)*k n)=k n+d/(S n)^2 :=
      (div_mul_cancel₀ _ h3.ne')
    nlinarith only [he]
  · have hh := hsu.mul hsk
    have he : b*b=s := by rw [← pow_two]; exact sq_sqrt hs.le
    rw [he] at hh
    apply hh.congr
    intro n
    ring

end
end Asymptotics.BetaBinomialPoissonEffective
end
