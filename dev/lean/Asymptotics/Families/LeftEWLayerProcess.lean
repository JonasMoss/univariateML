module

public import Asymptotics.Families.LeftLayerKernel
public import Asymptotics.Families.LeftEWPowerClosedRate

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.LeftEWLayerProcess
open Twopiece4GedRaceConvergence Twopiece4GedPathLaw LeftLayerRace

open LeftLayerKernel LayerKernel
variable [LayerKernel]

/-- Local one-sided layer likelihood relative to the sharp trace at the same bulk
rate. p.1 is scaled width n*a/b, p.2 is the dimensionless inward
contact displacement b*(M-v). The first mark is retained exactly. -/
noncomputable def raceGain (n : ℕ) (x : ℕ→ℝ) (r : ℝ) (p : ℝ×ℝ) :=
  r*p.1*p.2-loss (exp p.2)-transformedTail loss n x p+
    (r*p.1/n)*(err (exp p.2)+transformedTail err n x p)

noncomputable def limitGain (x : ℕ→ℝ) (p : ℝ×ℝ) :=
  p.1*p.2-loss (exp p.2)-transformedLimit loss x p

theorem raceGain_uniform {x : ℕ→ℝ} (hx : ∀ j,0<x j)
    {R S : ℝ} (hR : 0<R) (hS : 0≤S) (hs : Summable (fun i ↦ exp (-gap x i/R)))
    {r : ℕ→ℝ} (hr : Tendsto r atTop (𝓝 1)) :
    TendstoUniformlyOn (fun n p ↦ raceGain n x (r n) p) (limitGain x)
      atTop (Icc 0 R ×ˢ Icc 0 S) := by
  have hL := transformed_uniform loss_continuous zero_le_one
    (fun u hu ↦ by rw [one_mul]; exact loss_norm u hu) hx hR (S:=S) hs
  rw [Metric.tendstoUniformlyOn_iff] at hL ⊢
  intro ε hε
  have hC (n : ℕ) (p : ℝ×ℝ) (hp : p∈Icc 0 R ×ˢ Icc 0 S) :
      |err (exp p.2)+transformedTail err n x p|≤exp S*(1+∑' i,exp (-gap x i/R)) := by
    have hE : |err (exp p.2)|≤exp S := (show |err (exp p.2)|≤exp p.2 by simpa [Real.norm_eq_abs] using err_norm _ (exp_pos _).le).trans
      (exp_le_exp.mpr hp.2.2)
    have H : |transformedTail err n x p|≤exp S*(∑' i,exp (-gap x i/R)) := by
      unfold transformedTail
      apply (Finset.abs_sum_le_sum_abs _ _).trans
      calc
        _ ≤ ∑ i∈Finset.range (n-1),exp S*exp (-gap x i/R) := by
          apply Finset.sum_le_sum
          intro i _
          obtain ⟨h0,h1,h2⟩ := raceTerm_bound hx hR n i hp.1
          have hh := err_norm (exp p.2*raceTerm n x i p.1) (mul_nonneg (exp_pos _).le h0)
          rw [Real.norm_eq_abs] at hh
          exact hh.trans (mul_le_mul (exp_le_exp.mpr hp.2.2) (h1.trans h2) h0 (exp_pos _).le)
        _ ≤ _ := by rw [← Finset.mul_sum]; exact mul_le_mul_of_nonneg_left (hs.sum_le_tsum _ (fun i _ ↦ (exp_pos _).le)) (exp_pos _).le
    exact (abs_add_le _ _).trans (by linarith only [hE,H])
  let B := exp S*(1+∑' i,exp (-gap x i/R))
  have hB : 0<B := mul_pos (exp_pos _) (by have h : 0≤∑' i,exp (-gap x i/R) := tsum_nonneg (fun i ↦ (exp_pos _).le); linarith)
  have h1 : Tendsto (fun n ↦ |r n-1| *(R*S)) atTop (𝓝 0) := by
    simpa using ((hr.sub_const 1).abs).mul_const (R*S)
  have h2 : Tendsto (fun n ↦ |r n| *(n:ℝ)⁻¹*(R*B)) atTop (𝓝 0) := by
    simpa using (hr.abs.mul (tendsto_inv_atTop_zero.comp (tendsto_natCast_atTop_atTop (R:=ℝ)))).mul_const (R*B)
  filter_upwards [hL (ε/3) (by positivity),h1.eventually (Iio_mem_nhds (show 0<ε/3 by positivity)),
    h2.eventually (Iio_mem_nhds (show 0<ε/3 by positivity))] with n hn hn1 hn2 p hp
  have hp1 : 0≤p.1 := hp.1.1
  have hp2 : 0≤p.2 := hp.2.1
  have hD : |(r n-1)*p.1*p.2|≤|r n-1| *(R*S) := by
    rw [abs_mul,abs_mul,abs_of_nonneg hp1,abs_of_nonneg hp2]
    have H := mul_le_mul hp.1.2 hp.2.2 hp2 hR.le
    nlinarith only [mul_le_mul_of_nonneg_left H (abs_nonneg (r n-1))]
  have hC' : |(r n*p.1/n)*(err (exp p.2)+transformedTail err n x p)|≤|r n| *(n:ℝ)⁻¹*(R*B) := by
    rw [abs_mul,abs_div,abs_of_nonneg (show 0≤(n:ℝ) from Nat.cast_nonneg n),abs_mul,abs_of_nonneg hp1]
    have H := mul_le_mul hp.1.2 (hC n p hp) (abs_nonneg _) hR.le
    have HH := mul_le_mul_of_nonneg_left H (show 0≤|r n| *(n:ℝ)⁻¹ by positivity)
    unfold B
    simpa only [div_eq_mul_inv,mul_assoc,mul_left_comm,mul_comm] using HH
  have hL' := hn p hp
  rw [Real.dist_eq] at hL' ⊢
  have he : limitGain x p-raceGain n x (r n) p=
    ( -((r n-1)*p.1*p.2))+(transformedTail loss n x p-transformedLimit loss x p)-
      (r n*p.1/n)*(err (exp p.2)+transformedTail err n x p) := by unfold limitGain raceGain; ring
  rw [he]
  apply (abs_sub _ _).trans_lt
  have H := abs_add_le (-(r n-1)*p.1*p.2) (transformedTail loss n x p-transformedLimit loss x p)
  rw [show -(r n-1)*p.1*p.2= -((r n-1)*p.1*p.2) by ring,abs_neg,abs_sub_comm (transformedTail loss n x p)] at H
  change |r n - 1| * (R*S) < ε/3 at hn1
  change |r n| * (n:ℝ)⁻¹ * (R*B) < ε/3 at hn2
  have H' := H.trans (add_le_add hD hL'.le)
  exact lt_of_le_of_lt (add_le_add H' hC') (by linarith only [hn1,hn2,hL'])

#print axioms raceGain_uniform
end Asymptotics.LeftEWLayerProcess
