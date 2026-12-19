module

public import Asymptotics.Families.GB2EdgeAxisStrict
public import Asymptotics.Families.GB2EdgeGammaMoments
import Mathlib.NumberTheory.Harmonic.GammaDeriv

set_option linter.style.header false

/-! # An arrival pattern bounding both GB2 boundary scores

A gap followed by a stretch at half intensity leads to three linear
bounds on the centered arrivals. The first upper bound controls the
double Pareto contact. The second controls broad gamma fits, while the
initial observation alone controls narrow gamma fits. The lower bound
will allow an interior competitor to beat the common threshold.

## Deviations

These deliberately loose constants are for a positive probability
argument. They do not estimate the probability of the pattern.
-/

@[expose] public section
open Real Filter Topology
namespace Asymptotics.GB2Edge
noncomputable section

def gapSize : ℝ := 10000000000

structure Grid (E : Path) : Prop where
  kink : ∀ i : ℕ, E i - E 0 ≤ gapSize + 2*i
  broad : ∀ i : ℕ, E i - E 0 ≤ gapSize + 20000000 + 5/4*i
  low : ∀ i : ℕ, gapSize + 2*i ≤ E (i+1) - E 0 ∨
    gapSize + 12000000 + (i:ℝ)/2 ≤ E (i+1) - E 0

theorem gamma_area : area (penalty 1 0) = eulerMascheroniConstant := by
  let r (n : ℕ) := 1 / ((n:ℝ)+1)
  have hr (n) : 0 < r n := by unfold r; positivity
  have tr : Tendsto r atTop (𝓝 0) := tendsto_one_div_add_atTop_nhds_zero_nat
  have hd := drift_limit (fun n ↦ (hr n).le) (fun _ ↦ zero_le_one)
    (fun _ ↦ le_rfl) (fun _ ↦ add_zero (1:ℝ))
    tr tendsto_const_nhds tendsto_const_nhds
  have ht := hasDerivAt_Gamma_one.log (by rw [Gamma_one]; norm_num)
  have hs := hasDerivAt_iff_tendsto_slope.mp ht
  have ht' : Tendsto (fun n ↦ 1 + r n) atTop (𝓝[≠] (1:ℝ)) := by
    refine tendsto_nhdsWithin_iff.mpr ⟨by simpa using tr.const_add 1,?_⟩
    exact Eventually.of_forall fun n ↦ (lt_add_of_pos_right _ (hr n)).ne'
  have hh := (hs.comp ht').neg
  rw [Gamma_one,div_one,neg_neg] at hh
  apply tendsto_nhds_unique hd (hh.congr fun n ↦ ?_)
  rw [Function.comp_apply,slope_def_field,drift,ite_eq_left (hr n),correction_gamma (hr n) one_pos]
  simp [Gamma_one,neg_div]

theorem logistic_area : area (penalty (1/2) (1/2)) = -log 2 / 2 := by
  let r (n : ℕ) := 1 / ((n:ℝ)+1)
  have hr (n) : 0 < r n := by unfold r; positivity
  have tr : Tendsto r atTop (𝓝 0) := tendsto_one_div_add_atTop_nhds_zero_nat
  have hh : 0 < (1:ℝ)/2 := by norm_num
  have hd := drift_limit (fun n ↦ (hr n).le) (fun _ ↦ hh.le)
    (fun _ ↦ hh.le) (fun _ ↦ by norm_num) tr tendsto_const_nhds tendsto_const_nhds
  apply tendsto_nhds_unique hd (tendsto_const_nhds.congr fun n ↦ ?_)
  rw [drift,ite_eq_left (hr n),correction_finite (hr n) hh hh,div_self hh.ne',
    GB2LayerCommon.oneSidedCorrection,add_comm (r n * (1/2)) 1,sub_self,Gamma_one,log_one,
    sub_zero,one_add_one_eq_two]
  field_simp [(hr n).ne']
  ring

def gridExp (b v : ℝ) (i : ℕ) := exp (b - (i:ℝ)/v)

theorem grid_series (b : ℝ) {v : ℝ} (hv : 0 < v) :
    Summable (gridExp b v) ∧
    v * exp b ≤ ∑' i, gridExp b v i ∧
    (∑' i, gridExp b v i) ≤ (v+1) * exp b := by
  have ht : exp (-(1/v)) < 1 := exp_lt_one_iff.mpr (by simpa using hv)
  have he (i : ℕ) : gridExp b v i = exp b * exp (-(1/v)) ^ i := by
    rw [gridExp,← exp_nat_mul,← exp_add]
    ring_nf
  have hs := (hasSum_geometric_of_lt_one (exp_pos _).le ht).mul_left (exp b)
  rw [show gridExp b v = _ from funext he]
  refine ⟨hs.summable,?_⟩
  rw [hs.tsum_eq,mul_comm (exp b)]
  have hp := sub_pos.mpr ht
  constructor
  · apply mul_le_mul_of_nonneg_right _ (exp_pos _).le
    rw [← one_div,le_div_iff₀ hp,mul_comm,← le_div_iff₀ hv]
    linarith [add_one_le_exp (-(1/v))]
  · apply mul_le_mul_of_nonneg_right _ (exp_pos _).le
    rw [← one_div,div_le_iff₀ hp,exp_neg,← one_div]
    have hx := add_one_le_exp (1/v)
    have h : (v+1) * (1 / exp (1/v)) ≤ v := by
      rw [← mul_div_assoc,mul_one,div_le_iff₀ (exp_pos _)]
      have H := mul_le_mul_of_nonneg_left hx hv.le
      rw [mul_add,mul_div_cancel₀ _ hv.ne'] at H
      linarith
    linarith


variable {E : Path}

theorem Grid.kink_bound (hg : Grid E) (h : Arrival E) {p : Trial}
    (hu : p.u = 0) (hw : Wins (limit E) (some p)) :
    limit E (some p) < gapSize := by
  obtain ⟨j,hj,hl,_⟩ := kink_strict h hu hw
  rw [(kink_optimal h hu hw).2.1,hj]
  linarith [hg.kink j]

private theorem exp_thirty : (240000000:ℝ) < exp 30 := by
  have ht := pow_le_pow_left₀ (by norm_num : (0:ℝ) ≤ 2) exp_one_gt_two.le 30
  rw [← exp_nat_mul] at ht
  norm_num at ht
  linarith

private theorem gamma_line (t : ℝ) : t + 3/4 ≤ 4/5 * exp t := by
  have ht := add_one_le_exp (t - log (5/4))
  rw [exp_sub,exp_log (by norm_num : (0:ℝ) < 5/4)] at ht
  linarith [log_le_sub_one_of_pos (by norm_num : (0:ℝ) < 5/4)]

theorem Grid.gamma_bound (hg : Grid E) (h : Arrival E) {p : Trial} (hk : p.k = 0) :
    limit E (some p) ≤ gapSize := by
  have hu : p.u = 1 := by simpa only [hk,add_zero] using p.unit
  let w := p.w
  let b := p.b
  let f (i : ℕ) := exp (b - (E i - E 0)/w)
  have hw : 0 < w := p.pos
  have hs : Summable f := by
    simpa [f,penalty,neg_sub] using cost_summable h.strict h.growth hw
      zero_le_one (le_refl 0) (add_zero _) b
  have he : limit E (some p) = w * (b + eulerMascheroniConstant) - ∑' i, f i := by
    rw [limit,hu,hk,score,gamma_area]
    simp [f,penalty,neg_sub,b,w]
  rw [he]
  have hc := mul_lt_mul_of_pos_left eulerMascheroniConstant_lt_two_thirds hw
  rcases le_total w 240000000 with hl|hl
  · have h0 : exp b ≤ ∑' i, f i := by
      simpa [f] using hs.le_tsum 0 (fun _ _ ↦ (exp_pos _).le)
    have ht : w * exp (b-30) ≤ exp b := by
      apply (mul_le_mul_of_nonneg_right (hl.trans exp_thirty.le) (exp_pos _).le).trans
      rw [← exp_add,add_sub_cancel]
    have hd := mul_le_mul_of_nonneg_left (add_one_le_exp (b-30)) hw.le
    unfold gapSize
    linarith
  · let a := b - (gapSize + 20000000)/w
    have hv : 0 < 4/5*w := by positivity
    obtain ⟨hs',hlo,_⟩ := grid_series a hv
    have ht : 4/5*w * exp a ≤ ∑' i, f i := by
      refine hlo.trans (hs'.tsum_le_tsum (fun i ↦ ?_) hs)
      apply exp_le_exp.mpr
      rw [show (i:ℝ)/(4/5*w) = (5/4*i)/w by ring]
      unfold a
      rw [sub_sub,← add_div]
      exact sub_le_sub_left (div_le_div_of_nonneg_right (hg.broad i) hw.le) _
    have hd := mul_le_mul_of_nonneg_left (gamma_line a) hw.le
    unfold a at hd ht
    rw [mul_add,mul_sub,mul_div_cancel₀ _ hw.ne'] at hd
    linarith only [ht,hd,hl,hc]

end
end Asymptotics.GB2Edge
end
