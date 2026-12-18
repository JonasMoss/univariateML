module

public import Asymptotics.Families.TukeyCriticalChart
import all Asymptotics.Families.TukeyCriticalChart
import all Asymptotics.Families.TukeyJointChart
import all Asymptotics.Families.TukeyJointReport
import all Asymptotics.Families.TukeyShapeCritical
import all Asymptotics.Families.TukeyShapeLAN
import all Asymptotics.Families.TukeyShapeTransfer
import all Asymptotics.Families.TukeyFixedEndpointShape
import all Asymptotics.Families.TukeyCriticalPair
import all Asymptotics.Families.TukeySubuniformEdge
import Asymptotics.Endpoint.GPDCritical
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Critical Tukey likelihood along moving trials

Translate inverse affine trials into the physical endpoint expansion.
A scale hold introduces a vanishing shift on the root-n shape scale.

## Deviations

The expansion is sequential on samples satisfying an increasing
collection of likelihood bounds. Each fixed bound holds with
probability tending to one.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.Endpoint
namespace Asymptotics.TukeyLambdaRegular.Joint.Critical

variable {k n : ℕ} {e : Fin k ↪ Fin 3} {q z : E}

open Asymptotics.Edge.Gaussian

def shift (e : Fin k ↪ Fin 3) (n : ℕ) (z : E) : E :=
  (z.1/slope n z,z.2.1/slope n z,if 1 ∈ range e then z.2.2 else
    -(√(n : ℝ)/criticalRate n)*(z.1+z.2.1)/4)

variable {N K : ℕ → ℕ} {Z : ℕ → E}

theorem slope_limit (hN : Tendsto N atTop atTop) (hZ : Tendsto Z atTop (𝓝 z)) :
    Tendsto (fun j ↦ slope (N j) (Z j)) atTop (𝓝 1) := by
  have h := ((hZ.fst_nhds.add hZ.snd_nhds.fst_nhds).div_const 2).mul
    (criticalRate_atTop.comp hN).inv_tendsto_atTop
  simpa [slope,div_eq_mul_inv,mul_assoc,mul_left_comm,mul_comm,Function.comp_def] using
    h.const_sub 1

theorem shift_limit (hN : Tendsto N atTop atTop) (hZ : Tendsto Z atTop (𝓝 z))
    (hz : z ∈ space e) : Tendsto (fun j ↦ shift e (N j) (Z j)) atTop (𝓝 z) := by
  have ha := slope_limit hN hZ
  refine Tendsto.prodMk_nhds ?_ (Tendsto.prodMk_nhds ?_ ?_)
  · simpa [shift] using! hZ.fst_nhds.div ha one_ne_zero
  · simpa [shift] using! hZ.snd_nhds.fst_nhds.div ha one_ne_zero
  · by_cases h : 1 ∈ range e
    · simpa [shift,h] using hZ.snd_nhds.snd_nhds
    · simpa [shift,h,hz.2 h,Function.comp_def] using
        (((GPDJoint.critical_sqrt_ratio.comp hN).neg.mul
          (hZ.fst_nhds.add hZ.snd_nhds.fst_nhds)).div_const 4)

theorem trial_limit (e : Fin k ↪ Fin 3) (hN : Tendsto N atTop atTop)
    (hZ : Tendsto Z atTop (𝓝 z)) :
    Tendsto (fun j ↦ trial e (N j) (Z j)) atTop (𝓝 (truth (1/2))) := by
  have ha := slope_limit hN hZ
  refine Tendsto.prodMk_nhds ?_ (Tendsto.prodMk_nhds ha ?_)
  · by_cases h : 1 ∈ range e
    · have hs := (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop).comp hN
      simpa [trial,h,div_eq_mul_inv,Function.comp_def,truth] using
        (hZ.snd_nhds.snd_nhds.mul hs.inv_tendsto_atTop).const_add (1/2 : ℝ)
    · simpa [trial,h,truth] using ha.const_mul (1/2 : ℝ)
  · simpa [trial,div_eq_mul_inv,Function.comp_def,truth] using
      hZ.fst_nhds.mul (criticalRate_atTop.comp hN).inv_tendsto_atTop

theorem param_eq (e : Fin k ↪ Fin 3) (hn : 0 < n) (hr : 0 < criticalRate n)
    (ha : 0 < slope n z) :
    Joint.param (trial e n z) = MovingShape.param ((shift e n z).1/criticalRate n)
      ((shift e n z).2.1/criticalRate n) (1/2+(shift e n z).2.2/√(n : ℝ)) := by
  have ht : 1/2+(shift e n z).2.2/√(n : ℝ) = (trial e n z).1 := by
    by_cases h : 1 ∈ range e
    · simp [trial,shift,h]
    · simp only [trial,shift,h,↓reduceIte,slope]
      field_simp
      ring
  rw [ht]
  have he : slope n z * (2*criticalRate n) = 2*criticalRate n-(z.1+z.2.1) := by
    unfold slope
    field_simp
  ext i
  fin_cases i
  · change (1-z.1/criticalRate n)/slope n z =
      1 + (z.2.1/slope n z/criticalRate n - z.1/slope n z/criticalRate n)/2
    field_simp
    linarith
  · change (trial e n z).1 / slope n z = (trial e n z).1 *
      (1+(z.1/slope n z/criticalRate n + z.2.1/slope n z/criticalRate n)/2)
    rw [div_eq_mul_inv]
    congr 1
    field_simp
    linarith
  · rfl

theorem valid_param {x : ℝ} (hq : interiorTrial q) (hx : 0 < density x (Joint.param q)) :
    q ∈ valid x := by
  let p := subuniformParam (1/2)
  have hb : radius p = 1 := by change (1/2 : ℝ)/(1/2) = 1; norm_num
  have he : report p q = Joint.param q := by
    unfold report Joint.param
    rw [hb,show p 0 = 1 from rfl]
    simp
  have hn : normalize p x = x := by
    unfold normalize
    rw [hb,show p 0 = 1 from rfl]
    ring
  rw [← he] at hx
  simpa only [hn] using valid_of_finite (p := p) (by rw [hb]; exact one_pos) hq hx.ne'

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  (Y : IIDSample P (law (subuniformParam (1 / 2))))

def score (n : ℕ) (ω : Ω) : E :=
  ((pairTruthScore Y n ω).1,(pairTruthScore Y n ω).2,
    normalizedScore Y (physicalFixedEndpointShapeScore (1/2) (by norm_num)) n ω)

def contrast (n : ℕ) (ω : Ω) (q : E) :=
  (∑ i ∈ Finset.range n, term (Y.obs i ω) q) -
    ∑ i ∈ Finset.range n, log (density (Y.obs i ω) (subuniformParam (1/2)))

def Good (k n : ℕ) (ω : Ω) : Prop :=
  ∀ l r u : ℝ, |l| ≤ (k : ℝ)+1 → |r| ≤ (k : ℝ)+1 → |u| ≤ (k : ℝ)+1 →
    (∀ i < n, 0 < density (Y.obs i ω)
      (MovingShape.param (l/criticalRate n) (r/criticalRate n) (1/2+u/√(n : ℝ)))) ∧
    |MovingShape.criticalContrast Y n ω l r u - quad (score Y n ω) (l,r,u)| < 1/((k : ℝ)+1)

theorem good [IsProbabilityMeasure P] (k : ℕ) :
    Tendsto (fun n ↦ P {ω | ¬ Good Y k n ω}) atTop (𝓝 0) :=
  MovingShape.critical_joint_lan Y (by positivity) (by positivity)

private theorem bound {f : ℕ → ℝ} {x : ℝ} (hf : Tendsto f atTop (𝓝 x))
    (hK : Tendsto K atTop atTop) : ∀ᶠ j in atTop, |f j| ≤ (K j : ℝ)+1 := by
  filter_upwards [hf.abs.eventually (gt_mem_nhds (show |x| < |x|+1 by linarith)),
    (tendsto_natCast_atTop_atTop.comp hK).eventually (eventually_ge_atTop |x|)] with j hj hk
  exact hj.le.trans (add_le_add_left hk _)

theorem expansion {g : E} {ω : ℕ → Ω} (hK : Tendsto K atTop atTop)
    (hN : Tendsto N atTop atTop) (hg : ∀ j, Good Y (K j) (N j) (ω j))
    (hs : Tendsto (fun j ↦ score Y (N j) (ω j)) atTop (𝓝 g))
    (hZ : Tendsto Z atTop (𝓝 z)) (hz : z ∈ space e) :
    (∀ᶠ j in atTop, ∀ i ∈ Finset.range (N j),
      trial e (N j) (Z j) ∈ valid (Y.obs i (ω j))) ∧
    Tendsto (fun j ↦ contrast Y (N j) (ω j) (trial e (N j) (Z j))) atTop (𝓝 (quad g z)) := by
  let W j := shift e (N j) (Z j)
  have hw : Tendsto W atTop (𝓝 z) := shift_limit hN hZ hz
  have ht := (trial_limit e hN hZ).fst_nhds
  let value j := contrast Y (N j) (ω j) (trial e (N j) (Z j))
  let approx j := quad (score Y (N j) (ω j)) (W j)
  have hev : ∀ᶠ j in atTop, (∀ i ∈ Finset.range (N j),
      trial e (N j) (Z j) ∈ valid (Y.obs i (ω j))) ∧
      |value j - approx j| < 1/((K j : ℝ)+1) := by
    filter_upwards [bound hw.fst_nhds hK,bound hw.snd_nhds.fst_nhds hK,
      bound hw.snd_nhds.snd_nhds hK,hN.eventually (eventually_gt_atTop 0),
      (criticalRate_atTop.comp hN).eventually (eventually_gt_atTop 0),
      (slope_limit hN hZ).eventually (lt_mem_nhds zero_lt_one),
      ht.eventually (Ioo_mem_nhds (show (0 : ℝ) < 1/2 by norm_num)
        (show (1/2 : ℝ) < 1 by norm_num))] with j hl hr hu hn hR ha hT
    obtain ⟨hd,he⟩ := hg j _ _ _ hl hr hu
    have hp := param_eq e hn hR ha
    constructor
    · intro i hi
      apply valid_param ⟨hT,ha⟩
      rw [hp]
      exact hd i (Finset.mem_range.mp hi)
    · have heq : value j = MovingShape.criticalContrast Y (N j) (ω j)
          (W j).1 (W j).2.1 (W j).2.2 := by
        unfold value contrast term MovingShape.criticalContrast
        rw [← Finset.sum_sub_distrib,← Fin.sum_univ_eq_sum_range,hp]
      rw [heq]
      exact he
  have hc : Continuous (fun p : E × E ↦ quad p.1 p.2) := by unfold quad; fun_prop
  have hap : Tendsto approx atTop (𝓝 (quad g z)) :=
    (hc.tendsto (g,z)).comp (hs.prodMk_nhds hw)
  refine ⟨hev.mono fun _ h ↦ h.1,?_⟩
  have hd : Tendsto (fun j ↦ value j - approx j) atTop (𝓝 0) := by
    refine squeeze_zero_norm' ?_ ((tendsto_one_div_add_atTop_nhds_zero_nat (𝕜 := ℝ)).comp hK)
    filter_upwards [hev] with j hj using hj.2.le
  simpa using hd.add hap

end Asymptotics.TukeyLambdaRegular.Joint.Critical
