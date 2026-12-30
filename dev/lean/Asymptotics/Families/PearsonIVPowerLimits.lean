module

public import Asymptotics.Families.PearsonIVPowerInverse
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Pearson IV boundary limits at moving finite powers

Continuity in power covers both finite skew and the inverse gamma
compactification. At vanishing width only the bounded central factors
are evaluated on the width scale.

## Deviations

These limits assume a proper finite limiting power. The caller
separates a positive width from a joint collapse.
-/

@[expose] public section

open Real Filter Topology Set MeasureTheory ProbabilityTheory RealInnerProductSpace
open UnivariateML.PearsonIV
open scoped ENNReal InnerProductSpace

namespace Asymptotics.PearsonIV.Mixed

noncomputable section

namespace Power

open Inverse
variable {ι : Type*} {l : Filter ι} {D W M T N Y : ι → ℝ} {n : ℕ} {x : Fin n → ℝ}
variable {m d e w t y B : ℝ}
variable {H : ι → ℝ} {h ν : ℝ}

theorem normalizer_limit (ha : 1 / 2 < m) (hm : Tendsto M l (𝓝 m))
    (hn : Tendsto N l (𝓝 ν)) :
    Tendsto (fun i ↦ normalizer (M i) (N i)) l (𝓝 (normalizer m ν)) := by
  have hc : Continuous (fun v : ℝ × ℝ ↦ (!₂[0, 1, v.1, v.2] : V)) := by
    apply (PiLp.continuous_toLp 2 (fun _ : Fin 4 ↦ ℝ)).comp
    apply continuous_pi
    intro i
    fin_cases i
    · exact continuous_const
    · exact continuous_const
    · exact continuous_fst
    exact continuous_snd
  exact (partition_smooth (p := !₂[0,1,m,ν]) ha).continuousAt.tendsto.comp
    (((hc.tendsto (m,ν)).comp (hm.prodMk_nhds hn)) :
      Tendsto (fun i ↦ (!₂[0,1,M i,N i] : V)) l (𝓝 !₂[0,1,m,ν]))

theorem score_limit (ha : 1 / 2 < m) (hm : Tendsto M l (𝓝 m))
    (hn : Tendsto N l (𝓝 ν)) (ht : Tendsto T l (𝓝 t)) (hw : Tendsto W l (𝓝 w))
    (hw' : 0 < w) (x : Fin n → ℝ) :
    Tendsto (fun i ↦ logLik x (T i) (W i) (M i) (N i)) l (𝓝 (logLik x t w m ν)) := by
  unfold logLik logDensity tilt
  apply tendsto_finsetSum
  intro j _
  have hz := hw.log hw'.ne'
  have hZ := (normalizer_limit ha hm hn).log (normalizer_pos ha _).ne'
  have hu := (ht.const_sub (x j)).div hw hw'.ne'
  have hv := (continuous_arctan.tendsto _).comp hu
  exact ((((hu.pow 2).const_add 1).log (by positivity)).neg.mul hm |>.sub
    (hv.mul hn)).sub (hz.add hZ)

theorem inverse_limit [l.IsCountablyGenerated] (ha : 1 / 2 < m)
    (hm : Tendsto M l (𝓝 m)) (he : |e| = 1) (hd : Tendsto D l (𝓝[>] 0))
    (hw : Tendsto W l (𝓝 w)) (hp : ∀ᶠ i in l, 0 < W i)
    (hw' : 0 < w) (hμ : Tendsto T l (𝓝 t)) (x : Fin n → ℝ) :
    Tendsto (fun i ↦ exp (logLik x (T i) (D i * W i) (M i) (-e / D i))) l
      (𝓝 (Vlike x t e m w)) := by
  unfold Vlike
  simp only [logLik,Real.exp_sum]
  apply tendsto_finsetProd
  intro j _
  have hy := (hμ.const_sub (x j)).const_mul e
  have hh := factor_limit hm hd hw hp hy (fun _ ↦ hw')
  have hz := Z_limit hm hd ha
  have hr := (hh.div hz (Z₀_pos ha).ne').mul
    ((((hm.const_mul 2).sub_const 1).mul (hw.log hw'.ne')).rexp)
  apply hr.congr'
  filter_upwards [hd.eventually self_mem_nhdsWithin,hp,hm.eventually
    (eventually_gt_nhds ha)] with i hi hj hk
  exact (density hk he hi hj _ _).symm

theorem corner_limit [l.IsCountablyGenerated] (ha : 1 / 2 < m)
    (hm : Tendsto M l (𝓝 m)) (he : |e| = 1) (hd : Tendsto D l (𝓝[>] 0))
    (hw : Tendsto W l (𝓝[>] 0)) (hμ : Tendsto T l (𝓝 t))
    (x : Fin n → ℝ) (hh : Tendsto H l (𝓝 h)) :
    Tendsto (fun i ↦ product x (M i) e (D i) (W i) t (T i) (H i)) l
      (𝓝 (corner x m e t h)) := by
  unfold product coeffAt corner
  apply tendsto_finsetProd
  intro j _
  apply Tendsto.div _ (Z_limit hm hd ha) (Z₀_pos ha).ne'
  by_cases hj : x j ≠ t
  · simp only [ite_eq_left hj]
    have hne := mul_ne_zero (abs_pos.mp (he.symm ▸ one_pos : 0 < |e|)) (sub_ne_zero.mpr hj)
    exact factor_limit hm hd (tendsto_nhds_of_tendsto_nhdsWithin hw)
      (hw.eventually self_mem_nhdsWithin) ((hμ.const_sub (x j)).const_mul e)
      (fun hy ↦ (hne hy).elim)
  simp only [ite_eq_right hj]
  exact factor_limit hm hd tendsto_const_nhds (.of_forall fun _ ↦ one_pos) hh (fun _ ↦ one_pos)

theorem smooth_limit (ha : 1 / 2 < m) (hm : Tendsto M l (𝓝 m))
    (hn : Tendsto N l (𝓝 ν)) (ht : Tendsto T l (𝓝 t)) (hw : Tendsto W l (𝓝 0))
    (hh : Tendsto H l (𝓝 h)) (x : Fin n → ℝ) :
    Tendsto (fun i ↦ Collapse.smoothPart x t (N i * H i) (M i) (N i) (T i) (W i)) l
      (𝓝 (Collapse.face x t (ν*h) m ν)) := by
  have hz := (normalizer_limit ha hm hn).log (normalizer_pos ha _).ne'
  unfold Collapse.face Collapse.smoothPart
  apply tendsto_finsetSum
  intro i _
  by_cases hi : x i = t
  · simp only [Collapse.remainder, hi, ne_eq, not_true_eq_false, ite_false,
      Collapse.central, tilt]
    have hb := (hn.mul hh).neg
    exact ((((hb.pow 2).const_add 1).log (by positivity)).neg.mul hm |>.sub
      ((continuous_arctan.tendsto _ |>.comp hb).mul hn)).sub hz
  have hne := sub_ne_zero.mpr hi
  simp only [Collapse.remainder, ite_eq_left hi]
  have hb := ht.const_sub (x i)
  have hd := ((hw.pow 2).add (hb.pow 2)).log (by positivity)
  have ht' := (continuous_arctan.tendsto _).comp (hw.div hb hne)
  exact ((hd.neg.mul hm).sub ((ht'.const_sub _).mul hn)).sub hz

end Power

end
end Asymptotics.PearsonIV.Mixed
end
