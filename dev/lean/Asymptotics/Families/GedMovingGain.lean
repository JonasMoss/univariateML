module

public import Asymptotics.Families.GedMoving
public import Asymptotics.Families.GedWinner
public import Asymptotics.Families.BhattMoving

set_option linter.style.header false

/-! # Physical GED and SGED gains on the marked uniform race

Represent the moving trial by two inward displacements in the mean
chart and the common temperature. In physical coordinates each endpoint
also moves outward by Euler's constant times its own edge temperature.
This correction cancels the first-order normalizer and multiplies the
Poisson penalty by the exponential of minus Euler's constant.

## Deviations

The truth is normalized to the unit interval. The skew ratio is fixed
and the limiting temperature strictly positive. No assertion of global
localization, existence or estimator convergence is made here.
-/

@[expose] public section
open Real Set Filter Topology
namespace Asymptotics.GedMovingGain
open BhattRace BhattExperiment Rate2EndpointCriterion Twopiece3SgedUniformChart
open Twopiece4GedProfilePath (gammaTerm)
open GedMoving (mark)

noncomputable def fraction (r : ℝ) (b : Bool) := if b then r else 1 - r

noncomputable def scaleError (x : ℝ) := (2 * halfExt x)⁻¹ - 1

noncomputable def span (held : Bool) (w : Path) (n : ℕ) (p : Point) :=
  1 - (hard held w n + total p.1) / n

noncomputable def out (r : ℝ) (held : Bool) (w : Path) (n : ℕ) (p : Point) (b : Bool) :=
  -offset held w n p b + fraction r b * span held w n p * (n * scaleError (p.2 / n))

noncomputable def disp (r : ℝ) (held : Bool) (w : Path) (p : Point) (b : Bool) :=
  -(base held w b + side p.1 b) + fraction r b * (eulerMascheroniConstant * p.2)

noncomputable def width (r : ℝ) (held : Bool) (w : Path) (n : ℕ) (p : Point) :=
  totalWidth n (out r held w n p true) (out r held w n p false)

noncomputable def center (r : ℝ) (held : Bool) (w : Path) (n : ℕ) (p : Point) :=
  join n (out r held w n p true) (out r held w n p false) r

noncomputable def hardValue (held : Bool) (w : Path) (n : ℕ) :=
  drift n 0 (hard held w n)

noncomputable def gain (r : ℝ) (held : Bool) (w : Path) (n : ℕ) (p : Point) :=
  UnivariateML.TwoPiece2SGED.freeShapeLogLik (obs (1/2) (1/2) n w) r
    (n / p.2) (center r held w n p) (width r held w n p) - hardValue held w n

variable {w : Path} {r : ℝ} {held : Bool} {u : ℕ → ℕ} {z : ℕ → Point} {p : Point}

theorem fraction_pos (hr : r ∈ Ioo (0 : ℝ) 1) (b : Bool) : 0 < fraction r b := by
  cases b
  · exact sub_pos.mpr hr.2
  · exact hr.1

theorem scale_zero : scaleError 0 = 0 := by
  norm_num [scaleError, halfExt, Gamma_one]

theorem scale_deriv : HasDerivAt scaleError eulerMascheroniConstant 0 := by
  have h := ((halfExt_derivative.const_mul 2).inv (by norm_num [halfExt, Gamma_one])).sub_const 1
  convert h using 1
  · rfl
  · norm_num [halfExt, Gamma_one]; ring

theorem scale_limit {t : ℕ → ℝ} {T : ℝ} (hu : Tendsto u atTop atTop)
    (ht : Tendsto t atTop (𝓝 T)) :
    Tendsto (fun j ↦ u j * scaleError (t j / u j)) atTop (𝓝 (eulerMascheroniConstant * T)) := by
  have h : Tendsto (dslope scaleError 0) (𝓝 0) (𝓝 eulerMascheroniConstant) := by
    have hh := (continuousAt_dslope_same.mpr scale_deriv.differentiableAt).tendsto
    rwa [dslope_same, scale_deriv.deriv] at hh
  apply ((h.comp (ht.div_atTop (tendsto_natCast_atTop_atTop.comp hu))).mul ht).congr'
  filter_upwards [hu.eventually (eventually_gt_atTop 0)] with j hj
  have hn : 0 < (u j : ℝ) := Nat.cast_pos.mpr hj
  have hs : t j / u j * dslope scaleError 0 (t j / u j) = scaleError (t j / u j) := by
    simpa only [smul_eq_mul, scale_zero, sub_zero] using sub_smul_dslope scaleError 0 (t j / u j)
  change dslope scaleError 0 (t j / u j) * t j = _
  rw [← hs]
  field_simp

theorem hard_limit (hw : Good w) (held : Bool) (hu : Tendsto u atTop atTop) :
    Tendsto (fun j ↦ hard held w (u j)) atTop
      (𝓝 (base held w true + base held w false)) :=
  ((start_limit hw held true).add (start_limit hw held false)).comp hu

theorem out_limit (r : ℝ) (held : Bool) (hw : Good w) (b : Bool)
    (hu : Tendsto u atTop atTop) (hz : Tendsto z atTop (𝓝 p)) :
    Tendsto (fun j ↦ out r held w (u j) (z j) b) atTop (𝓝 (disp r held w p b)) := by
  have hsp : Tendsto (fun j ↦ span held w (u j) (z j)) atTop (𝓝 1) := by
    have h := ((hard_limit hw held hu).add (hz.fst_nhds.fst_nhds.add hz.fst_nhds.snd_nhds))
    simpa only [sub_zero] using! (h.div_atTop (tendsto_natCast_atTop_atTop.comp hu)).const_sub 1
  have ho : Tendsto (fun j ↦ offset held w (u j) (z j) b) atTop
      (𝓝 (base held w b + side p.1 b)) := by
    refine ((start_limit hw held b).comp hu).add ?_
    cases b
    · exact hz.fst_nhds.snd_nhds
    · exact hz.fst_nhds.fst_nhds
  simpa only [mul_one] using!
    ho.neg.add ((hsp.const_mul (fraction r b)).mul (scale_limit hu hz.snd_nhds))

theorem width_limit (r : ℝ) (held : Bool) (hw : Good w)
    (hu : Tendsto u atTop atTop) (hz : Tendsto z atTop (𝓝 p)) :
    Tendsto (fun j ↦ width r held w (u j) (z j)) atTop (𝓝 1) := by
  have h := (out_limit r held hw true hu hz).add (out_limit r held hw false hu hz)
  simpa only [add_zero] using! (h.div_atTop (tendsto_natCast_atTop_atTop.comp hu)).const_add 1

theorem gamma_limit {t : ℕ → ℝ} {T : ℝ} (hu : Tendsto u atTop atTop)
    (ht : Tendsto t atTop (𝓝 T)) (hT : 0 < T) :
    Tendsto (fun j ↦ gammaTerm (u j) (t j)) atTop (𝓝 (eulerMascheroniConstant * T)) := by
  have h : Tendsto (fun j ↦ gammaTerm (u j) (t j) - eulerMascheroniConstant * t j)
      atTop (𝓝 0) := by
    refine Metric.tendsto_nhds.mpr ?_
    intro ε hε
    have hG := Metric.tendstoUniformlyOn_iff.mp
      (Twopiece4GedProfilePath.gammaTerm_uniform (show 0 < T + 1 by positivity)) ε hε
    filter_upwards [hu.eventually hG, ht.eventually (Icc_mem_nhds hT (lt_add_one T))]
      with j hj hmem
    rw [dist_zero_right, ← dist_eq_norm, dist_comm]
    exact hj _ hmem
  simpa only [zero_add, sub_add_cancel] using h.add (ht.const_mul eulerMascheroniConstant)

variable {n : ℕ}

theorem width_eq (r : ℝ) (held : Bool) (w : Path) (hn : 0 < n) (p : Point) :
    width r held w n p = span held w n p * (2 * halfExt (p.2 / n))⁻¹ := by
  have hn' : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  have he : offset held w n p true + offset held w n p false =
      hard held w n + total p.1 := by simp [offset, side, total, hard]; ring
  simp only [width, totalWidth, out, fraction, ↓reduceIte, Bool.false_eq_true,
    span, scaleError, ← he]
  generalize (2 * halfExt (p.2 / n))⁻¹ = k
  field_simp
  ring

theorem center_eq (r : ℝ) (held : Bool) (w : Path) (hn : 0 < n) (p : Point) :
    center r held w n p = offset held w n p true / n + r * span held w n p := by
  change -out r held w n p true / n + r * width r held w n p = _
  have hn' : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  rw [width_eq r held w hn, out, scaleError, fraction, ite_eq_left rfl]
  generalize (2 * halfExt (p.2 / n))⁻¹ = k
  field_simp
  ring

/-- Equal inward displacements keep the reported mean fixed exactly. -/
theorem held_mean (r : ℝ) (w : Path) (hn : 0 < n) (hp : p ∈ smooth true) :
    center r true w n p + halfExt (p.2 / n) * (1 - 2*r) * width r true w n p = 1/2 := by
  have hn' : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  have ht := hp.1
  have he : 0 < halfExt (p.2 / n) := by
    unfold halfExt
    exact div_pos (Gamma_pos_of_pos (by positivity))
      (mul_pos two_pos (Gamma_pos_of_pos (by positivity)))
  rw [center_eq r true w hn, width_eq r true w hn]
  simp [offset, span, hard, start, anchor, side, total, hp.2 rfl]
  field_simp
  ring

theorem sample_eq (w : Path) (n : ℕ) (a d t : ℝ) (b : Bool) :
    GedMoving.sample w b n a d t =
      ∑ i : Fin n, edgePower n a d t (mark w b n i.val) := by
  simp only [GedMoving.sample, Finset.sum_fin_eq_sum_range]
  exact Finset.sum_congr rfl fun _ hi ↦ (ite_eq_left (Finset.mem_range.mp hi)).symm

theorem gain_eq (w : Path) (held : Bool) (hn : 0 < n) (hr : r ∈ Ioo (0 : ℝ) 1)
    (hp : 0 < p.2) (hW : 0 < width r held w n p) :
    gain r held w n p =
      drift n 0 (-(out r held w n p true + out r held w n p false)) + gammaTerm n p.2 -
      (GedMoving.sample w true n (r * width r held w n p) (out r held w n p true) p.2 +
      GedMoving.sample w false n ((1-r) * width r held w n p) (out r held w n p false) p.2) -
      hardValue held w n := by
  have he := likelihood_exact hn (obs (1/2) (1/2) n w) hr hp hW
  have hL (i : Fin n) : n * obs (1/2) (1/2) n w i = mark w true n i.val := by
    unfold obs mark BhattDepth.depth
    cases w.1 i.val <;> simp <;> ring
  have hR (i : Fin n) : n * (1 - obs (1/2) (1/2) n w i) = mark w false n i.val := by
    unfold obs mark BhattDepth.depth
    cases w.1 i.val <;> simp <;> ring
  unfold gain center width
  rw [he, sample_eq, sample_eq]
  simp only [hL, hR, Finset.sum_add_distrib, drift, sub_zero, neg_div, sub_neg_eq_add,
    totalWidth]

theorem limit_eq (held : Bool) (hw : Good w) (hr : r ∈ Ioo (0 : ℝ) 1) (hp : 0 < p.2) :
    GedWinner.limit (fraction r) held w p =
      -(disp r held w p true + disp r held w p false) + eulerMascheroniConstant * p.2 -
      (GedMoving.limit w true (disp r held w p true) (r * p.2) +
        GedMoving.limit w false (disp r held w p false) ((1-r) * p.2)) -
      (base held w true + base held w false) := by
  let g (b : Bool) := GedMoving.term w b (disp r held w p b) (fraction r b * p.2)
  have hg (b : Bool) : Summable (g b) :=
    GedMoving.summable hw b _ (mul_pos (fraction_pos hr b) hp)
  have h (i : ℕ) : g (w.1 i) i = GedWinner.penalty (fraction r) held w p i := by
    have ha := fraction_pos hr (w.1 i)
    simp only [g, GedMoving.term, ↓reduceIte, disp, GedWinner.penalty,
      GedWinner.loss, gap]
    congr 1
    field_simp
    ring
  have he : GedWinner.penalty (fraction r) held w p = fun i ↦ g true i + g false i := by
    funext i
    rw [← h]
    cases hi : w.1 i <;> simp [g, GedMoving.term, hi]
  rw [GedWinner.limit, ite_eq_left hp, he, (hg true).tsum_add (hg false)]
  change total p.1 - (GedMoving.limit w true (disp r held w p true) (r * p.2) +
    GedMoving.limit w false (disp r held w p false) ((1-r) * p.2)) = _
  simp only [disp, fraction, side, total, Bool.false_eq_true, ↓reduceIte]
  ring

theorem hardValue_limit (held : Bool) (hw : Good w) (hu : Tendsto u atTop atTop) :
    Tendsto (fun j ↦ hardValue held w (u j)) atTop
      (𝓝 (base held w true + base held w false)) :=
  BhattMoving.drift_limit hu tendsto_const_nhds (hard_limit hw held hu)

/-- Actual log likelihood gain over the hard interval on the normalized
uniform sample, along arbitrary moving positive-temperature trials. -/
theorem moving (hw : Good w) (held : Bool) (hr : r ∈ Ioo (0 : ℝ) 1)
    (hu : Tendsto u atTop atTop) (hz : Tendsto z atTop (𝓝 p)) (hp : 0 < p.2) :
    Tendsto (fun j ↦ gain r held w (u j) (z j)) atTop
      (𝓝 (GedWinner.limit (fraction r) held w p)) := by
  have hW := width_limit r held hw hu hz
  have hL := out_limit r held hw true hu hz
  have hR := out_limit r held hw false hu hz
  have ha (b : Bool) (s : ℝ) (hs : 0 < s) :
      Tendsto (fun j ↦ GedMoving.sample w b (u j) (s * width r held w (u j) (z j))
        (out r held w (u j) (z j) b) (z j).2) atTop
        (𝓝 (GedMoving.limit w b (disp r held w p b) (s * p.2))) := by
    have hs' := hW.const_mul s
    rw [mul_one] at hs'
    exact GedMoving.moving hw b hu hs' (out_limit r held hw b hu hz) hz.snd_nhds hs hp
  have hd := BhattMoving.drift_limit hu (tendsto_const_nhds (x := (0 : ℝ))) (hL.add hR).neg
  have hs := (ha true r hr.1).add (ha false (1-r) (sub_pos.mpr hr.2))
  rw [limit_eq held hw hr hp]
  apply (((hd.add (gamma_limit hu hz.snd_nhds hp)).sub hs).sub
    (hardValue_limit held hw hu)).congr'
  filter_upwards [hu.eventually (eventually_gt_atTop 0), hz.snd_nhds.eventually (lt_mem_nhds hp),
    hW.eventually (lt_mem_nhds one_pos)] with j hj ht hW'
  exact (gain_eq w held hj hr ht hW').symm

end Asymptotics.GedMovingGain
