module

public import Asymptotics.Families.TukeyMovingShape
import all Asymptotics.Families.TukeyMovingShape
import all Asymptotics.Families.TukeyFixedEndpointShape
import all Asymptotics.Families.TukeyFractionalResidual
import all Asymptotics.Families.TukeySubuniformEdge
import all UnivariateML.Family.AE10TukeyLambda
import all UnivariateML.Family.AE4TukeyLambda
import Mathlib.Analysis.Calculus.Deriv.Prod
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Curvature along the shape coordinate preserving both endpoints

The derivative of the score at a fixed observation contains a transport
term from the moving quantile. At either endpoint this term contributes
half of the leading logarithmic curvature.

## Deviations

The support is standardized to (0,2), with shape in (0,1).
Only the pure shape entry of the Hessian is considered here.
-/

@[expose] public section
open Real Set Filter Topology
namespace Asymptotics.TukeyLambdaRegular.MovingShape
open UnivariateML.AE10TukeyLambda
open UnivariateML.AE4TukeyLambda (quantileExtended)

noncomputable def score (s x : ℝ) :=
  fixedEndpointShapeScore s (interiorCDF (s, (x-1)/s))

noncomputable def hess (s x : ℝ) := deriv (fun t ↦ score t x) s

variable {s x u : ℝ}

private theorem rank_eq (hs : 0 < s) (hx : x ∈ Ioo (0 : ℝ) 2) :
    quantileExtended s (subuniformQuantileLevel s hs x) = (x-1)/s := by
  have he := (subuniform_quantile_inverse hs hx).2
  change 1 + s * quantileExtended s (subuniformQuantileLevel s hs x) = x at he
  exact (eq_div_iff hs.ne').mpr (by linarith)

theorem score_eq (hs : 0 < s) (hx : x ∈ Ioo (0 : ℝ) 2) :
    score s x = physicalFixedEndpointShapeScore s hs x := by
  unfold score
  rw [interiorCDF_eq (subuniform_quantile_inverse hs hx).1 (rank_eq hs hx)]
  rfl

theorem log_deriv (hs : 0 < s) (h1 : s < 1) (hx : x ∈ Ioo (0 : ℝ) 2) :
    HasDerivAt (fun t ↦ log (density x (subuniformParam t))) (score s x) s := by
  rw [score_eq hs hx]
  exact physical_shape_deriv hs h1 hx

theorem score_smooth (hs : 0 < s) (hx : x ∈ Ioo (0 : ℝ) 2) :
    ContDiffAt ℝ 1 (Function.uncurry score) (s,x) := by
  let A (p : ℝ × ℝ) := (p.1, (p.2-1)/p.1)
  have hi : subuniformQuantileLevel s hs x ∈ Ioo 0 1 := (subuniform_quantile_inverse hs hx).1
  have ha : ContDiffAt ℝ 1 A (s,x) := by unfold A; fun_prop (disch := exact hs.ne')
  have hc : AnalyticAt ℝ interiorCDF (A (s,x)) := by
    have h := analytic_CDF (l:=s) hi
    rw [rank_eq hs hx] at h
    exact h
  have hq : ContDiffAt ℝ 1 (fun p ↦ (p.1, interiorCDF (A p))) (s,x) :=
    contDiffAt_fst.prodMk ((hc.contDiffAt).comp _ ha)
  apply ContDiffAt.comp (s,x) _ hq (g:=Function.uncurry fixedEndpointShapeScore)
  change ContDiffAt ℝ 1 _ (s, interiorCDF (s,(x-1)/s))
  rw [interiorCDF_eq hi (rank_eq hs hx)]
  exact shape_contDiff hs hi

theorem score_deriv (hs : 0 < s) (hx : x ∈ Ioo (0 : ℝ) 2) :
    HasDerivAt (fun t ↦ score t x) (hess s x) s := by
  have hh := (score_smooth hs hx).differentiableAt (by norm_num)
  exact (hh.comp s (f:=fun t ↦ (t,x)) (by fun_prop)).hasDerivAt

theorem hess_cont (hs : 0 < s) (hx : x ∈ Ioo (0 : ℝ) 2) :
    ContinuousAt (Function.uncurry hess) (s,x) := by
  let G (p : ℝ × ℝ) (t : ℝ) := score t p.2
  have hg : ContDiffAt ℝ 1 (Function.uncurry G) ((s,x),s) :=
    (score_smooth hs hx).comp ((s,x),s) (f:=fun p : (ℝ × ℝ) × ℝ ↦ (p.2,p.1.2)) (by fun_prop)
  exact ((hg.fderiv (g := Prod.fst) contDiffAt_fst (show 0 + 1 ≤ 1 by norm_num)).clm_apply
    contDiffAt_const).continuousAt

private theorem along_rank (hs : 0 < s) (hu : u ∈ Ioo (0 : ℝ) 1)
    (hx : x ∈ Ioo (0 : ℝ) 2) (he : physical (subuniformParam s) u = x) :
    HasDerivAt (fun t ↦ fixedEndpointShapeScore t u)
      (hess s x + deriv (physicalFixedEndpointShapeScore s hs) x * shapeVelocity s u) s := by
  let Q (t : ℝ) := physical (subuniformParam t) u
  have hq : HasDerivAt Q (shapeVelocity s u) s := by
    have h := (((hasDerivAt_id' s).const_rpow hu.1).add_const 1).sub
      ((hasDerivAt_id' s).const_rpow (sub_pos.mpr hu.2))
    apply (h.congr_deriv (by unfold shapeVelocity; ring)).congr_of_eventuallyEq
    filter_upwards [Ioi_mem_nhds hs] with t ht using subuniform_physical_formula ht
  let D := fderiv ℝ (Function.uncurry score) (s,x)
  have hd : HasFDerivAt (Function.uncurry score) D (s,x) :=
    ((score_smooth hs hx).differentiableAt (by norm_num)).hasFDerivAt
  have hD : D (1,0) = hess s x :=
    (hd.comp_hasDerivAt s ((hasDerivAt_id' s).prodMk (hasDerivAt_const s x))).deriv.symm
  have hE : D (0,1) = deriv (physicalFixedEndpointShapeScore s hs) x := by
    have hh := hd.comp_hasDerivAt x ((hasDerivAt_const x s).prodMk (hasDerivAt_id' x))
    have e : physicalFixedEndpointShapeScore s hs =ᶠ[𝓝 x] (fun y ↦ score s y) := by
      filter_upwards [isOpen_Ioo.mem_nhds hx] with y hy using (score_eq hs hy).symm
    exact (hh.congr_of_eventuallyEq e).deriv.symm
  have hh : HasFDerivAt (Function.uncurry score) D (s,Q s) := by rwa [show Q s = x from he]
  have h := hh.comp_hasDerivAt s ((hasDerivAt_id' s).prodMk hq)
  rw [show ((1,shapeVelocity s u) : ℝ × ℝ) =
    (1,0) + shapeVelocity s u • (0,1) by ext <;> simp, map_add, map_smul, hD, hE,
    smul_eq_mul, mul_comm (shapeVelocity s u)] at h
  apply h.congr_of_eventuallyEq
  filter_upwards [Ioi_mem_nhds hs] with t ht
  change _ = fixedEndpointShapeScore t (interiorCDF (t,(1+t*quantileExtended t u-1)/t))
  rw [interiorCDF_eq hu (by rw [add_sub_cancel_left, mul_div_cancel_left₀ _ (ne_of_gt ht)])]

section Edge
variable {ι : Type*} {F : Filter ι} {q l y : ι → ℝ} {a : ℝ}

private theorem shape_flat_v (hq : Tendsto q F (𝓝[>] 0)) (hl : Tendsto l F (𝓝 a))
    (c : ℝ) : Flat F l (fun i t ↦ (1-q i)^(t-c)) 1 := by
  have hv := (tendsto_const_nhds (x:=(1:ℝ))).sub (tendsto_nhdsWithin_iff.mp hq).1
  rw [sub_zero] at hv
  have hp := (Flat.v_rpow hq (hl.sub_const c)).1
  refine ⟨hp,fun i ↦ log (1-q i)*1*(1-q i)^(l i-c),?_,?_⟩
  · filter_upwards [hv.eventually (lt_mem_nhds zero_lt_one)] with i hi
    exact ((hasDerivAt_id' _).sub_const c).const_rpow hi
  · simpa using hl.mul (((hv.log one_ne_zero).mul_const 1).mul hp)

private theorem shape_flat_log (hq : Tendsto q F (𝓝[>] 0)) (hl : Tendsto l F (𝓝 a))
    (ha' : a < 1) :
    Flat F l (fun i t ↦ q i^(1-t)) 0 ∧ Flat F l (fun i t ↦ q i^(1-t)*log (q i)) 0 := by
  have hp := (Flat.u_rpow_log hq (tendsto_const_nhds.sub hl) (sub_pos.mpr ha')).1
  have hw := (Flat.u_rpow hq (tendsto_const_nhds.sub hl) (sub_pos.mpr ha')).1
  have hsq : Tendsto (fun i ↦ q i^(1-l i)*log (q i)*log (q i)) F (𝓝 0) := by
    have hh := (Flat.u_rpow_log hq ((tendsto_const_nhds.sub hl).div_const 2)
      (half_pos (sub_pos.mpr ha'))).1
    have h := hh.mul hh
    rw [zero_mul] at h
    apply h.congr'
    filter_upwards [hq.eventually self_mem_nhdsWithin] with i hi
    rw [show 1-l i = (1-l i)/2+(1-l i)/2 by ring, rpow_add hi]
    ring_nf
  let d i := log (q i)*(-1)*q i^(1-l i)
  have hd : ∀ᶠ i in F, HasDerivAt (fun t ↦ q i^(1-t)) (d i) (l i) := by
    filter_upwards [hq.eventually self_mem_nhdsWithin] with i hi
    exact ((hasDerivAt_id' _).const_sub 1).const_rpow hi
  refine ⟨⟨hw,d,hd,?_⟩,hp,fun i ↦ d i * log (q i),hd.mono fun i h ↦ h.mul_const _,?_⟩
  · have h := hl.mul hp.neg
    rw [neg_zero,mul_zero] at h
    exact h.congr fun i ↦ by unfold d; ring
  · have h := hl.mul hsq.neg
    rw [neg_zero,mul_zero] at h
    exact h.congr fun i ↦ by unfold d; ring

private theorem shape_flat_coeff {g : ι → ℝ → ℝ}
    (hg : Flat F l g 0) (hl : Tendsto l F (𝓝 a)) (ha : 0 < a) :
    Flat F l (fun i t ↦ (t-1)/t * g i t) 0 := by
  obtain ⟨hg,d,hd,ht⟩ := hg
  have h := (hl.sub_const 1).div hl ha.ne'
  refine ⟨by simpa using h.mul hg, fun i ↦
    ((1*l i-(l i-1)*1)/l i^2) * g i (l i) + (l i-1)/l i * d i, ?_, ?_⟩
  · filter_upwards [hd, hl.eventually_ne ha.ne'] with i hi hj
    exact (((hasDerivAt_id' (l i)).sub_const 1).div (hasDerivAt_id' (l i)) hj).mul hi
  · have h₀ := ((hl.const_mul 1).sub ((hl.sub_const 1).mul_const 1)).div (hl.pow 2)
      (pow_ne_zero 2 ha.ne')
    have H := (hl.mul (h₀.mul hg)).add (h.mul ht)
    simp only [mul_zero, add_zero] at H
    exact H.congr fun i ↦ by simp only [Pi.div_apply]; ring

private theorem quantile_flat (hq : Tendsto q F (𝓝[>] 0)) (hl : Tendsto l F (𝓝 a))
    (ha : 0 < a) (ha' : a < 1) :
    Flat F l (fun i t ↦ fixedEndpointShapeScore t (q i) + 1/t + log (q i)/t) 0 := by
  have ht := (tendsto_nhdsWithin_iff.mp hq).1
  have hu : Flat F l (fun i _ ↦ q i) 0 := Flat.const ht
  have h1 : Flat F l (fun _ _ ↦ 1) 1 := Flat.const tendsto_const_nhds
  obtain ⟨hw,hp⟩ := shape_flat_log hq hl ha'
  have hc := shape_flat_v hq hl 1
  have hb := shape_flat_v hq hl 2
  have hv := shape_flat_v hq hl 0
  simp only [sub_zero] at hv
  have hd := h1.add (hw.mul hc)
  have hm := hw.mul (Flat.const (Flat.v_log_secant hq).1)
  have hA := ((hp.mul hc).sub ((hc.mul hu).mul hm)).div hd (by norm_num)
  have hB := (((hc.add (hd.mul hc)).add (hu.mul hb)).mul hp).add
    ((h1.sub ((hu.mul hw).mul hb)).mul (hm.mul hv))
  simp only [zero_mul, mul_zero, add_zero, sub_zero] at hB
  have h := hA.sub ((shape_flat_coeff hB hl ha).div (hd.mul hd) (by norm_num))
  simp only [zero_mul, mul_zero, add_zero, sub_zero, zero_div] at h
  obtain ⟨ht', d, hd', hd''⟩ := h
  have huI := (hq.eventually self_mem_nhdsWithin).and
    (ht.eventually (gt_mem_nhds (by norm_num : (0 : ℝ)<1)))
  refine ⟨?_, d, ?_, hd''⟩
  · apply ht'.congr'
    filter_upwards [hl.eventually (lt_mem_nhds ha),huI] with i hi hj
    exact (shape_score_remainder hi hj).symm
  · filter_upwards [hl.eventually (lt_mem_nhds ha),huI,hd'] with i hi hj hk
    apply hk.congr_of_eventuallyEq
    filter_upwards [Ioi_mem_nhds hi] with t ht using shape_score_remainder ht hj

/-- The physical shape curvature tends to minus infinity at either edge.
The limit permits simultaneous movement of the shape and the observation. -/
theorem left_hess_limit (hl : Tendsto l F (𝓝 a)) (ha : 0 < a) (ha' : a < 1)
    (hl0 : ∀ i, 0 < l i) (hy : Tendsto y F (𝓝[>] 0)) :
    Tendsto (fun i ↦ hess (l i) (y i) / log (y i)) F (𝓝 (2/a^3)) := by
  let q i := subuniformQuantileLevel (l i) (hl0 i) (y i)
  obtain ⟨hq,hr⟩ := edge_quantile hl ha' hl0 hy
  have hu : ∀ᶠ i in F, q i ∈ Ioo (0 : ℝ) 1 :=
    (hq.eventually self_mem_nhdsWithin).and
      ((tendsto_nhdsWithin_iff.mp hq).1.eventually (gt_mem_nhds (by norm_num)))
  have hx : ∀ᶠ i in F, y i ∈ Ioo (0 : ℝ) 2 :=
    (hy.eventually self_mem_nhdsWithin).and
      ((tendsto_nhdsWithin_iff.mp hy).1.eventually (gt_mem_nhds (by norm_num)))
  have hn : Tendsto (fun i ↦ (log (q i))⁻¹) F (𝓝 0) :=
    (tendsto_log_nhdsGT_zero.comp hq).inv_tendsto_atBot
  have hr' : Tendsto (fun i ↦ log (y i) / log (q i)) F (𝓝 a) := by
    have h := ((hr.log one_ne_zero).mul hn).add hl
    rw [mul_zero,zero_add] at h
    apply h.congr'
    filter_upwards [hu,hx] with i hi hj
    change log (y i / (q i)^(l i)) * _ + _ = _
    rw [log_div hj.1.ne' (rpow_pos_of_pos hi.1 _).ne', log_rpow hi.1]
    field_simp [(log_neg hi.1 hi.2).ne]
    ring
  have hv : Tendsto (fun i ↦ shapeVelocity (l i) (q i) / y i / log (q i)) F (𝓝 1) := by
    have hw := (Flat.u_rpow hq (tendsto_const_nhds.sub hl) (sub_pos.mpr ha')).1
    have h := (tendsto_const_nhds (x:=(1:ℝ)) |>.sub
      ((((Flat.v_rpow hq hl).1.mul (Flat.v_log_secant hq).1).mul hw).mul hn)).div hr one_ne_zero
    rw [mul_zero,sub_zero,div_one] at h
    apply h.congr'
    filter_upwards [hu,hx] with i hi hj
    change (1 - (1-q i)^l i * (log (1-q i)/q i) * q i^(1-l i) * (log (q i))⁻¹) /
      (y i / q i ^ l i) = _
    rw [rpow_sub hi.1,rpow_one]
    unfold shapeVelocity
    field_simp [hi.1.ne',hj.1.ne',(log_neg hi.1 hi.2).ne,(rpow_pos_of_pos hi.1 (l i)).ne']
  obtain ⟨_, d, hd, hd'⟩ := quantile_flat hq hl ha ha'
  have hz : Tendsto (fun i ↦ d i * (log (q i))⁻¹) F (𝓝 0) := by
    have h := ((hd'.div hl ha.ne').mul hn)
    rw [mul_zero] at h
    exact h.congr fun i ↦ by simp [mul_div_cancel_left₀ _ (hl0 i).ne']
  have h := ((hz.add ((hn.add_const 1).div (hl.pow 2) (pow_ne_zero _ ha.ne'))).sub
    ((left_shape_limits hl ha ha' hl0 hy).2.mul hv)).div hr' ha.ne'
  rw [show (0 + (0+1)/a^2 - -1/a^2 * 1)/a = 2/a^3 by ring] at h
  apply h.congr'
  filter_upwards [hu,hx,hd] with i hi hj hk
  have hD := along_rank (hl0 i) hi hj (subuniform_quantile_inverse (hl0 i) hj).2
  have hdq := ((hD.add ((hasDerivAt_const (l i) (1:ℝ)).div (hasDerivAt_id' (l i))
    (hl0 i).ne')).add ((hasDerivAt_const (l i) (log (q i))).div (hasDerivAt_id' (l i))
    (hl0 i).ne')).unique hk
  simp only [Pi.div_apply]
  rw [← hdq]
  dsimp only [q]
  have hlog := (log_neg hi.1 hi.2).ne
  have hl' := (hl0 i).ne'
  have hy' := hj.1.ne'
  dsimp only [q] at hlog
  by_cases hz' : log (y i) = 0
  · simp [hz']
  field_simp
  ring

end Edge

theorem hess_reflect (hs : 0 < s) (hx : x ∈ Ioo (0 : ℝ) 2) : hess s (2-x) = hess s x := by
  have he : (fun t ↦ score t (2-x)) =ᶠ[𝓝 s] (fun t ↦ score t x) := by
    filter_upwards [Ioi_mem_nhds hs] with t ht
    rw [score_eq ht (show 2-x ∈ Ioo (0 : ℝ) 2 by constructor <;> linarith [hx.1,hx.2]),
      score_eq ht hx, (shape_reflect ht hx).1]
  exact he.deriv_eq

/-- Uniform upper curvature and an integrable logarithmic envelope. -/
theorem hess_bound {p r : ℝ} (hp : 0 < p) (hr : r < 1) :
    ∃ C > 0, ∀ s ∈ Icc p r, ∀ x ∈ Ioo (0 : ℝ) 2,
      hess s x ≤ C ∧ |hess s x| ≤ C * (1 + |log (min x (2-x))|) := by
  suffices ∃ C > 0, ∀ s ∈ Icc p r, ∀ x ∈ Ioc (0 : ℝ) 1,
      hess s x ≤ C ∧ |hess s x| ≤ C * (1 + |log x|) by
    obtain ⟨C,hC,h⟩ := this
    refine ⟨C,hC,fun s hs x hx ↦ ?_⟩
    rcases le_total x 1 with h1|h1
    · rw [min_eq_left (by linarith : x ≤ 2-x)]
      exact h s hs x ⟨hx.1,h1⟩
    rw [min_eq_right (by linarith : 2-x ≤ x)]
    simpa only [hess_reflect (hp.trans_le hs.1) hx] using
      h s hs (2-x) ⟨sub_pos.mpr hx.2,by linarith⟩
  by_contra! h
  choose l hl y hy hn using fun n : ℕ ↦ h (n+1) (by positivity)
  have hk (n) : (l n, y n) ∈ Icc p r ×ˢ Icc (0 : ℝ) 1 :=
    ⟨hl n, (hy n).1.le, (hy n).2⟩
  obtain ⟨⟨a,b⟩, hab, f, hf, ht⟩ := (isCompact_Icc.prod isCompact_Icc).tendsto_subseq hk
  have hlarge : Tendsto (fun i ↦ (f i : ℝ)) atTop atTop :=
    tendsto_natCast_atTop_atTop.comp hf.tendsto_atTop
  have ha : 0 < a := hp.trans_le hab.1.1
  rcases hab.2.1.eq_or_lt with h0|h0
  · have hq : Tendsto (y ∘ f) atTop (𝓝[>] 0) :=
      tendsto_nhdsWithin_iff.mpr ⟨h0.symm ▸ ht.snd_nhds, .of_forall fun i ↦ (hy _).1⟩
    have hlim := left_hess_limit (l := l ∘ f) ht.fst_nhds ha (hab.1.2.trans_lt hr)
      (fun i ↦ hp.trans_le (hl _).1) hq
    obtain ⟨i,hi,hj,hlg,hn'⟩ := ((hlim.eventually (lt_mem_nhds (by positivity))).and
      ((hlim.eventually (gt_mem_nhds (show 2/a^3 < 2/a^3+1 by linarith))).and
      ((hlarge.eventually (eventually_gt_atTop (2/a^3))).and
      ((tendsto_log_nhdsGT_zero.comp hq).eventually (eventually_lt_atBot 0))))).exists
    have hh : log (y (f i)) < 0 := hn'
    have hneg : hess (l (f i)) (y (f i)) < 0 := by
      simpa using (lt_div_iff_of_neg hh).mp hi
    have hlow : ((f i:ℝ)+1)*log (y (f i)) < hess (l (f i)) (y (f i)) :=
      (div_lt_iff_of_neg hh).mp (hj.trans (add_lt_add_left hlg _))
    have hbad := hn (f i) (hneg.le.trans (by positivity))
    rw [abs_of_neg hh, abs_of_neg hneg] at hbad
    linarith [Nat.cast_nonneg (α:=ℝ) (f i)]
  have hlim := (hess_cont ha (show b ∈ Ioo (0 : ℝ) 2 from
    ⟨h0,hab.2.2.trans_lt (by norm_num)⟩)).tendsto.comp ht
  obtain ⟨i,hi,hj⟩ := ((hlarge.eventually (eventually_gt_atTop |hess a b|)).and
    (hlim.abs.eventually (gt_mem_nhds (show |hess a b| < |hess a b|+1 by linarith)))).exists
  have hh : |hess (l (f i)) (y (f i))| ≤ (f i:ℝ)+1 :=
    hj.le.trans (by change |hess a b|+1 ≤ _; linarith)
  exact (hn _ ((le_abs_self _).trans hh)).not_ge
    (hh.trans (le_mul_of_one_le_right (by positivity) (by linarith [abs_nonneg (log (y (f i)))])))

end Asymptotics.TukeyLambdaRegular.MovingShape
