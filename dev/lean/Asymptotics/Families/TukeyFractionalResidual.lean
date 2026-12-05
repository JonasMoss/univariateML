module

public import Asymptotics.Families.TukeyCriticalLocation
public import Asymptotics.Families.SupportEdgeTruncation
import all Asymptotics.Families.TukeyCriticalLocation
import all Asymptotics.Families.TukeySubuniformEdge
import all Asymptotics.Families.TukeyHeldScaleSelection
import all UnivariateML.Family.LocScaleTukeyLambda

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
namespace Asymptotics.TukeyLambdaRegular
open UnivariateML.LocScaleTukeyLambda
open UnivariateML.TLHeldScale (Q)

theorem subuniform_physical_formula {l u : ℝ} (hl : 0<l) :
    physical (subuniformParam l) u=u^l+1-(1-u)^l := by
  change 1+l*Q l u=_
  simp [Q,quantile,hl.ne']
  field_simp [hl.ne']
  ring

theorem subuniform_edge_slope_secant (l : ℝ) :
    Tendsto (fun u : ℝ ↦ (1-(1-u)^l)/u) (𝓝[>] 0) (𝓝 l) := by
  have hd : HasDerivAt (fun t : ℝ ↦ 1-t) (-1) 0 := by
    simpa [Pi.sub_def, id] using (hasDerivAt_const (0:ℝ) (1:ℝ)).sub (hasDerivAt_id (0:ℝ))
  have hp : HasDerivAt (fun t : ℝ ↦ (1-t)^l) (-l) 0 := by
    have hpow : HasDerivAt (fun x : ℝ ↦ x^l) (l * 1^(l-1)) ((fun t : ℝ ↦ 1-t) 0) := by
      simpa using Real.hasDerivAt_rpow_const (x := (1:ℝ)) (p := l) (Or.inl one_ne_zero)
    have h := hpow.comp 0 hd
    simpa [Function.comp_def] using h
  have h := (hasDerivAt_const (0:ℝ) (1:ℝ)).sub hp
  have h' : HasDerivAt (fun t : ℝ ↦ 1-(1-t)^l) l 0 := by simpa [Pi.sub_def] using h
  simpa [smul_eq_mul, div_eq_mul_inv, mul_comm] using h'.tendsto_slope_zero_right

/-- An exact second-order edge expansion in the quantile coordinate.
The residual after removal of the inverse-distance pole is of order
u^(1-2*l), not in general bounded for fractional shapes. -/
theorem subuniform_score_residual_quantile {l : ℝ} (hl : 0<l) (h1 : l<1) :
    Tendsto (fun u : ℝ ↦
      (physical (subuniformParam l) u*subuniformObsScore l u-(1/l-1))/u^(1-l))
      (𝓝[>] 0) (𝓝 ((1/l-1)*(l-2))) := by
  let a := 1/l-1
  let C (u : ℝ) := (1-u)^(1-l)
  let B (u : ℝ) := (1-u)^(2-l)
  let w (u : ℝ) := u^(1-l)
  let S (u : ℝ) := (1-(1-u)^l)/u
  have hu : Tendsto (fun u : ℝ ↦ u) (𝓝[>] 0) (𝓝 0) := tendsto_id.mono_left nhdsWithin_le_nhds
  have hw : Tendsto w (𝓝[>] 0) (𝓝 0) := hu.rpow_const_nhds_zero (by linarith)
  have hC : Tendsto C (𝓝[>] 0) (𝓝 1) := by
    simpa [C] using ((tendsto_const_nhds (x:=(1:ℝ))).sub hu).rpow_const (Or.inl (by norm_num))
  have hB : Tendsto B (𝓝[>] 0) (𝓝 1) := by
    simpa [B] using ((tendsto_const_nhds (x:=(1:ℝ))).sub hu).rpow_const (Or.inl (by norm_num))
  have hS : Tendsto S (𝓝[>] 0) (𝓝 l) := subuniform_edge_slope_secant l
  have hD := (tendsto_const_nhds (x:=(1:ℝ))).add (hw.div hC one_ne_zero)
  have hN := hS.sub (((tendsto_const_nhds (x:=(1:ℝ))).add (hw.mul hS)).mul (hu.div hB one_ne_zero))
  have hM := (hN.sub ((tendsto_const_nhds (x:=(2:ℝ))).div hC one_ne_zero)).sub (hw.div (hC.pow 2) (by norm_num))
  have h := (hM.div (hD.pow 2) (by norm_num)).const_mul a
  simp only [zero_div,add_zero,zero_mul,mul_zero,sub_zero,div_one,one_pow] at h
  apply h.congr'
  filter_upwards [self_mem_nhdsWithin (s:=Ioi (0:ℝ)),
    eventually_nhdsWithin_of_eventually_nhds (Iio_mem_nhds (show (0:ℝ)<1 by norm_num))] with u hu0 hu1
  have hu0 : 0<u := hu0
  have hv : 0<1-u := sub_pos.mpr hu1
  have hU := rpow_pos_of_pos hu0 l
  have hW : 0<w u := rpow_pos_of_pos hu0 _
  have hCpos : 0<C u := rpow_pos_of_pos hv _
  have hBpos : 0<B u := rpow_pos_of_pos hv _
  have hDpos : 0<1+w u/C u := by positivity
  have hA : u^(l-1)+(1-u)^(l-1)=u^(l-1)*(1+w u/C u) := by
    dsimp [w,C]
    rw [mul_add,mul_one,←mul_div_assoc,←rpow_add hu0,show l-1+(1-l)=0 by ring,rpow_zero]
    rw [show l-1= -(1-l) by ring,rpow_neg hv.le,one_div]
  have hB' : u^(l-2)-(1-u)^(l-2)=u^(l-2)*(1-w u*u/B u) := by
    dsimp [w,B]
    have he : u^(1-l)*u=u^(2-l) := by
      calc
        _ = u^(1-l)*u^(1:ℝ) := by rw [rpow_one]
        _ = _ := by rw [←rpow_add hu0]; congr 1; ring
    rw [he,
      mul_sub,mul_one,←mul_div_assoc,←rpow_add hu0,show l-2+(2-l)=0 by ring,rpow_zero]
    rw [show l-2= -(2-l) by ring,rpow_neg hv.le,one_div]
  have hpow : u^(l-2)/(u^(l-1))^2=(u^l)⁻¹ := by
    rw [←Real.rpow_natCast (u^(l-1)) 2,←Real.rpow_mul hu0.le,←rpow_sub hu0,
      show l-2-(l-1)*(↑(2:ℕ):ℝ)= -l by push_cast; ring,rpow_neg hu0.le]
  have hscore : subuniformObsScore l u=a*(u^l)⁻¹*(1-w u*u/B u)/(1+w u/C u)^2 := by
    unfold subuniformObsScore
    rw [hA,hB',mul_pow,←hpow]
    dsimp [a]
    field_simp [hl.ne',(rpow_pos_of_pos hu0 (l-1)).ne',hDpos.ne']
    ring
  have hgap : physical (subuniformParam l) u=u^l*(1+w u*S u) := by
    rw [subuniform_physical_formula hl]
    dsimp [w,S]
    rw [mul_add,mul_one,←mul_assoc,←rpow_add hu0,show l+(1-l)=1 by ring,rpow_one]
    field_simp [hu0.ne']
    ring
  change a*((S u-(1+w u*S u)*(u/B u)-2/C u-w u/(C u)^2)/(1+w u/C u)^2)=_
  change _ = (physical (subuniformParam l) u*subuniformObsScore l u-a)/w u
  rw [hscore,hgap]
  field_simp [hU.ne',hW.ne',hCpos.ne',hBpos.ne',hDpos.ne']
  ring

/-- Actual physical log-density score, with its left endpoint pole removed. -/
noncomputable def fractionalLeftResidual (l x : ℝ) : ℝ :=
  deriv (fun y ↦ log (density y (subuniformParam l))) x-(1/l-1)/x

theorem subuniform_quantile_inverse {l : ℝ} (hl : 0<l) {x : ℝ} (hx : x∈Ioo (0:ℝ) 2) :
    let u := clampedCDF hl ((x-1)/l)
    u∈Ioo 0 1 ∧ physical (subuniformParam l) u=x := by
  let u := clampedCDF hl ((x-1)/l)
  have hz : (x-1)/l∈Ioo (-1/l) (1/l) := by
    constructor
    · apply (lt_div_iff₀ hl).2
      rw [show (-1/l)*l= -1 by field_simp]
      linarith [hx.1]
    · apply (div_lt_iff₀ hl).2
      rw [show 1/l*l=1 by field_simp]
      linarith [hx.2]
  refine ⟨clampedCDF_interior hl hz,?_⟩
  have hq := clampedCDF_tight hl (Ioo_subset_Icc_self hz)
  change 1+l*Q l u=x
  rw [show Q l u=quantile l u by simp [Q,hl.ne'],hq]
  field_simp
  ring

theorem subuniform_quantile_inverse_tendsto {l : ℝ} (hl : 0<l) :
    Tendsto (fun x : ℝ ↦ clampedCDF hl ((x-1)/l)) (𝓝[>] 0) (𝓝[>] 0) := by
  let q (x : ℝ) := clampedCDF hl ((x-1)/l)
  have hc : Continuous q := (clampedCDF_continuous hl).comp (by fun_prop)
  have hzero : q 0=0 := by
    apply clampedCDF_graph hl (by norm_num : (0:ℝ)∈Icc 0 1)
    rw [quantile_zero hl]
    norm_num
  refine tendsto_nhdsWithin_iff.mpr ⟨?_,?_⟩
  · have h : Tendsto q (𝓝 (0:ℝ)) (𝓝 (q 0)) := hc.continuousAt.tendsto
    rw [hzero] at h
    exact h.mono_left nhdsWithin_le_nhds
  · filter_upwards [self_mem_nhdsWithin (s:=Ioi (0:ℝ)),
      eventually_nhdsWithin_of_eventually_nhds (Iio_mem_nhds (show (0:ℝ)<2 by norm_num))] with x hx hx'
    exact (subuniform_quantile_inverse hl (show x∈Ioo 0 2 from ⟨hx,hx'⟩)).1.1

/-- Physical second-order edge expansion. This gives the sharp power
needed for residual truncation in the fractional experiment. -/
theorem fractionalLeftResidual_limit {l : ℝ} (hl : 0<l) (h1 : l<1) :
    Tendsto (fun x : ℝ ↦ x^(2-1/l)*fractionalLeftResidual l x)
      (𝓝[>] 0) (𝓝 ((1/l-1)*(l-2))) := by
  let q (x : ℝ) := clampedCDF hl ((x-1)/l)
  have hq := subuniform_quantile_inverse_tendsto hl
  have hg := subuniform_edge (p:=subuniformParam l) hl h1
  have h0 : lowerEndpoint (subuniformParam l)=0 := by
    change 1-l/l=0
    rw [div_self hl.ne',sub_self]
  have h1' : (subuniformParam l) 1/(subuniformParam l) 2=1 := div_self hl.ne'
  rw [h0,h1'] at hg
  have H := ((subuniform_score_residual_quantile hl h1).comp hq).mul
    (((hg.comp hq).rpow_const (Or.inl one_ne_zero : (1:ℝ)≠0 ∨ 0≤1-1/l)))
  simp only [one_rpow,mul_one] at H
  apply H.congr'
  filter_upwards [self_mem_nhdsWithin (s:=Ioi (0:ℝ)),
    eventually_nhdsWithin_of_eventually_nhds (Iio_mem_nhds (show (0:ℝ)<2 by norm_num))] with x hx hx'
  have hx0 : 0<x := hx
  obtain ⟨hu,hphys⟩ := subuniform_quantile_inverse hl (show x∈Ioo 0 2 from ⟨hx,hx'⟩)
  change q x∈Ioo 0 1 at hu
  change physical (subuniformParam l) (q x)=x at hphys
  change (physical (subuniformParam l) (q x)*subuniformObsScore l (q x)-(1/l-1))/(q x)^(1-l)*
    ((physical (subuniformParam l) (q x)-0)/(q x)^l)^(1-1/l)=_
  rw [hphys,sub_zero,div_rpow hx0.le (rpow_nonneg hu.1.le _),
    ←rpow_mul hu.1.le,show l*(1-1/l)= -(1-l) by field_simp; ring,
    rpow_neg hu.1.le]
  unfold fractionalLeftResidual
  rw [←hphys,(subuniformObsScore_deriv hl h1 hu).deriv,hphys]
  have hpow : x^(2-1/l)=x^(1-1/l)*x := by
    calc
      _ = x^((1-1/l)+1) := by congr 1; ring
      _ = _ := by rw [rpow_add hx0,rpow_one]
  rw [hpow]
  field_simp [(rpow_pos_of_pos hu.1 (1-l)).ne',hx0.ne']

theorem fractionalLeftResidual_bound_near {l : ℝ} (hl : 0<l) (h1 : l<1) :
    ∃ C>0,∃ δ>0,∀ x∈Ioo (0:ℝ) δ,
      |fractionalLeftResidual l x|≤C*x^(1/l-2) := by
  let L := (1/l-1)*(l-2)
  let C := |L|+1
  have hC : 0<C := by dsimp [C]; positivity
  have ht := fractionalLeftResidual_limit hl h1
  have he : ∀ᶠ x in 𝓝[>] (0:ℝ), |x^(2-1/l)*fractionalLeftResidual l x|<C :=
    (ht.abs.eventually (Iio_mem_nhds (show |L|<C by dsimp [C]; linarith)))
  obtain ⟨δ,hδ,h⟩ := (mem_nhdsGT_iff_exists_Ioo_subset.mp he)
  refine ⟨C,hC,δ,hδ,?_⟩
  intro x hx
  have h' := h hx
  change |x^(2-1/l)*fractionalLeftResidual l x|<C at h'
  rw [abs_mul,abs_of_nonneg (rpow_nonneg hx.1.le _)] at h'
  -- multiply the inverse power back using rpow_neg
  have h'' : |fractionalLeftResidual l x|≤C/x^(2-1/l) :=
    (le_div_iff₀ (rpow_pos_of_pos hx.1 _)).2 (by linarith only [h'])
  rw [div_eq_mul_inv,←rpow_neg hx.1.le,show -(2-1/l)=1/l-2 by ring] at h''
  exact h''

/-- The actual inverse quantile derivative, in fixed-endpoint units. -/
theorem subuniform_inverse_deriv {l x : ℝ} (hl : 0<l) (hx : x∈Ioo (0:ℝ) 2) :
    let q (y : ℝ) := clampedCDF hl ((y-1)/l)
    HasDerivAt q (1/(l*jumpWeightDenom l (q x))) x := by
  let q (y : ℝ) := clampedCDF hl ((y-1)/l)
  obtain ⟨hu,he⟩ := subuniform_quantile_inverse hl hx
  change q x∈Ioo 0 1 at hu
  have hd := physical_deriv (p:=subuniformParam l) hu
  have hD : 0<l*jumpWeightDenom l (q x) := mul_pos hl (jumpWeightDenom_pos hu)
  have hd' : HasDerivAt (physical (subuniformParam l)) (l*jumpWeightDenom l (q x)) (q x) := by
    convert hd using 1
    rfl
  have hc : Continuous q := (clampedCDF_continuous hl).comp (by fun_prop)
  have h := hd'.of_local_left_inverse hc.continuousAt hD.ne'
    (show ∀ᶠ y in 𝓝 x,physical (subuniformParam l) (q y)=y by
      filter_upwards [Ioo_mem_nhds hx.1 hx.2] with y hy
      exact (subuniform_quantile_inverse hl hy).2)
  simpa [one_div] using h

noncomputable def subuniformPhysicalScore (l : ℝ) (hl : 0<l) (x : ℝ) :=
  subuniformObsScore l (clampedCDF hl ((x-1)/l))

theorem subuniformPhysicalScore_eq {l : ℝ} (hl : 0<l) (h1 : l<1) {x : ℝ} (hx : x∈Ioo (0:ℝ) 2) :
    subuniformPhysicalScore l hl x=deriv (fun y ↦ log (density y (subuniformParam l))) x := by
  obtain ⟨hu,he⟩ := subuniform_quantile_inverse hl hx
  rw [←he,(subuniformObsScore_deriv hl h1 hu).deriv,he]
  rfl

noncomputable def subuniformScoreD (l u : ℝ) :=
  let D := jumpWeightDenom l u
  let B := jumpWeightSlope l u
  let C := (l-1)*(l-2)*(u^(l-3)+(1-u)^(l-3))
  (-C*D+2*B^2)/(l^2*D^4)

/-- Actual second log-density derivative. -/
theorem subuniformPhysicalScore_deriv {l x : ℝ} (hl : 0<l) (hx : x∈Ioo (0:ℝ) 2) :
    HasDerivAt (subuniformPhysicalScore l hl)
      (subuniformScoreD l (clampedCDF hl ((x-1)/l))) x := by
  let q (y : ℝ) := clampedCDF hl ((y-1)/l)
  let u := q x
  obtain ⟨hu,_⟩ := subuniform_quantile_inverse hl hx
  have hD := jumpWeightDenom_pos (l:=l) hu
  have hB := ((jumpWeightSlope_deriv (l:=l) hu).neg).div
    (((jumpWeightDenom_deriv (l:=l) hu).pow 2).const_mul l)
    (mul_ne_zero hl.ne' (pow_ne_zero 2 hD.ne'))
  have h := hB.comp x (subuniform_inverse_deriv hl hx)
  convert h using 1
  · funext y
    simp [subuniformPhysicalScore,subuniformObsScore,jumpWeightSlope,jumpWeightDenom,Function.comp_def,Pi.div_apply,Pi.neg_apply,Pi.pow_apply, neg_mul]
    congr 1
    ring
  · unfold subuniformScoreD
    dsimp [u,q]
    field_simp [hl.ne',hD.ne']
    ring

/-- The second derivative has the corresponding second-order expansion.
In particular its residual has order distance^(alpha-3). -/
theorem subuniform_score_deriv_residual_quantile {l : ℝ} (hl : 0<l) (h1 : l<1) :
    Tendsto (fun u : ℝ ↦
      ((physical (subuniformParam l) u)^2*subuniformScoreD l u+(1/l-1))/u^(1-l))
      (𝓝[>] 0) (𝓝 ((1/l-1)*(l-2)*(1/l-2))) := by
  let k := l-1
  let m := l-2
  let w (u : ℝ) := u^(1-l)
  let C (u : ℝ) := (1-u)^(1-l)
  let B (u : ℝ) := (1-u)^(2-l)
  let F (u : ℝ) := (1-u)^(3-l)
  let S (u : ℝ) := (1-(1-u)^l)/u
  let A (u : ℝ) := 1+w u/C u
  let T (u : ℝ) := 1-w u*u/B u
  let U (u : ℝ) := 1+w u*u^2/F u
  let G (u : ℝ) := 1+w u*S u
  let N (u : ℝ) := -k*m*U u*A u+2*k^2*(T u)^2
  have hu : Tendsto (fun u : ℝ ↦ u) (𝓝[>] 0) (𝓝 0) := tendsto_id.mono_left nhdsWithin_le_nhds
  have hw : Tendsto w (𝓝[>] 0) (𝓝 0) := hu.rpow_const_nhds_zero (by linarith)
  have hC : Tendsto C (𝓝[>] 0) (𝓝 1) := by
    simpa [C] using ((tendsto_const_nhds (x:=(1:ℝ))).sub hu).rpow_const (Or.inl (by norm_num))
  have hB : Tendsto B (𝓝[>] 0) (𝓝 1) := by
    simpa [B] using ((tendsto_const_nhds (x:=(1:ℝ))).sub hu).rpow_const (Or.inl (by norm_num))
  have hF : Tendsto F (𝓝[>] 0) (𝓝 1) := by
    simpa [F] using ((tendsto_const_nhds (x:=(1:ℝ))).sub hu).rpow_const (Or.inl (by norm_num))
  have hS : Tendsto S (𝓝[>] 0) (𝓝 l) := subuniform_edge_slope_secant l
  have hA : Tendsto A (𝓝[>] 0) (𝓝 1) := by simpa [A] using tendsto_const_nhds.add (hw.div hC one_ne_zero)
  have hT : Tendsto T (𝓝[>] 0) (𝓝 1) := by simpa [T] using tendsto_const_nhds.sub ((hw.mul hu).div hB one_ne_zero)
  have hU : Tendsto U (𝓝[>] 0) (𝓝 1) := by simpa [U] using tendsto_const_nhds.add ((hw.mul (hu.pow 2)).div hF one_ne_zero)
  have hG : Tendsto G (𝓝[>] 0) (𝓝 1) := by simpa [G] using tendsto_const_nhds.add (hw.mul hS)
  have hN : Tendsto N (𝓝[>] 0) (𝓝 (k*l)) := by
    have h := ((hU.mul hA).const_mul (-k*m)).add ((hT.pow 2).const_mul (2*k^2))
    have he : -k*m*(1*1)+2*k^2*1^2=k*l := by dsimp [k,m]; ring
    rw [he] at h
    simpa only [N,mul_assoc] using h
  have h1N := ((tendsto_const_nhds (x:=(1:ℝ))).div hC one_ne_zero).add
    (((hu.pow 2).div hF one_ne_zero).mul hA)
  have h2N := (hu.div hB one_ne_zero).mul (hT.add_const 1)
  have hR := (h1N.const_mul (-k*m)).sub (h2N.const_mul (2*k^2))
  have hG' := (hS.mul (hG.add_const 1)).mul hN
  have hA' := ((((hA.pow 3).add (hA.pow 2)).add hA).add_const 1).div hC one_ne_zero
  have H := ((hG'.add hR).sub (hA'.const_mul (k*l))).div
    ((hA.pow 4).const_mul (l^2)) (by positivity)
  have he : (l*(1+1)*(k*l)+(-k*m*(1/1+0^2/1*1)-2*k^2*(0/1*(1+1)))-
      k*l*((1^3+1^2+1+1)/1))/(l^2*1^4)=(1/l-1)*(l-2)*(1/l-2) := by
    dsimp [k,m]
    field_simp [hl.ne']
    <;> ring
  rw [he] at H
  apply H.congr'
  filter_upwards [self_mem_nhdsWithin (s:=Ioi (0:ℝ)),
    eventually_nhdsWithin_of_eventually_nhds (Iio_mem_nhds (show (0:ℝ)<1 by norm_num))] with u hu0 hu1
  have hu0 : 0<u := hu0
  have hv : 0<1-u := sub_pos.mpr hu1
  have hwp : 0<w u := rpow_pos_of_pos hu0 _
  have hCp : 0<C u := rpow_pos_of_pos hv _
  have hBp : 0<B u := rpow_pos_of_pos hv _
  have hFp : 0<F u := rpow_pos_of_pos hv _
  have hAp : 0<A u := by dsimp [A]; positivity
  have hUp := rpow_pos_of_pos hu0 l
  have hD : jumpWeightDenom l u=u^(l-1)*A u := by
    unfold jumpWeightDenom
    dsimp [A,w,C]
    rw [mul_add,mul_one,←mul_div_assoc,←rpow_add hu0,show l-1+(1-l)=0 by ring,rpow_zero]
    rw [show l-1= -(1-l) by ring,rpow_neg hv.le,one_div]
  have hP : jumpWeightSlope l u=k*u^(l-2)*T u := by
    unfold jumpWeightSlope
    dsimp [k,T,w,B]
    have he' : u^(1-l)*u=u^(2-l) := by
      calc
        _ = u^(1-l)*u^(1:ℝ) := by rw [rpow_one]
        _ = _ := by rw [←rpow_add hu0]; congr 1; ring
    rw [he']
    have hh : u^(l-2)*(1-u^(2-l)/(1-u)^(2-l))=u^(l-2)-(1-u)^(l-2) := by
      rw [mul_sub,mul_one,←mul_div_assoc,←rpow_add hu0,show l-2+(2-l)=0 by ring,rpow_zero]
      rw [show l-2= -(2-l) by ring,rpow_neg hv.le,one_div]
    rw [mul_assoc,hh]
  have hQ : u^(l-3)+(1-u)^(l-3)=u^(l-3)*U u := by
    dsimp [U,w,F]
    have he' : u^(1-l)*u^2=u^(3-l) := by
      rw [←rpow_natCast,←rpow_add hu0]; congr 1; push_cast; ring
    rw [he',mul_add,mul_one,←mul_div_assoc,←rpow_add hu0,show l-3+(3-l)=0 by ring,rpow_zero]
    rw [show l-3= -(3-l) by ring,rpow_neg hv.le,one_div]
  have hgap : physical (subuniformParam l) u=u^l*G u := by
    rw [subuniform_physical_formula hl]
    dsimp [G,w,S]
    rw [mul_add,mul_one,←mul_assoc,←rpow_add hu0,show l+(1-l)=1 by ring,rpow_one]
    field_simp [hu0.ne']
    ring
  have hpow : (u^l)^2*(u^(l-2))^2=(u^(l-1))^4 := by
    rw [←rpow_natCast (u^l),←rpow_natCast (u^(l-2)),←rpow_natCast (u^(l-1)),
      ←rpow_mul hu0.le,←rpow_mul hu0.le,←rpow_mul hu0.le,←rpow_add hu0]
    congr 1
    push_cast
    ring
  have hpow' : u^(l-3)*u^(l-1)=(u^(l-2))^2 := by
    rw [←rpow_add hu0,←rpow_natCast,←rpow_mul hu0.le]
    congr 1
    push_cast
    ring
  have hD' : (physical (subuniformParam l) u)^2*subuniformScoreD l u=(G u)^2*N u/(l^2*(A u)^4) := by
    rw [hgap,subuniformScoreD,hD,hP,hQ]
    rw [←mul_div_assoc]
    change (u^l*G u)^2*(-(k*m*(u^(l-3)*U u))*(u^(l-1)*A u)+2*(k*u^(l-2)*T u)^2)/
      (l^2*(u^(l-1)*A u)^4)=_
    have he' : -(k*m*(u^(l-3)*U u))*(u^(l-1)*A u)+2*(k*u^(l-2)*T u)^2=
        (u^(l-2))^2*N u := by
      unfold N
      rw [show -(k*m*(u^(l-3)*U u))*(u^(l-1)*A u)=
          (u^(l-3)*u^(l-1))*(-k*m*U u*A u) by ring,hpow']
      ring
    rw [he',mul_pow,mul_pow,show (u^l)^2*(G u)^2*((u^(l-2))^2*N u)=
      ((u^l)^2*(u^(l-2))^2)*((G u)^2*N u) by ring,hpow]
    field_simp [hl.ne',hAp.ne',(rpow_pos_of_pos hu0 (l-1)).ne']
  change (S u*(G u+1)*N u+(-k*m*(1/C u+u^2/F u*A u)-2*k^2*(u/B u*(T u+1)))-
      k*l*((A u^3+A u^2+A u+1)/C u))/(l^2*A u^4)=
    ((physical (subuniformParam l) u)^2*subuniformScoreD l u+(1/l-1))/w u
  rw [hD']
  dsimp [N,G,U,A,T,k,m]
  field_simp [hl.ne',hwp.ne',hCp.ne',hBp.ne',hFp.ne',hAp.ne']
  ring

noncomputable def fractionalLeftResidualD (l : ℝ) (hl : 0<l) (x : ℝ) :=
  subuniformScoreD l (clampedCDF hl ((x-1)/l))+(1/l-1)/x^2

theorem fractionalLeftResidual_deriv {l x : ℝ} (hl : 0<l) (h1 : l<1) (hx : x∈Ioo (0:ℝ) 2) :
    HasDerivAt (fractionalLeftResidual l) (fractionalLeftResidualD l hl x) x := by
  have h := (subuniformPhysicalScore_deriv hl hx).sub
    ((hasDerivAt_const x (1/l-1)).div (hasDerivAt_id x) hx.1.ne')
  have he : fractionalLeftResidual l =ᶠ[𝓝 x] (fun y ↦ subuniformPhysicalScore l hl y-(1/l-1)/y) := by
    filter_upwards [Ioo_mem_nhds hx.1 hx.2] with y hy
    rw [fractionalLeftResidual,subuniformPhysicalScore_eq hl h1 hy]
  have h' : HasDerivAt (fun y ↦ subuniformPhysicalScore l hl y-(1/l-1)/y)
      (fractionalLeftResidualD l hl x) x := by
    convert h using 1
    · funext y; rfl
    · unfold fractionalLeftResidualD
      simp
      ring
  exact h'.congr_of_eventuallyEq he


theorem fractionalLeftResidualD_limit {l : ℝ} (hl : 0<l) (h1 : l<1) :
    Tendsto (fun x : ℝ ↦ x^(3-1/l)*fractionalLeftResidualD l hl x)
      (𝓝[>] 0) (𝓝 ((1/l-1)*(l-2)*(1/l-2))) := by
  let q (x : ℝ) := clampedCDF hl ((x-1)/l)
  have hq := subuniform_quantile_inverse_tendsto hl
  have hg := subuniform_edge (p:=subuniformParam l) hl h1
  have h0 : lowerEndpoint (subuniformParam l)=0 := by
    change 1-l/l=0
    rw [div_self hl.ne',sub_self]
  have h1' : (subuniformParam l) 1/(subuniformParam l) 2=1 := div_self hl.ne'
  rw [h0,h1'] at hg
  have H := ((subuniform_score_deriv_residual_quantile hl h1).comp hq).mul
    (((hg.comp hq).rpow_const (Or.inl one_ne_zero : (1:ℝ)≠0 ∨ 0≤1-1/l)))
  simp only [one_rpow,mul_one] at H
  apply H.congr'
  filter_upwards [self_mem_nhdsWithin (s:=Ioi (0:ℝ)),
    eventually_nhdsWithin_of_eventually_nhds (Iio_mem_nhds (show (0:ℝ)<2 by norm_num))] with x hx hx'
  have hx0 : 0<x := hx
  obtain ⟨hu,hphys⟩ := subuniform_quantile_inverse hl (show x∈Ioo 0 2 from ⟨hx,hx'⟩)
  change q x∈Ioo 0 1 at hu
  change physical (subuniformParam l) (q x)=x at hphys
  change ((physical (subuniformParam l) (q x))^2*subuniformScoreD l (q x)+(1/l-1))/(q x)^(1-l)*
    ((physical (subuniformParam l) (q x)-0)/(q x)^l)^(1-1/l)=_
  rw [hphys,sub_zero,div_rpow hx0.le (rpow_nonneg hu.1.le _),
    ←rpow_mul hu.1.le,show l*(1-1/l)= -(1-l) by field_simp; ring,
    rpow_neg hu.1.le]
  unfold fractionalLeftResidualD
  have hpow : x^(3-1/l)=x^(1-1/l)*x^2 := by
    calc
      _ = x^((1-1/l)+2) := by congr 1; ring
      _ = _ := by rw [rpow_add hx0, rpow_two]
  rw [hpow]
  change _ = x^(1-1/l)*x^2*(subuniformScoreD l (q x)+(1/l-1)/x^2)
  field_simp [(rpow_pos_of_pos hu.1 (1-l)).ne',hx0.ne']

theorem fractionalLeftResidualD_bound_near {l : ℝ} (hl : 0<l) (h1 : l<1) :
    ∃ C>0,∃ δ>0,∀ x∈Ioo (0:ℝ) δ,
      |fractionalLeftResidualD l hl x|≤C*x^(1/l-3) := by
  let L := (1/l-1)*(l-2)*(1/l-2)
  let C := |L|+1
  have hC : 0<C := by dsimp [C]; positivity
  have ht := fractionalLeftResidualD_limit hl h1
  have he : ∀ᶠ x in 𝓝[>] (0:ℝ), |x^(3-1/l)*fractionalLeftResidualD l hl x|<C :=
    (ht.abs.eventually (Iio_mem_nhds (show |L|<C by dsimp [C]; linarith)))
  obtain ⟨δ,hδ,h⟩ := (mem_nhdsGT_iff_exists_Ioo_subset.mp he)
  refine ⟨C,hC,δ,hδ,?_⟩
  intro x hx
  have h' := h hx
  change |x^(3-1/l)*fractionalLeftResidualD l hl x|<C at h'
  rw [abs_mul,abs_of_nonneg (rpow_nonneg hx.1.le _)] at h'
  have h'' : |fractionalLeftResidualD l hl x|≤C/x^(3-1/l) :=
    (le_div_iff₀ (rpow_pos_of_pos hx.1 _)).2 (by linarith only [h'])
  rw [div_eq_mul_inv,←rpow_neg hx.1.le,show -(3-1/l)=1/l-3 by ring] at h''
  exact h''

/-- Log-concavity on the interior of every subuniform support.
This is a global derivative sign, not just an edge approximation. -/
theorem subuniformScoreD_neg {l u : ℝ} (hl : 0<l) (h1 : l<1) (hu : u∈Ioo 0 1) :
    subuniformScoreD l u<0 := by
  let v := 1-u
  have hv : 0<v := sub_pos.mpr hu.2
  let D := u^(l-1)+v^(l-1)
  let E := u^(l-3)+v^(l-3)
  let B := u^(l-2)-v^(l-2)
  have hD : 0<D := add_pos (rpow_pos_of_pos hu.1 _) (rpow_pos_of_pos hv _)
  have hE : 0<E := add_pos (rpow_pos_of_pos hu.1 _) (rpow_pos_of_pos hv _)
  have hu2 : u^(l-3)*u^(l-1)=(u^(l-2))^2 := by
    rw [←rpow_add hu.1,←rpow_natCast,←rpow_mul hu.1.le]
    congr 1; push_cast; ring
  have hv2 : v^(l-3)*v^(l-1)=(v^(l-2))^2 := by
    rw [←rpow_add hv,←rpow_natCast,←rpow_mul hv.le]
    congr 1; push_cast; ring
  have hB : B^2≤E*D := by
    dsimp [B,E,D]
    rw [add_mul,mul_add,mul_add,hu2,hv2,sub_sq]
    have hcross1 : 0≤u^(l-3)*v^(l-1) := mul_nonneg (rpow_nonneg hu.1.le _) (rpow_nonneg hv.le _)
    have hcross2 : 0≤v^(l-3)*u^(l-1) := mul_nonneg (rpow_nonneg hv.le _) (rpow_nonneg hu.1.le _)
    have hcross3 : 0≤u^(l-2)*v^(l-2) := mul_nonneg (rpow_nonneg hu.1.le _) (rpow_nonneg hv.le _)
    linarith
  unfold subuniformScoreD
  change (-((l-1)*(l-2)*E)*D+2*((l-1)*B)^2)/(l^2*D^4)<0
  apply div_neg_of_neg_of_pos _ (by positivity)
  have h := mul_le_mul_of_nonneg_left hB (show 0≤2*(l-1)^2 by positivity)
  have he : 0<(1-l)*l*(E*D) := mul_pos (mul_pos (sub_pos.mpr h1) hl) (mul_pos hE hD)
  nlinarith only [h,he]

theorem subuniformPhysicalScore_strictAnti {l : ℝ} (hl : 0<l) (h1 : l<1) :
    StrictAntiOn (subuniformPhysicalScore l hl) (Ioo 0 2) := by
  apply strictAntiOn_of_deriv_neg (convex_Ioo _ _)
  · exact continuousOn_of_forall_continuousAt fun x hx ↦ (subuniformPhysicalScore_deriv hl hx).continuousAt
  · intro x hx
    rw [interior_Ioo] at hx
    rw [(subuniformPhysicalScore_deriv hl hx).deriv]
    exact subuniformScoreD_neg hl h1 (subuniform_quantile_inverse hl hx).1

theorem subuniformPhysicalScore_midpoint {l : ℝ} (hl : 0<l) :
    subuniformPhysicalScore l hl 1=0 := by
  have he : clampedCDF hl ((1-1)/l)=1/2 := by
    apply clampedCDF_graph hl (by norm_num)
    rw [quantile,show 1-(1/2:ℝ)=1/2 by norm_num,sub_self,zero_div]
    simp
  unfold subuniformPhysicalScore
  rw [he]
  unfold subuniformObsScore
  rw [show 1-(1/2:ℝ)=1/2 by norm_num,sub_self,mul_zero,zero_div]

theorem subuniformPhysicalScore_reflect {l : ℝ} (hl : 0<l) (h1 : l<1) {x : ℝ} (hx : x∈Ioo 0 2) :
    subuniformPhysicalScore l hl (2-x)= -subuniformPhysicalScore l hl x := by
  let q := clampedCDF hl ((x-1)/l)
  obtain ⟨hu,he⟩ := subuniform_quantile_inverse hl hx
  have hu' : 1-q∈Icc (0:ℝ) 1 := by
    change q∈Ioo (0:ℝ) 1 at hu
    exact ⟨by linarith [hu.2],by linarith [hu.1]⟩
  have hq : quantile l q=(x-1)/l := by
    change physical (subuniformParam l) q=x at he
    change 1+l*Q l q=x at he
    rw [show Q l q=quantile l q by simp [Q,hl.ne']] at he
    apply (eq_div_iff hl.ne').mpr
    linarith only [he]
  have he' : clampedCDF hl ((2-x-1)/l)=1-q := by
    apply clampedCDF_graph hl hu'
    rw [reflect_quantile',hq]
    ring
  unfold subuniformPhysicalScore
  rw [he']
  change subuniformObsScore l (1-q)= -subuniformObsScore l q
  unfold subuniformObsScore
  rw [show 1-(1-q)=q by ring]
  ring

end Asymptotics.TukeyLambdaRegular
end
