module

public import Asymptotics.Families.TukeyHeldScaleJumpBounds
public import Asymptotics.Families.TukeyHeldJumpConfinement
import all Asymptotics.Families.TukeyHeldJumpConfinement
import all Asymptotics.Families.TukeyHeldJumpEndpoints
import all UnivariateML.Family.LocScaleTukeyLambda
import Mathlib.Analysis.Convex.Deriv

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
namespace Asymptotics.TukeyLambdaRegular
open UnivariateML.LocScaleTukeyLambda

noncomputable def jumpWeightDenom (l u : ℝ) := u^(l-1)+(1-u)^(l-1)
noncomputable def jumpWeightSlope (l u : ℝ) := (l-1)*(u^(l-2)-(1-u)^(l-2))

theorem jumpWeightDenom_pos {l u : ℝ} (hu : u∈Ioo (0:ℝ) 1) :
    0<jumpWeightDenom l u :=
  add_pos (rpow_pos_of_pos hu.1 _) (rpow_pos_of_pos (sub_pos.mpr hu.2) _)

theorem jumpWeightDenom_deriv {l u : ℝ} (hu : u∈Ioo (0:ℝ) 1) :
    HasDerivAt (jumpWeightDenom l) (jumpWeightSlope l u) u := by
  have h1 := Real.hasDerivAt_rpow_const (x:=u) (p:=l-1) (Or.inl hu.1.ne')
  have h2 := (Real.hasDerivAt_rpow_const (x:=1-u) (p:=l-1)
    (Or.inl (sub_pos.mpr hu.2).ne')).comp u ((hasDerivAt_id u).const_sub 1)
  convert h1.add h2 using 1
  · rfl
  · unfold jumpWeightSlope
    rw [show l-1-1=l-2 by ring]
    ring

theorem jumpWeightSlope_deriv {l u : ℝ} (hu : u∈Ioo (0:ℝ) 1) :
    HasDerivAt (jumpWeightSlope l)
      ((l-1)*(l-2)*(u^(l-3)+(1-u)^(l-3))) u := by
  have h1 := Real.hasDerivAt_rpow_const (x:=u) (p:=l-2) (Or.inl hu.1.ne')
  have h2 := (Real.hasDerivAt_rpow_const (x:=1-u) (p:=l-2)
    (Or.inl (sub_pos.mpr hu.2).ne')).comp u ((hasDerivAt_id u).const_sub 1)
  convert (h1.sub h2).const_mul (l-1) using 1
  · rfl
  · rw [show l-2-1=l-3 by ring]
    ring

noncomputable def jumpLogSlope (l u : ℝ) :=
  -jumpWeightSlope l u/(jumpWeightDenom l u)^2

/-- For the U-shaped jump model the log-density slope is strictly
increasing in quantile level. -/
theorem jumpLogSlope_strictMono {l : ℝ} (hl : 1<l) (h2 : l<2) :
    StrictMonoOn (jumpLogSlope l) (Ioo 0 1) := by
  apply strictMonoOn_of_deriv_pos (convex_Ioo _ _)
  · apply ContinuousOn.div
    · exact (continuousOn_of_forall_continuousAt fun u hu ↦
        (jumpWeightSlope_deriv (l:=l) hu).continuousAt).neg
    · exact (continuousOn_of_forall_continuousAt fun u hu ↦
        (jumpWeightDenom_deriv (l:=l) hu).continuousAt).pow 2
    · intro u hu; exact pow_ne_zero _ (jumpWeightDenom_pos hu).ne'
  · intro u hu
    rw [interior_Ioo] at hu
    let D := jumpWeightDenom l u
    let B := jumpWeightSlope l u
    let C := (l-1)*(l-2)*(u^(l-3)+(1-u)^(l-3))
    have hD : 0<D := jumpWeightDenom_pos hu
    have hC : C<0 := mul_neg_of_neg_of_pos (mul_neg_of_pos_of_neg (by linarith) (by linarith))
      (add_pos (rpow_pos_of_pos hu.1 _) (rpow_pos_of_pos (sub_pos.mpr hu.2) _))
    have h := ((jumpWeightSlope_deriv (l:=l) hu).neg).div
      ((jumpWeightDenom_deriv (l:=l) hu).pow 2) (pow_ne_zero 2 hD.ne')
    change 0<deriv (jumpLogSlope l) u
    rw [show deriv (jumpLogSlope l) u =
      (-C*D^2-(-B)*(2*D*B))/(D^2)^2 from by
        change HasDerivAt (jumpLogSlope l) _ u at h
        rw [h.deriv]
        simp [D,B,C]]
    apply div_pos _ (by positivity)
    have hpos : 0< -C*D^2 := mul_pos (neg_pos.mpr hC) (by positivity)
    have hnon : 0≤2*D*B^2 := by positivity
    nlinarith only [hpos,hnon]

theorem clampedCDF_interior {l z : ℝ} (hl : 0<l) (hz : z∈Ioo (-1/l) (1/l)) :
    clampedCDF hl z∈Ioo (0:ℝ) 1 := by
  let u := clampedCDF hl z
  have hu := clampedCDF_mem hl z
  have he := clampedCDF_tight hl (Ioo_subset_Icc_self hz)
  change quantile l (clampedCDF hl z)=z at he
  constructor
  · apply lt_of_le_of_ne hu.1
    intro h
    rw [← h,quantile_zero hl] at he
    exact hz.1.ne he
  · apply lt_of_le_of_ne hu.2
    intro h
    rw [h,quantile_one hl] at he
    exact hz.2.ne he.symm

theorem clampedCDF_strictMono_interior {l : ℝ} (hl : 0<l) :
    StrictMonoOn (clampedCDF hl) (Ioo (-1/l) (1/l)) := by
  intro x hx y hy hxy
  have hX := clampedCDF_tight hl (Ioo_subset_Icc_self hx)
  have hY := clampedCDF_tight hl (Ioo_subset_Icc_self hy)
  by_contra! h
  have hle := (quantile_strictMonoOn hl).monotoneOn (clampedCDF_mem hl y) (clampedCDF_mem hl x) h
  rw [hY,hX] at hle
  exact hxy.not_ge hle

theorem jump_log_deriv {l z : ℝ} (hl : 1<l) (hz : z∈Ioo (-1/l) (1/l)) :
    HasDerivAt (fun z ↦ Real.log (weight l (clampedCDF (by linarith : 0<l) z)))
      (jumpLogSlope l (clampedCDF (by linarith : 0<l) z)) z := by
  let hL : 0<l := by linarith
  let u := clampedCDF hL z
  have hu : u∈Ioo (0:ℝ) 1 := clampedCDF_interior hL hz
  have hD := jumpWeightDenom_pos (l:=l) hu
  have he : weight l = fun t ↦ (jumpWeightDenom l t)⁻¹ := by
    funext t; simp [weight,not_lt.mpr hl.le,hl.ne',jumpWeightDenom,one_div]
  have hd := ((jumpWeightDenom_deriv (l:=l) hu).inv hD.ne').comp z (clampedCDF_deriv hl hz)
  rw [he] at hd
  have hpos : 0<(jumpWeightDenom l u)⁻¹ := inv_pos.mpr hD
  have h := hd.log hpos.ne'
  rw [he]
  convert h using 1
  · rfl
  · unfold jumpLogSlope
    dsimp [u]
    field_simp [hD.ne']

/-- The standardized held-shape log-density is strictly convex across
the complete closed support in the U-shaped range. -/
theorem jump_log_strictConvex {l : ℝ} (hl : 1<l) (h2 : l<2) :
    StrictConvexOn ℝ (Icc (-1/l) (1/l))
      (fun z ↦ Real.log (weight l (clampedCDF (by linarith : 0<l) z))) := by
  let hL : 0<l := by linarith
  apply StrictMonoOn.strictConvexOn_of_deriv (convex_Icc _ _)
  · apply ContinuousOn.log
    · exact (weight_continuousOn l).comp (clampedCDF_continuous hL).continuousOn
        (fun z _ ↦ clampedCDF_mem hL z)
    · intro z _
      exact ((weight_pos (clampedCDF_mem hL z)).mpr (Or.inl (not_lt.mpr hl.le))).ne'
  · rw [interior_Icc]
    intro x hx y hy hxy
    rw [(jump_log_deriv hl hx).deriv,(jump_log_deriv hl hy).deriv]
    exact jumpLogSlope_strictMono hl h2 (clampedCDF_interior hL hx)
      (clampedCDF_interior hL hy) (clampedCDF_strictMono_interior hL hx hy hxy)


open Threshold
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- At every non-empty sample in the U-shaped range, fixing scale and
shape forces an exact global location optimizer onto one of the two
feasible interval endpoints. A strict interior optimum is impossible. -/
theorem heldScale_ushaped_endpoint_selection {m s l : ℝ} (hs : 0<s) (hl : 1<l) (h2 : l<2)
    (sample : IIDSample P (boundedQuantileLaw m s l)) {n : ℕ} (hn : 0<n)
    (ω : Ω) (v : ℝ) (p : Fin n→ℝ)
    (hp : (v,p)∈heldScaleGraph (fun i ↦ sample.obs i ω) l s)
    (hm : ∀ t (q : Fin n→ℝ), (t,q)∈heldScaleGraph (fun i ↦ sample.obs i ω) l s →
      graphLikelihood l s (t,q)≤graphLikelihood l s (v,p)) :
    v=sampleMax sample n ω-s/l ∨ v=sampleMin sample n ω+s/l := by
  let hL : 0<l := by linarith
  let A := sampleMax sample n ω-s/l
  let B := sampleMin sample n ω+s/l
  let x : Fin n→ℝ := fun i ↦ sample.obs i ω
  have hfeas := held_scale_location_feasible_iff hs hL sample hn ω v
  have hv : v∈Icc A B := hfeas.mp ⟨p,hp⟩
  by_contra! hbad
  have hAv : A<v := lt_of_le_of_ne hv.1 hbad.1.symm
  have hvB : v<B := lt_of_le_of_ne hv.2 hbad.2
  have hAB : A<B := hAv.trans hvB
  obtain ⟨qA,hqA⟩ := (held_scale_location_feasible_iff hs hL sample hn ω A).mpr ⟨le_rfl,hAB.le⟩
  obtain ⟨qB,hqB⟩ := (held_scale_location_feasible_iff hs hL sample hn ω B).mpr ⟨hAB.le,le_rfl⟩
  let t := (B-v)/(B-A)
  let u := (v-A)/(B-A)
  have ht : 0<t := div_pos (sub_pos.mpr hvB) (sub_pos.mpr hAB)
  have hu : 0<u := div_pos (sub_pos.mpr hAv) (sub_pos.mpr hAB)
  have htu : t+u=1 := by dsimp [t,u]; field_simp; ring
  have hvtu : t*A+u*B=v := by dsimp [t,u]; field_simp; ring
  let F (z : ℝ) := Real.log (weight l (clampedCDF hL z))
  have hconv : StrictConvexOn ℝ (Icc (-1/l) (1/l)) F := jump_log_strictConvex hl h2
  have hz (a : ℝ) (q : Fin n→ℝ) (hq : (a,q)∈heldScaleGraph x l s) (i : Fin n) :
      (x i-a)/s∈Icc (-1/l) (1/l) := by
    have h := graph_bounds hL hs x hq i
    constructor
    · apply (le_div_iff₀ hs).mpr
      have he : -1/l*s= -(s/l) := by ring
      rw [he]
      linarith only [h.1]
    · apply (div_le_iff₀ hs).mpr
      rw [show 1/l*s=s/l by ring]
      linarith only [h.2]
  have hterm (i : Fin n) :
      clampLog hL (x i) (v,s) <
        t*clampLog hL (x i) (A,s)+u*clampLog hL (x i) (B,s) := by
    have hne : (x i-A)/s≠(x i-B)/s := by
      intro h
      have h' := (div_left_inj' hs.ne').mp h
      linarith only [h',hAB]
    have h := hconv.2 (hz A qA hqA i) (hz B qB hqB i) hne ht hu htu
    simp only [smul_eq_mul] at h
    have he : t*((x i-A)/s)+u*((x i-B)/s)=(x i-v)/s := by
      apply (eq_div_iff hs.ne').mpr
      field_simp
      linear_combination (x i)*(htu)+(-1)*hvtu
    rw [he] at h
    have hlog (a : ℝ) : clampLog hL (x i) (a,s)=F ((x i-a)/s)-Real.log s := by
      unfold clampLog clampedDensity F
      rw [Real.log_div ((weight_pos (clampedCDF_mem hL _)).mpr (Or.inl (not_lt.mpr hl.le))).ne' hs.ne']
    rw [hlog,hlog,hlog]
    nlinarith only [h,congrArg (fun r : ℝ ↦ r*Real.log s) htu]
  have hsum := Finset.sum_lt_sum (s:=Finset.univ)
    (fun i _ ↦ (hterm i).le) ⟨⟨0,hn⟩,Finset.mem_univ _,hterm _⟩
  rw [Finset.sum_add_distrib,← Finset.mul_sum,← Finset.mul_sum] at hsum
  have hA := hm A qA hqA
  have hB := hm B qB hqB
  have hpos (a : ℝ) (q : Fin n→ℝ) (hq : (a,q)∈heldScaleGraph x l s) :
      0<graphLikelihood l s (a,q) := by
    unfold graphLikelihood
    exact Finset.prod_pos fun i _ ↦ div_pos ((weight_pos (hq i).1).mpr (Or.inl (not_lt.mpr hl.le))) hs
  have hA' := Real.log_le_log (hpos A qA hqA) hA
  have hB' := Real.log_le_log (hpos B qB hqB) hB
  rw [clampLog_graph hl x hs qA hqA,clampLog_graph hl x hs p hp] at hA'
  rw [clampLog_graph hl x hs qB hqB,clampLog_graph hl x hs p hp] at hB'
  have hA'' := mul_le_mul_of_nonneg_left hA' ht.le
  have hB'' := mul_le_mul_of_nonneg_left hB' hu.le
  have hval := congrArg (fun r : ℝ ↦ r*∑ i,clampLog hL (x i) (v,s)) htu
  nlinarith only [hsum,hA'',hB'',hval]

end Asymptotics.TukeyLambdaRegular
end
