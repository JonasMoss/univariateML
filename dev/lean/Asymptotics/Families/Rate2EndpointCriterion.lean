module
public import Asymptotics.Families.Rate2PhysicalTail
public import Asymptotics.Families.Twopiece3SgedUniformChart
public import Asymptotics.Families.Twopiece4GedProfilePath
import Asymptotics.Special.Binet
import Mathlib.Topology.UniformSpace.LocallyUniformConvergence
import all Asymptotics.Families.Twopiece3SgedUniformChart
import all UnivariateML.Family.TwoPieceGED
import all UnivariateML.Family.TwoPiece2SGED

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology
namespace Asymptotics.Rate2EndpointCriterion
open Twopiece3SgedUniformChart Twopiece4GedProfilePath

noncomputable def totalWidth (n : ℕ) (dL dR : ℝ) := 1+(dL+dR)/n
noncomputable def join (n : ℕ) (dL dR w : ℝ) := -dL/n+w*totalWidth n dL dR

noncomputable def edgePower (n : ℕ) (a d t y : ℝ) :=
  (max (1-(y+d)/((n:ℝ)*a)) 0)^((n:ℝ)/t)

/-- Exact endpoint chart: unlike a frozen join split, the two
positive parts automatically account for central observations. -/
theorem likelihood_exact {n : ℕ} (hn : 0<n) (x : Fin n→ℝ) {dL dR w t : ℝ}
    (hw : w∈Ioo (0:ℝ) 1) (ht : 0<t)
    (hW : 0<totalWidth n dL dR) :
    UnivariateML.TwoPiece2SGED.freeShapeLogLik x w ((n:ℝ)/t)
      (join n dL dR w) (totalWidth n dL dR)=
    -(n:ℝ)*log (totalWidth n dL dR)+gammaTerm n t-
      ∑ i, (edgePower n (w*totalWidth n dL dR) dL t ((n:ℝ)*x i)+
        edgePower n ((1-w)*totalWidth n dL dR) dR t ((n:ℝ)*(1-x i))) := by
  let W := totalWidth n dL dR
  let c := join n dL dR w
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have hv : 0<(n:ℝ)/t := div_pos hn' ht
  have hW' : W≠0 := hW.ne'
  have hwp : 0<w*W := mul_pos hw.1 hW
  have hwr : 0<(1-w)*W := mul_pos (sub_pos.mpr hw.2) hW
  rw [as_ged_eq (x:=x) (c:=join n dL dR w) hv hw hW]
  unfold UnivariateML.TwoPieceGED.kernelLogLik
  have hγ : 0<Gamma (1+1/((n:ℝ)/t)) := Gamma_pos_of_pos (by positivity)
  rw [log_mul (by positivity : 2*W≠0) hγ.ne',log_mul (by norm_num : (2:ℝ)≠0) hW.ne']
  have ht' : 1/((n:ℝ)/t)=t/n := by field_simp [hn'.ne',ht.ne']
  rw [ht']
  have hrow (i : Fin n) :
      (|distance w (x i-c)-0|/W)^((n:ℝ)/t)=
      edgePower n (w*W) dL t ((n:ℝ)*x i)+
      edgePower n ((1-w)*W) dR t ((n:ℝ)*(1-x i)) := by
    have hD : 0≤distance w (x i-c) := by
      unfold distance
      exact add_nonneg (div_nonneg (le_max_right _ _) hw.1.le)
        (div_nonneg (le_max_right _ _) (sub_nonneg.mpr hw.2.le))
    rw [sub_zero,abs_of_nonneg hD]
    unfold distance
    rw [Rate2PhysicalTail.split_power hw hW hv]
    unfold edgePower
    congr 1
    · congr 1
      rw [←max_div_div_right hwp.le,zero_div]
      congr 1
      change -(x i-(-dL/n+w*W))/(w*W)=1-((n:ℝ)*x i+dL)/((n:ℝ)*(w*W))
      field_simp [hn'.ne',hw.1.ne',hW']
      <;> ring
    · congr 1
      rw [←max_div_div_right hwr.le,zero_div]
      congr 1
      change (x i-(-dL/n+w*W))/((1-w)*W)=1-((n:ℝ)*(1-x i)+dR)/((n:ℝ)*((1-w)*W))
      have hWW : (n:ℝ)*W=n+dL+dR := by dsimp [W,totalWidth]; field_simp [hn'.ne']; ring
      field_simp [hn'.ne',hW',(sub_pos.mpr hw.2).ne']
      nlinarith only [hWW]
  simp_rw [show join n dL dR w=c by rfl,show totalWidth n dL dR=W by rfl,hrow]
  unfold gammaTerm
  ring

/-- Local power asymptotics along an arbitrary filter, with both
effective width and reciprocal shape converging to positive limits.
The product-filter use below is stronger than pointwise convergence. -/
theorem power_filter {I : Type*} {l : Filter I}
    {N u w t : I→ℝ} {U W T : ℝ}
    (hN : Tendsto N l atTop) (hu : Tendsto u l (𝓝 U))
    (hw : Tendsto w l (𝓝 W)) (ht : Tendsto t l (𝓝 T))
    (hW : 0<W) (hT : 0<T) :
    Tendsto (fun i ↦ (max (1-u i/(N i*w i)) 0)^(N i/t i))
      l (𝓝 (exp (-U/(W*T)))) := by
  let r (i : I) := -u i/(N i*w i)
  have hr : Tendsto r l (𝓝 0) := by
    have h := ((hu.neg.div hw hW.ne').mul hN.inv_tendsto_atTop)
    simpa [r,div_eq_mul_inv,mul_assoc,mul_left_comm,mul_comm] using h
  have hQ : Tendsto (fun i ↦ Binet.logQuot (r i)) l (𝓝 1) := by
    have h := (Binet.logQuot_analytic (by norm_num : (-1:ℝ)<0)).continuousAt.tendsto.comp hr
    simpa [Binet.logQuot_zero,Function.comp_def] using h
  have hratio := hu.neg.div (hw.mul ht) (mul_ne_zero hW.ne' hT.ne')
  have H := Real.continuous_exp.continuousAt.tendsto.comp (hratio.mul hQ)
  simp only [mul_one,Function.comp_def] at H
  apply H.congr'
  filter_upwards [hN.eventually (eventually_gt_atTop 0),hw.eventually (Ioi_mem_nhds hW),
    ht.eventually (Ioi_mem_nhds hT),hr.eventually (Ioi_mem_nhds (show (-1:ℝ)<0 by norm_num))] with i hNi hwi hti hri
  have hN' : 0<N i := hNi
  have hw' : 0<w i := hwi
  have ht' : 0<t i := hti
  have hr' : 0<1+r i := by linarith only [show -1<r i from hri]
  have he : log (1+r i)=r i*Binet.logQuot (r i) := by
    by_cases hz : r i=0
    · simp [hz]
    · rw [Binet.logQuot_formula hz]
      field_simp [hz]
  have hbase : 1-u i/(N i*w i)=1+r i := by simp [r,neg_div,sub_eq_add_neg]
  rw [hbase,max_eq_left hr'.le,rpow_def_of_pos hr',he]
  congr 1
  dsimp [r]
  field_simp [hN'.ne',hw'.ne',ht'.ne']

/-- Uniform convergence of individual physical marks over every compact
window of mark values, width fractions and strictly positive shape
temperatures. This supplies the marked-cell approximation for both
edges, not only pointwise convergence at a fixed local parameter. -/
theorem power_uniform {K : Set (ℝ×ℝ×ℝ)} (hK : IsCompact K)
    (hpos : ∀ q∈K,0<q.2.1 ∧ 0<q.2.2) :
    TendstoUniformlyOn
      (fun (n : ℕ) q ↦ (max (1-q.1/((n:ℝ)*q.2.1)) 0)^((n:ℝ)/q.2.2))
      (fun q ↦ exp (-q.1/(q.2.1*q.2.2))) atTop K := by
  apply (tendstoLocallyUniformlyOn_iff_tendstoUniformlyOn_of_compact hK).1
  rw [tendstoLocallyUniformlyOn_iff_forall_tendsto]
  intro q hq
  let l := (atTop : Filter ℕ) ×ˢ 𝓝[K] q
  have hs : Tendsto (Prod.snd : ℕ×(ℝ×ℝ×ℝ)→ℝ×ℝ×ℝ) l (𝓝 q) :=
    tendsto_snd.mono_right nhdsWithin_le_nhds
  have hN : Tendsto (fun z : ℕ×(ℝ×ℝ×ℝ) ↦ (z.1:ℝ)) l atTop :=
    tendsto_natCast_atTop_atTop.comp tendsto_fst
  have hu : Tendsto (fun z : ℕ×(ℝ×ℝ×ℝ) ↦ z.2.1) l (𝓝 q.1) :=
    continuous_fst.continuousAt.tendsto.comp hs
  have hw : Tendsto (fun z : ℕ×(ℝ×ℝ×ℝ) ↦ z.2.2.1) l (𝓝 q.2.1) :=
    (continuous_fst.comp continuous_snd).continuousAt.tendsto.comp hs
  have ht : Tendsto (fun z : ℕ×(ℝ×ℝ×ℝ) ↦ z.2.2.2) l (𝓝 q.2.2) :=
    (continuous_snd.comp continuous_snd).continuousAt.tendsto.comp hs
  have H := power_filter hN hu hw ht (hpos q hq).1 (hpos q hq).2
  have H' := Real.continuous_exp.continuousAt.tendsto.comp
    (hu.neg.div (hw.mul ht) (mul_ne_zero (hpos q hq).1.ne' (hpos q hq).2.ne'))
  exact (H'.prodMk_nhds H).mono_right (by
    exact nhds_le_uniformity (exp (-q.1/(q.2.1*q.2.2))))

/-- A competitive positive-temperature fit is separated from the
hard uniform component: its local reciprocal shape is at least one.
This is the actual existence cutoff, not an arbitrary deletion of a
neighborhood of zero. -/
theorem finite_temperature_gap {n : ℕ} (hn : 0<n) {v : ℝ}
    (hv : 0<v) (hcut : v≤UnivariateML.TwoPieceGED.uniformCutoff n) :
    1≤(n:ℝ)/v := by
  have hn' : 1≤(n:ℝ) := by exact_mod_cast hn
  have hγ : exp (eulerMascheroniConstant-1)≤1 :=
    exp_le_one_iff.mpr (by linarith [eulerMascheroniConstant_lt_two_thirds])
  have hcut' : UnivariateML.TwoPieceGED.uniformCutoff n≤n := by
    unfold UnivariateML.TwoPieceGED.uniformCutoff
    exact max_le hn' (by simpa using mul_le_mul_of_nonneg_left hγ (Nat.cast_nonneg n))
  exact (le_div_iff₀ hv).2 (by simpa using hcut.trans hcut')

/-- At any competitive finite SGED fit, the hard range comparison
forces the isolated positive-temperature stratum, regardless of
whether the width ratio is fixed or estimated. -/
theorem competitive_temperature_gap {n : ℕ} (hn : 0<n) (x : Fin n→ℝ) (l r : Fin n)
    {w c W v : ℝ} (hw : w∈Ioo (0:ℝ) 1) (hW : 0<W) (hv : 0<v)
    (hr : 0<x r-x l)
    (hcomp : -(n:ℝ)*log (x r-x l)≤UnivariateML.TwoPiece2SGED.freeShapeLogLik x w v c W) :
    1≤(n:ℝ)/v :=
  finite_temperature_gap hn hv (free_join_shape_cutoff hn x l r hw hW hv hr hcomp)

/-- The hard maximizer has exactly the sample endpoints, with no
assumption about the unidentifiable skew coordinate. -/
theorem hard_endpoints {n : ℕ} (hn : 0<n) (x : Fin n→ℝ) (l r : Fin n)
    {L U : ℝ} (hr : 0<x r-x l) (hLU : L<U)
    (hfeas : ∀ i,L≤x i ∧ x i≤U)
    (hcomp : -(n:ℝ)*log (x r-x l)≤ -(n:ℝ)*log (U-L)) :
    L=x l ∧ U=x r := by
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have hwidth : U-L≤x r-x l := by
    by_contra! h
    have hlog := log_lt_log hr h
    have hmul := mul_lt_mul_of_pos_left hlog hn'
    linarith
  have hL := (hfeas l).1
  have hU := (hfeas r).2
  constructor <;> linarith

#print axioms competitive_temperature_gap
#print axioms hard_endpoints
#print axioms finite_temperature_gap
#print axioms power_uniform
#print axioms likelihood_exact
end Asymptotics.Rate2EndpointCriterion
