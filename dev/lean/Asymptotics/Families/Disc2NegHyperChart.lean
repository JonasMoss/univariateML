module

public import Asymptotics.Families.HyperLargePopulationChart
public import Asymptotics.Families.PoissonCornerCellConsistency
public import Asymptotics.Families.NbinomRegular
import all Asymptotics.Families.HyperLargePopulationChart
import all Asymptotics.Families.PoissonCornerCellConsistency
import all Asymptotics.Families.GrowingSizeCone
import all Asymptotics.Families.NbinomRegular
import Mathlib.Tactic

set_option linter.style.header false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.Disc2NegHyperChart

noncomputable def inverseN (r : ℕ) (x y : ℝ) :=
    (y-x)/(y*((r:ℝ)+1)-x*r-1)

noncomputable def fraction (r : ℕ) (x y : ℝ) :=
    1-x+(r:ℝ)*x*inverseN r x y

noncomputable def recover (r : ℕ) (x y : ℝ) : ℝ×ℝ :=
    (fraction r x y,inverseN r x y)

theorem recover_face (r : ℕ) {p : ℝ} :
    recover r (1-p) (1-p)=(p,0) := by
  simp [recover,fraction,inverseN]

theorem recover_continuous (r : ℕ) {p : ℝ} (hp : 0<p) :
    ContinuousAt (fun z : ℝ×ℝ ↦ recover r z.1 z.2) (1-p,1-p) := by
  have hn : (1-p)*((r:ℝ)+1)-(1-p)*r-1≠0 := by
    have h : (1-p)*((r:ℝ)+1)-(1-p)*r-1= -p := by ring
    rw [h]; exact neg_ne_zero.mpr hp.ne'
  unfold recover fraction inverseN
  fun_prop (disch := exact hn)

/-- Exact inverse of the adjacent odds in inverse-total-population
coordinates. The second coordinate is p/m = 1/N. -/
theorem recover_actual {r m n : ℕ} (hr : 0<r) (hm : r<m) (hn : 2≤n) :
    let p := (m:ℝ)/(m+n)
    let t := (m:ℝ)⁻¹
    recover r (HyperLargePopulationChart.stoppedOdds r 0 p t)
      (HyperLargePopulationChart.stoppedOdds r 1 p t)=(p,((m:ℝ)+n)⁻¹) := by
  let p := (m:ℝ)/(m+n)
  let t := (m:ℝ)⁻¹
  let s := ((m:ℝ)+n)⁻¹
  have hm0 : 0<(m:ℝ) := by exact_mod_cast hr.trans hm
  have hn0 : (2:ℝ)≤n := by exact_mod_cast hn
  have hrm : (r:ℝ)≤m := by exact_mod_cast hm.le
  have hN : 0<(m:ℝ)+n := by positivity
  have hs : p*t=s := by unfold p t s; field_simp
  let x := HyperLargePopulationChart.stoppedOdds r 0 p t
  let y := HyperLargePopulationChart.stoppedOdds r 1 p t
  have hx : x=(1-p)/(1-(r:ℝ)*s) := by
    unfold x HyperLargePopulationChart.stoppedOdds
    norm_num
    rw [← hs]
    congr 1 <;> ring
  have hy : y=(1-p-s)/(1-((r:ℝ)+1)*s) := by
    unfold y HyperLargePopulationChart.stoppedOdds
    norm_num
    rw [← hs]
    congr 1 <;> ring
  have hX : 0<1-(r:ℝ)*s := by
    unfold s
    rw [← div_eq_mul_inv,sub_pos,div_lt_one hN]
    linarith
  have hY : 0<1-((r:ℝ)+1)*s := by
    unfold s
    rw [← div_eq_mul_inv,sub_pos,div_lt_one hN]
    linarith
  have ex : x*(1-(r:ℝ)*s)=1-p := (eq_div_iff hX.ne').mp hx
  have ey : y*(1-((r:ℝ)+1)*s)=1-p-s := (eq_div_iff hY.ne').mp hy
  have hs0 : 0<s := inv_pos.mpr hN
  have hp0 : 0<p := by unfold p; positivity
  have hyx : y-x=(y*((r:ℝ)+1)-x*r-1)*s := by linear_combination ey-ex
  have hden : y*((r:ℝ)+1)-x*r-1≠0 := by
    intro he
    have hy' : y=x := by rw [he,zero_mul] at hyx; linarith
    rw [hy'] at he
    have hx1 : x=1 := by linarith
    rw [hx1,one_mul] at ex
    have hpR : p=(r:ℝ)*s := by linarith
    have hmR : (m:ℝ)=r := by unfold p s at hpR; field_simp at hpR; linarith
    -- If m=r, every stopped mass still has a finite nonzero
    -- ratio slope? Here the chart is unidentifiable because the
    -- terminal draw exhausts all successes. This is excluded below.
    have hmR' : (r:ℝ)<m := by exact_mod_cast hm
    linarith
  have hrec : inverseN r x y=s := (div_eq_iff hden).mpr (by rw [hyx]; ring)
  change recover r x y=(p,s)
  unfold recover fraction
  rw [hrec]
  exact Prod.ext (by linarith) rfl

noncomputable def oddsFromMass (r : ℕ) (q : ℝ×ℝ×ℝ) : ℝ×ℝ :=
  (q.2.1/((r:ℝ)*q.1),2*q.2.2/(((r:ℝ)+1)*q.2.1))

theorem actual_odds {r m n : ℕ} (hr : 0<r) (hm : r≤m) (hn : 2≤n) :
    let p := (m:ℝ)/(m+n)
    let t := (m:ℝ)⁻¹
    let M := UnivariateML.NegHypergeometric.mass r m n
    oddsFromMass r (M 0,M 1,M 2)=
      (HyperLargePopulationChart.stoppedOdds r 0 p t,HyperLargePopulationChart.stoppedOdds r 1 p t) := by
  let p := (m:ℝ)/(m+n)
  let t := (m:ℝ)⁻¹
  let M := UnivariateML.NegHypergeometric.mass r m n
  have h0 := HyperLargePopulationChart.stoppedOdds_actual hr hm (y:=0) (by omega : 0<n)
  have h1 := HyperLargePopulationChart.stoppedOdds_actual hr hm (y:=1) (by omega : 1<n)
  norm_num at h0 h1
  change M 1/M 0 = (r:ℝ)*HyperLargePopulationChart.stoppedOdds r 0 p t at h0
  change M 2/M 1 = ((r:ℝ)+1)/2*HyperLargePopulationChart.stoppedOdds r 1 p t at h1
  have hr' : 0<(r:ℝ) := by exact_mod_cast hr
  have hM0 : 0<M 0 := NegHypergeometricCells.mass_pos hr hm (by omega)
  have hM1 : 0<M 1 := NegHypergeometricCells.mass_pos hr hm (by omega)
  change oddsFromMass r (M 0,M 1,M 2)=_
  apply Prod.ext
  · change M 1/((r:ℝ)*M 0)=_
    apply (div_eq_iff (mul_ne_zero hr'.ne' hM0.ne')).mpr
    have h := (div_eq_iff hM0.ne').mp h0
    linear_combination h
  · change 2*M 2/(((r:ℝ)+1)*M 1)=_
    apply (div_eq_iff (mul_ne_zero (by positivity) hM1.ne')).mpr
    have h := (div_eq_iff hM1.ne').mp h1
    linear_combination 2*h

theorem actual_cell_recovery {r m n : ℕ} (hr : 0<r) (hm : r<m) (hn : 2≤n) :
    let M := UnivariateML.NegHypergeometric.mass r m n
    let z := oddsFromMass r (M 0,M 1,M 2)
    recover r z.1 z.2 = ((m:ℝ)/(m+n),((m:ℝ)+n)⁻¹) := by
  dsimp only
  rw [actual_odds hr hm.le hn]
  exact recover_actual hr hm hn

theorem mass_odds_face {r : ℕ} (hr : 0<r) {p : ℝ} (hp : p∈Ioo 0 1) :
    let z : NbinomRegular.Parameter := !₂[(r:ℝ),p]
    oddsFromMass r (NbinomRegular.mass z 0,NbinomRegular.mass z 1,NbinomRegular.mass z 2)=(1-p,1-p) := by
  let z : NbinomRegular.Parameter := !₂[(r:ℝ),p]
  have hz : z∈NbinomRegular.domain := ⟨by change (0:ℝ)<(r:ℝ); exact_mod_cast hr,hp⟩
  have h1 := NbinomRegular.mass_ratio_one hz
  have h2 := NbinomRegular.mass_ratio_two hz
  have hr' : 0<(r:ℝ) := by exact_mod_cast hr
  change oddsFromMass r (NbinomRegular.mass z 0,NbinomRegular.mass z 1,NbinomRegular.mass z 2)=(1-p,1-p)
  change NbinomRegular.mass z 1/NbinomRegular.mass z 0=(r:ℝ)*(1-p) at h1
  change 2*NbinomRegular.mass z 2/NbinomRegular.mass z 1=((r:ℝ)+1)*(1-p) at h2
  unfold oddsFromMass
  apply Prod.ext
  · change NbinomRegular.mass z 1/((r:ℝ)*NbinomRegular.mass z 0)=_
    have hh := (div_eq_iff (NbinomRegular.mass_pos z 0).ne').mp h1
    apply (div_eq_iff (mul_ne_zero hr'.ne' (NbinomRegular.mass_pos z 0).ne')).mpr
    linarith only [hh]
  · change 2*NbinomRegular.mass z 2/(((r:ℝ)+1)*NbinomRegular.mass z 1)=_
    have hh := (div_eq_iff (NbinomRegular.mass_pos z 1).ne').mp h2
    apply (div_eq_iff (mul_ne_zero (by positivity) (NbinomRegular.mass_pos z 1).ne')).mpr
    linarith only [hh]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Infinite-support normalized cell consistency; no tail differentiability
is needed for this confinement step. -/
theorem cell_consistent {ν : Measure ℕ} [IsProbabilityMeasure ν]
    (hp : ∀ k,0<ν.real {k}) (hi : Integrable (fun k ↦ log (ν.real {k})) ν)
    (s : IIDSample P ν) (fit : ℕ→Ω→ℕ→ℝ)
    (hnorm : ∀ n w,(∀ k,0≤fit n w k) ∧ HasSum (fit n w) 1)
    (hfit : Tendsto (fun n ↦ P {w | (∏ i∈Finset.range n,fit n w (s.obs i w)) <
      ∏ i∈Finset.range n,ν.real {s.obs i w}}) atTop (𝓝 0)) (k : ℕ) :
    Consistent P (fun n w ↦ fit n w k) (ν.real {k}) := by
  have hs : HasSum (fun k : ℕ ↦ ν.real {k}) 1 := by
    have h := DiscreteCommon.hasSum_integral_mass (fun k ↦ ν.real {k})
      (fun _ ↦ rfl) (integrable_const (μ:=ν) (1:ℝ))
    simpa using h
  rw [Consistent,tendstoInMeasure_iff_norm]
  intro ε hε
  obtain ⟨E,hE,hgood⟩ := DiscreteGrowingSizeFace.separated_product_excluded
    ⟨hp,hs⟩ (fun _ ↦ rfl) hi s k hε
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa only [add_zero] using hE.add hfit) (Eventually.of_forall fun _ ↦ bot_le) ?_
  refine Eventually.of_forall fun n ↦ (measure_mono (t:=(E n)ᶜ ∪
      {w | (∏ i∈Finset.range n,fit n w (s.obs i w)) < ∏ i∈Finset.range n,ν.real {s.obs i w}}) ?_).trans
      (measure_union_le _ _)
  intro w hw
  by_cases he : w∈E n
  · exact Or.inr (hgood n w he _ (hnorm n w).1 (hnorm n w).2 (by simpa [Real.norm_eq_abs] using hw))
  · exact Or.inl he

theorem recovered_chart_consistent {r : ℕ} (hr : 0<r) {p : ℝ} (hp : p∈Ioo 0 1)
    (s : IIDSample P (NbinomRegular.law !₂[(r:ℝ),p])) (fit : ℕ→Ω→ℕ→ℝ)
    (hnorm : ∀ n w,(∀ k,0≤fit n w k) ∧ HasSum (fit n w) 1)
    (hfit : Tendsto (fun n ↦ P {w | (∏ i∈Finset.range n,fit n w (s.obs i w)) <
      ∏ i∈Finset.range n,(NbinomRegular.law !₂[(r:ℝ),p]).real {s.obs i w}}) atTop (𝓝 0)) :
    Consistent P (fun n w ↦
      let z := oddsFromMass r (fit n w 0,fit n w 1,fit n w 2)
      recover r z.1 z.2) (p,0) := by
  let z : NbinomRegular.Parameter := !₂[(r:ℝ),p]
  have hz : z∈NbinomRegular.domain := ⟨by change (0:ℝ)<(r:ℝ); exact_mod_cast hr,hp⟩
  have hpos (k : ℕ) : 0<(NbinomRegular.law z).real {k} := by
    rw [NbinomRegular.singleton hz]; exact NbinomRegular.mass_pos _ _
  have hi : Integrable (fun k ↦ log ((NbinomRegular.law z).real {k})) (NbinomRegular.law z) := by
    simp_rw [NbinomRegular.singleton hz,NbinomRegular.mass,Real.log_exp]
    exact NbinomRegular.integrable_logDensity hz
  have hc (k : ℕ) := cell_consistent hpos hi s fit hnorm hfit k
  have hm (k : ℕ) : Consistent P (fun n w ↦ fit n w k) (NbinomRegular.mass z k) := by
    rw [← NbinomRegular.singleton hz]; exact hc k
  open PoissonCornerCellConsistency in
  have H := pair_consistent (hm 0) (pair_consistent (hm 1) (hm 2))
  have hcont : ContinuousAt (oddsFromMass r)
      (NbinomRegular.mass z 0,NbinomRegular.mass z 1,NbinomRegular.mass z 2) := by
    unfold oddsFromMass
    have hr' : 0<(r:ℝ) := by exact_mod_cast hr
    have h1 : ((r:ℝ)*NbinomRegular.mass z 0)≠0 := by positivity [NbinomRegular.mass_pos z 0]
    have h2 : (((r:ℝ)+1)*NbinomRegular.mass z 1)≠0 := by positivity [NbinomRegular.mass_pos z 1]
    fun_prop (disch := assumption)
  have ho := PoissonCornerCellConsistency.continuous_consistent hcont H
  have he := mass_odds_face hr hp
  change oddsFromMass r (NbinomRegular.mass z 0,NbinomRegular.mass z 1,NbinomRegular.mass z 2)=(1-p,1-p) at he
  rw [he] at ho
  have h := PoissonCornerCellConsistency.continuous_consistent (recover_continuous r hp.1) ho
  rwa [recover_face] at h

#print axioms actual_cell_recovery
#print axioms recover_actual
#print axioms recovered_chart_consistent

end Asymptotics.Disc2NegHyperChart
end
