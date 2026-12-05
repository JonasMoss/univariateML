module

public import Asymptotics.Families.Disc2NegHyperFit
import all Asymptotics.Families.Disc2NegHyperFit
import all Asymptotics.Families.Disc2NegHyperShift
import all Asymptotics.Families.Disc2NegHyperMoments
import all Asymptotics.Families.NegHypergeometricCells2
import all Asymptotics.Families.NbinomRegular
import all Asymptotics.Families.GrowingSizeCone
import Mathlib.Tactic

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal NNReal
namespace Asymptotics.Disc2NegHyperFree
open Disc2NegHyperFit
open Disc2NegHyperMoments (par)
open Disc2NegHyperShift (completed complete_zero complete_leak complete_dominates cells_sum)

noncomputable def shifted (r : ℕ) (Q : ProbabilityMeasure ℕ) : ProbabilityMeasure ℕ :=
  ProbabilityMeasure.map Q (fun y : ℕ ↦ r+y)

theorem shifted_mass (r : ℕ) (Q : ProbabilityMeasure ℕ) (t : ℕ) :
    (shifted r Q:Measure ℕ).real {t}=if r≤t then (Q:Measure ℕ).real {t-r} else 0 := by
  change ((Q:Measure ℕ).map (fun y : ℕ ↦ r+y)).real {t}=_
  rw [map_measureReal_apply (by fun_prop) (measurableSet_singleton _)]
  split_ifs with ht
  · rw [show (fun y : ℕ ↦ r+y) ⁻¹' {t}={t-r} by ext y; simp; omega]
  · rw [show (fun y : ℕ ↦ r+y) ⁻¹' {t}=∅ by ext y; simp; omega,measureReal_empty]

theorem shifted_at (r : ℕ) (Q : ProbabilityMeasure ℕ) (y : ℕ) :
    (shifted r Q:Measure ℕ).real {r+y}=(Q:Measure ℕ).real {y} := by
  rw [shifted_mass,if_pos (by omega),Nat.add_sub_cancel_left]

/-- Wrong lower stopping counts leak at a uniformly controlled ratio,
including the NB closure competitors. -/
theorem lower_leakage {r R : ℕ} (hr : 0<r) (hR : r<R)
    {z : ℝ×ℝ} {Q : ProbabilityMeasure ℕ} (h : Represents r z Q) :
    (shifted r Q:Measure ℕ).real {R}≤(R:ℝ)*(shifted r Q:Measure ℕ).real {R-1} := by
  rcases h with ⟨a,ha,rfl,hQ⟩|⟨m,n,hr',hm,rfl,rfl⟩
  · let y := R-1-r
    have hy : R-r=y+1 := by unfold y; omega
    have hy' : r+y+1=R := by unfold y; omega
    rw [shifted_mass,shifted_mass,if_pos hR.le,if_pos (by omega : r≤R-1),hy]
    rw [show (Q:Measure ℕ)=NbinomRegular.law (par r a) from hQ]
    have hpar := Disc2NegHyperMoments.par_mem (show (0:ℝ)<r by exact_mod_cast hr) ha
    simp_rw [NbinomRegular.singleton hpar]
    change Disc2NegHyperMoments.mass r a (y+1)≤(R:ℝ)*Disc2NegHyperMoments.mass r a y
    have hratio : Disc2NegHyperMoments.mass r a (y+1)*((y:ℝ)+1)=
        ((r:ℝ)+y)*(1-a)*Disc2NegHyperMoments.mass r a y := by
      rw [Disc2NegHyperMoments.mass_formula (show (0:ℝ)<r by exact_mod_cast hr) ha,
        Disc2NegHyperMoments.mass_formula (show (0:ℝ)<r by exact_mod_cast hr) ha]
      unfold Disc2NegHyperMoments.rising
      rw [Finset.prod_range_succ,pow_succ,Nat.factorial_succ,Nat.cast_mul,Nat.cast_succ]
      field_simp
    have hmass : 0≤Disc2NegHyperMoments.mass r a y := (NbinomRegular.mass_pos _ _).le
    have hk : (r:ℝ)+y≤R := by exact_mod_cast (show r+y≤R by omega)
    have h1 : ((r:ℝ)+y)*(1-a)≤R*((y:ℝ)+1) := by
      calc
        _ ≤ (r:ℝ)+y := by nlinarith [mul_nonneg ha.1.le (show 0≤(r:ℝ)+y by positivity)]
        _ ≤ R := hk
        _ ≤ _ := by nlinarith [mul_nonneg (Nat.cast_nonneg (α:=ℝ) R) (Nat.cast_nonneg (α:=ℝ) y)]
    have H := mul_le_mul_of_nonneg_right h1 hmass
    apply (le_of_mul_le_mul_right (a:=((y:ℝ)+1)) _ (by positivity))
    rw [hratio]
    nlinarith
  · exact Disc2NegHyperShift.lower_shift_leakage hr hm hR

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Uniform exclusion over both the finite population model and the
entire shifted NB closure, not just over any finite list of counts. -/
theorem wrong_stopping_excluded {R : ℕ} (hR : 0<R) {p : ℝ} (hp : p∈Ioo 0 1)
    (s : IIDSample P (NbinomRegular.law (par R p))) :
    ∃ E : ℕ→Set Ω, Tendsto (fun n ↦ P (E n)ᶜ) atTop (𝓝 0) ∧
      ∀ l ω, ω∈E l → ∀ r z Q, 0<r → Represents r z Q → r≠R →
      (∏ i∈Finset.range l,(shifted r Q:Measure ℕ).real {R+s.obs i ω}) <
      ∏ i∈Finset.range l,(NbinomRegular.law (par R p)).real {s.obs i ω} := by
  let ν := NbinomRegular.law (par R p)
  let w (k : ℕ) := ν.real {k}
  have hpos (k : ℕ) : 0<w k := truth_mass_pos hR hp k
  have hpar := Disc2NegHyperMoments.par_mem (show (0:ℝ)<R by exact_mod_cast hR) hp
  have hi : Integrable (fun k ↦ log (w k)) ν := by
    unfold w ν
    simp_rw [NbinomRegular.singleton hpar,NbinomRegular.mass,Real.log_exp]
    exact NbinomRegular.integrable_logDensity hpar
  have hw : w∈DiscreteGrowingSizeFace.positiveMassDomain := ⟨hpos,cells_sum ν⟩
  let ε := w 0/(4*(R:ℝ))
  have hε : 0<ε := by
    have hr : 0<(R:ℝ) := by exact_mod_cast hR
    exact div_pos (hpos 0) (by positivity)
  have hεeq : ε*(4*(R:ℝ))=w 0 := by unfold ε; field_simp
  have ht : Tendsto w atTop (𝓝 0) := hw.2.summable.tendsto_atTop_zero
  obtain ⟨j,hj,hj'⟩ := ((eventually_gt_atTop (0:ℕ)).and (ht.eventually (Iio_mem_nhds hε))).exists
  obtain ⟨E0,hE0,h0⟩ := DiscreteGrowingSizeFace.separated_product_excluded hw (fun _ ↦ rfl) hi s 0
    (show 0<w 0/2 from half_pos (hpos 0))
  obtain ⟨E1,hE1,h1⟩ := DiscreteGrowingSizeFace.separated_product_excluded hw (fun _ ↦ rfl) hi s j hε
  refine ⟨fun l ↦ E0 l∩E1 l,?_,?_⟩
  · apply tendsto_of_tendsto_of_tendsto_of_le_of_le'
      (show Tendsto (fun _ : ℕ ↦ (0:ℝ≥0∞)) atTop (𝓝 0) from tendsto_const_nhds)
      (by simpa only [add_zero] using hE0.add hE1) (Eventually.of_forall fun _ ↦ bot_le)
    exact Eventually.of_forall fun l ↦ by rw [compl_inter]; exact measure_union_le _ _
  intro l ω hgood r z Q hr hrep hne
  let q := shifted r Q
  let q' := completed R j q
  let v (k : ℕ) := (q':Measure ℕ).real {k}
  have hv : ∀ k,0≤v k := fun _ ↦ measureReal_nonneg
  have hs : HasSum v 1 := cells_sum (q':Measure ℕ)
  have hc : v 0=(q:Measure ℕ).real {R} := complete_zero R j hj q
  have hdom : (∏ i∈Finset.range l,(q:Measure ℕ).real {R+s.obs i ω})≤
      ∏ i∈Finset.range l,v (s.obs i ω) :=
    Finset.prod_le_prod₀ (fun _ _ ↦ measureReal_nonneg) (fun _ _ ↦ complete_dominates R j _ q)
  apply hdom.trans_lt
  by_cases hbad : w 0/2≤|v 0-w 0|
  · exact h0 l ω hgood.1 v hv hs hbad
  · have hpv : w 0/2<v 0 := by linarith [(abs_lt.mp (lt_of_not_ge hbad)).1]
    rcases lt_or_gt_of_ne hne with hlt|hgt
    · have hl : v 0≤(R:ℝ)*v j := by
        rw [hc]
        exact (lower_leakage hr hlt hrep).trans
          (mul_le_mul_of_nonneg_left (complete_leak R j hR q) (by positivity))
      have hh : ε≤|v j-w j| := by
        have H : 0<(R:ℝ) := by exact_mod_cast hR
        have hh' : 2*ε<v j := by
          by_contra! h
          have hh := mul_le_mul_of_nonneg_left h H.le
          nlinarith [hl,hpv,hεeq,hh]
        have hlt' : ε<v j-w j := by linarith
        exact hlt'.le.trans (le_abs_self _)
      exact h1 l ω hgood.2 v hv hs hh
    · have hz : v 0=0 := by rw [hc,show q=shifted r Q from rfl,shifted_mass,if_neg (by omega)]
      linarith [hpos 0]

def allModel : Set (ProbabilityMeasure ℕ) :=
  {Q | ∃ r z q,0<r ∧ Represents r z q ∧ Q=shifted r q}

theorem shifted_mem {r : ℕ} (hr : 0<r) {z : ℝ×ℝ} {Q : ProbabilityMeasure ℕ}
    (h : Represents r z Q) : shifted r Q∈allModel :=
  ⟨r,z,Q,hr,h,rfl⟩

theorem count_recovery {R : ℕ} (hR : 0<R) {p : ℝ} (hp : p∈Ioo 0 1)
    (s : IIDSample P (NbinomRegular.law (par R p)))
    (r : ℕ→Ω→ℕ) (z : ℕ→Ω→ℝ×ℝ) (fit : ℕ→Ω→ProbabilityMeasure ℕ)
    (hr : ∀ n w,0<r n w) (hz : ∀ n w,Represents (r n w) (z n w) (fit n w))
    (hfit : Tendsto (fun n ↦ P {w | ¬IsMaxOn
      (Lattice.massLikelihood (fun i : Fin n ↦ R+s.obs i w)) allModel (shifted (r n w) (fit n w))}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {w | r n w≠R}) atTop (𝓝 0) := by
  obtain ⟨E,hE,hwrong⟩ := wrong_stopping_excluded hR hp s
  let A (n : ℕ) := {w | ¬IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ R+s.obs i w))
      allModel (shifted (r n w) (fit n w))}
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa only [add_zero] using hE.add hfit) (Eventually.of_forall fun _ ↦ bot_le) ?_
  refine Eventually.of_forall fun n ↦ (measure_mono (t:=(E n)ᶜ∪A n) ?_).trans (measure_union_le _ _)
  intro w hw
  by_contra hnot
  simp only [mem_union,not_or,mem_compl_iff,not_not,A,mem_setOf_eq] at hnot
  have H := hwrong n w hnot.1 (r n w) (z n w) (fit n w) (hr n w) (hz n w) hw
  have ht : shifted R (truth R p hR hp)∈allModel :=
    shifted_mem hR (Or.inl ⟨p,hp,rfl,rfl⟩ : Represents R (p,0) (truth R p hR hp))
  have H' : (∏ i : Fin n,(shifted R (truth R p hR hp):Measure ℕ).real {R+s.obs i w})≤
      ∏ i : Fin n,(shifted (r n w) (fit n w):Measure ℕ).real {R+s.obs i w} := hnot.2 ht
  rw [Fin.prod_univ_eq_prod_range (fun i : ℕ ↦ (shifted R (truth R p hR hp):Measure ℕ).real {R+s.obs i w}),
    Fin.prod_univ_eq_prod_range (fun i : ℕ ↦ (shifted (r n w) (fit n w):Measure ℕ).real {R+s.obs i w})] at H'
  simp_rw [shifted_at] at H'
  exact (not_lt_of_ge H') H


noncomputable def trimmedFit {R : ℕ} (hR : 0<R) {p : ℝ} (hp : p∈Ioo 0 1)
    (r : ℕ→Ω→ℕ) (fit : ℕ→Ω→ProbabilityMeasure ℕ) (n : ℕ) (w : Ω) :=
  if r n w=R then fit n w else truth R p hR hp

noncomputable def trimmedChart (R : ℕ) (p : ℝ) (r : EstimatorSequence Ω ℕ)
    (z : EstimatorSequence Ω (ℝ×ℝ)) : EstimatorSequence Ω (ℝ×ℝ) :=
  ⟨fun n w ↦ if r.estimate n w=R then z.estimate n w else (p,0),
    fun n ↦ (z.measurable_estimate n).ite
      ((r.measurable_estimate n) (measurableSet_singleton R)) measurable_const⟩

theorem trimmed_rep {R : ℕ} (hR : 0<R) {p : ℝ} (hp : p∈Ioo 0 1)
    (r : EstimatorSequence Ω ℕ) (z : EstimatorSequence Ω (ℝ×ℝ))
    (fit : ℕ→Ω→ProbabilityMeasure ℕ)
    (hz : ∀ n w,Represents (r.estimate n w) (z.estimate n w) (fit n w))
    (n : ℕ) (w : Ω) :
    Represents R ((trimmedChart R p r z).estimate n w) (trimmedFit hR hp r.estimate fit n w) := by
  by_cases h : r.estimate n w=R
  · have H := hz n w
    rw [h] at H
    simpa [trimmedChart,trimmedFit,h] using H
  · simp only [trimmedChart,trimmedFit,if_neg h]
    exact Or.inl ⟨p,hp,rfl,rfl⟩

theorem trimmed_mle {R : ℕ} (hR : 0<R) {p : ℝ} (hp : p∈Ioo 0 1)
    (s : IIDSample P (NbinomRegular.law (par R p)))
    (r : ℕ→Ω→ℕ) (z : ℕ→Ω→ℝ×ℝ) (fit : ℕ→Ω→ProbabilityMeasure ℕ)
    (hr : ∀ n w,0<r n w) (hz : ∀ n w,Represents (r n w) (z n w) (fit n w))
    (hfit : Tendsto (fun n ↦ P {w | ¬IsMaxOn
      (Lattice.massLikelihood (fun i : Fin n ↦ R+s.obs i w)) allModel (shifted (r n w) (fit n w))}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {w | ¬IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w))
      (model R) (trimmedFit hR hp r fit n w)}) atTop (𝓝 0) := by
  have hrec := count_recovery hR hp s r z fit hr hz hfit
  let A (n : ℕ) := {w | r n w≠R}
  let B (n : ℕ) := {w | ¬IsMaxOn
      (Lattice.massLikelihood (fun i : Fin n ↦ R+s.obs i w)) allModel (shifted (r n w) (fit n w))}
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa only [add_zero] using hrec.add hfit) (Eventually.of_forall fun _ ↦ bot_le) ?_
  refine Eventually.of_forall fun n ↦ (measure_mono (t:=A n∪B n) ?_).trans (measure_union_le _ _)
  intro w hw
  by_contra hnot
  simp only [mem_union,not_or,A,B,mem_setOf_eq,not_not] at hnot
  apply hw
  intro q hq
  obtain ⟨a,ha⟩ := hq
  have H : (∏ i : Fin n,(shifted R q:Measure ℕ).real {R+s.obs i w})≤
      ∏ i : Fin n,(shifted (r n w) (fit n w):Measure ℕ).real {R+s.obs i w} :=
    hnot.2 (shifted_mem hR ha)
  rw [hnot.1] at H
  simp_rw [shifted_at] at H
  simpa [trimmedFit,hnot.1,Lattice.massLikelihood] using H

theorem trimming_error {R : ℕ} {p : ℝ}
    (r : EstimatorSequence Ω ℕ) (z : EstimatorSequence Ω (ℝ×ℝ))
    (hrec : Tendsto (fun n ↦ P {w | r.estimate n w≠R}) atTop (𝓝 0)) :
    TendstoInMeasure P (fun n w ↦ rootNError z.estimate (p,0) n w-
      rootNError (trimmedChart R p r z).estimate (p,0) n w) atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hrec
    (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
  intro w hw h
  simp [trimmedChart,rootNError,h] at hw
  linarith

theorem allfree_irrational_limit {R : ℕ} (hR : 0<R) {p : ℝ} (hp : p∈Ioo 0 1)
    (hirr : Irrational p) (s : IIDSample P (NbinomRegular.law (par R p)))
    (r : EstimatorSequence Ω ℕ) (z : EstimatorSequence Ω (ℝ×ℝ)) (fit : ℕ→Ω→ProbabilityMeasure ℕ)
    (hr : ∀ n w,0<r.estimate n w)
    (hz : ∀ n w,Represents (r.estimate n w) (z.estimate n w) (fit n w))
    (hfit : Tendsto (fun n ↦ P {w | ¬IsMaxOn
      (Lattice.massLikelihood (fun i : Fin n ↦ R+s.obs i w)) allModel
        (shifted (r.estimate n w) (fit n w))}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {w | r.estimate n w≠R}) atTop (𝓝 0) ∧
    TendstoInDistribution (rootNError z.estimate (p,0)) atTop
      (fun g : ℝ×ℝ ↦ unshear p (g.1,max 0 g.2)) (fun _ ↦ P) (gaussian R p) := by
  have hrec := count_recovery hR hp s r.estimate z.estimate fit hr hz hfit
  refine ⟨hrec,?_⟩
  have H := irrational_mle_limit hR hp hirr s (trimmedFit hR hp r.estimate fit)
    (trimmedChart R p r z) (trimmed_rep hR hp r z fit hz)
    (trimmed_mle hR hp s r.estimate z.estimate fit hr hz hfit)
  apply limit_of_sub_tendstoInMeasure H
  · intro n; unfold rootNError
    exact ((z.measurable_estimate n).sub_const _ |>.const_smul (sqrt (n:ℝ))).aemeasurable
  · exact trimming_error r z hrec

theorem allfree_rational_limit {R : ℕ} (hR : 0<R) {p : ℝ} (hp : p∈Ioo 0 1)
    (a q : ℕ) (ha : 0<a) (haq : a<q) (hc : Nat.Coprime a q) (hpq : p=(a:ℝ)/q)
    (s : IIDSample P (NbinomRegular.law (par R p)))
    (r : EstimatorSequence Ω ℕ) (z : EstimatorSequence Ω (ℝ×ℝ)) (fit : ℕ→Ω→ProbabilityMeasure ℕ)
    (hr : ∀ n w,0<r.estimate n w)
    (hz : ∀ n w,Represents (r.estimate n w) (z.estimate n w) (fit n w))
    (hfit : Tendsto (fun n ↦ P {w | ¬IsMaxOn
      (Lattice.massLikelihood (fun i : Fin n ↦ R+s.obs i w)) allModel
        (shifted (r.estimate n w) (fit n w))}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {w | r.estimate n w≠R}) atTop (𝓝 0) ∧
    ∃ b : (ℝ×ℝ)→(ℝ×ℝ),Measurable b ∧
      (∀ g,b g∈HyperRationalMesh.raySet q ∧
        ∀ h∈HyperRationalMesh.raySet q,chartLoss R p g (b g)≤chartLoss R p g h) ∧
      TendstoInDistribution (rootNError z.estimate (p,0)) atTop b (fun _ ↦ P) (gaussian R p) := by
  have hrec := count_recovery hR hp s r.estimate z.estimate fit hr hz hfit
  refine ⟨hrec,?_⟩
  obtain ⟨b,hb,hbm,H⟩ := rational_mle_limit hR hp a q ha haq hc hpq s
    (trimmedFit hR hp r.estimate fit) (trimmedChart R p r z)
    (trimmed_rep hR hp r z fit hz) (trimmed_mle hR hp s r.estimate z.estimate fit hr hz hfit)
  refine ⟨b,hb,hbm,?_⟩
  apply limit_of_sub_tendstoInMeasure H
  · intro n; unfold rootNError
    exact ((z.measurable_estimate n).sub_const _ |>.const_smul (sqrt (n:ℝ))).aemeasurable
  · exact trimming_error r z hrec

#print axioms count_recovery
#print axioms allfree_irrational_limit
#print axioms allfree_rational_limit
end Asymptotics.Disc2NegHyperFree
end
