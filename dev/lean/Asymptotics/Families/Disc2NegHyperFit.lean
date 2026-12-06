module

public import Asymptotics.Families.Disc2NegHyperRate
public import Asymptotics.Families.Disc2NegHyperShift
public import Asymptotics.Families.RateupHyperMLE
public import Asymptotics.Families.Disc2NegHyperMesh
import all Asymptotics.Families.RateupHyperLAN
import all Asymptotics.Families.RateupHyperMLE
import all Asymptotics.Families.Disc2NegHyperMesh
import all Asymptotics.Families.Disc2NegHyperRate
import all Asymptotics.Families.Disc2NegHyperChart
import all Asymptotics.Families.Disc2NegHyperMoments
import all Asymptotics.Families.Disc2NegHyperShift
import all Asymptotics.Families.NegHypergeometricCells2
import all Asymptotics.Families.HyperLargePopulationChart
import all Asymptotics.Families.Disc2NegHyperExpansion
import all Asymptotics.Families.RateupHyperFaceScore
import Mathlib.Tactic

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal NNReal
namespace Asymptotics.Disc2NegHyperFit
open Disc2NegHyperMoments (par)
open Disc2NegHyperChart
open NegHypergeometricCells (offsetLaw offsetLaw_mass)

def Represents (r : ℕ) (z : ℝ×ℝ) (Q : ProbabilityMeasure ℕ) : Prop :=
  (∃ a∈Ioo (0:ℝ) 1,z=(a,0) ∧ Q.val=NbinomRegular.law (par r a)) ∨
  (∃ m n : ℕ,∃ hr : 0<r,∃ hm : r≤m,
    z=((m:ℝ)/(m+n),((m:ℝ)+n)⁻¹) ∧ Q=offsetLaw r m n hr hm)

theorem finite_zero {r m n y : ℕ} (hy : n<y) :
    UnivariateML.NegHypergeometric.mass r m n y=0 := by
  simp [UnivariateML.NegHypergeometric.mass,UnivariateML.NegHypergeometric.reducedMass,
    Nat.descFactorial_eq_zero_iff_lt.mpr hy]

theorem recover_label {r : ℕ} (hr : 0<r) {z : ℝ×ℝ} {Q : ProbabilityMeasure ℕ}
    (h : Represents r z Q) (hc : 0<(Q:Measure ℕ).real {2})
    (ho : (oddsFromMass r ((Q:Measure ℕ).real {0},(Q:Measure ℕ).real {1},
      (Q:Measure ℕ).real {2})).1<1) :
    let q := oddsFromMass r ((Q:Measure ℕ).real {0},(Q:Measure ℕ).real {1},
      (Q:Measure ℕ).real {2})
    recover r q.1 q.2=z := by
  rcases h with ⟨a,ha,rfl,hQ⟩|⟨m,n,_,hm,rfl,rfl⟩
  · simp_rw [show (Q:Measure ℕ)=NbinomRegular.law (par r a) from hQ,
      NbinomRegular.singleton (Disc2NegHyperMoments.par_mem (show (0:ℝ)<r by exact_mod_cast hr) ha)]
    rw [show oddsFromMass r (NbinomRegular.mass (par r a) 0,
      NbinomRegular.mass (par r a) 1,NbinomRegular.mass (par r a) 2)=(1-a,1-a) from mass_odds_face hr ha]
    exact recover_face r
  · simp_rw [offsetLaw_mass] at hc ho ⊢
    have hn : 2≤n := by
      by_contra! H
      rw [finite_zero H] at hc
      exact (lt_irrefl _ hc)
    have hm' : r<m := by
      by_contra! H
      have he : m=r := le_antisymm H hm
      subst m
      rw [show oddsFromMass r (UnivariateML.NegHypergeometric.mass r r n 0,
        UnivariateML.NegHypergeometric.mass r r n 1,UnivariateML.NegHypergeometric.mass r r n 2)=_ from actual_odds hr le_rfl hn] at ho
      unfold HyperLargePopulationChart.stoppedOdds at ho
      have hR : (r:ℝ)≠0 := by positivity
      have hN : (r:ℝ)+n≠0 := by positivity
      have hnR : (0:ℝ)<n := by exact_mod_cast (show 0<n by omega)
      have he : (1-(r:ℝ)/(r+n))/(1-(r:ℝ)/(r+n)*((r:ℝ)⁻¹)*r)=1 := by
        field_simp [hR,hN,hnR.ne']
      norm_num at ho
      -- the first stopped odds equal one when marked count equals stopping count
      have H : (1-(r:ℝ)/(r+n))/(1-(r:ℝ)/(r+n)*r*(r:ℝ)⁻¹)=1 := by
        convert he using 2 <;> ring
      rw [H] at ho
      exact (lt_irrefl _ ho)
    exact actual_cell_recovery hr hm' hn

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem labels_consistent {r : ℕ} (hr : 0<r) {p : ℝ} (hp : p∈Ioo 0 1)
    (s : IIDSample P (NbinomRegular.law (par r p)))
    (fit : ℕ→Ω→ProbabilityMeasure ℕ) (z : ℕ→Ω→ℝ×ℝ)
    (hz : ∀ n w,Represents r (z n w) (fit n w))
    (hfit : Tendsto (fun n ↦ P {w | (∏ i∈Finset.range n,(fit n w:Measure ℕ).real {s.obs i w}) <
      ∏ i∈Finset.range n,(NbinomRegular.law (par r p)).real {s.obs i w}}) atTop (𝓝 0)) :
    Consistent P z (p,0) := by
  let f (n : ℕ) (w : Ω) (k : ℕ) := (fit n w:Measure ℕ).real {k}
  have hnorm (n : ℕ) (w : Ω) : (∀ k,0≤f n w k) ∧ HasSum (f n w) 1 :=
    ⟨fun _ ↦ measureReal_nonneg,Disc2NegHyperShift.cells_sum _⟩
  have H := recovered_chart_consistent hr hp s f hnorm hfit
  have hpar := Disc2NegHyperMoments.par_mem (show (0:ℝ)<r by exact_mod_cast hr) hp
  have hpos k : 0<(NbinomRegular.law (par r p)).real {k} := by
    rw [NbinomRegular.singleton hpar]; exact NbinomRegular.mass_pos _ _
  have hi : Integrable (fun k ↦ log ((NbinomRegular.law (par r p)).real {k}))
      (NbinomRegular.law (par r p)) := by
    simp_rw [NbinomRegular.singleton hpar,NbinomRegular.mass,Real.log_exp]
    exact NbinomRegular.integrable_logDensity hpar
  have hcell k := cell_consistent hpos hi s f hnorm hfit k
  let q (n : ℕ) (w : Ω) := oddsFromMass r (f n w 0,f n w 1,f n w 2)
  have hq : Consistent P q (1-p,1-p) := by
    have hc := PoissonCornerCellConsistency.pair_consistent (hcell 0)
      (PoissonCornerCellConsistency.pair_consistent (hcell 1) (hcell 2))
    have hcont : ContinuousAt (oddsFromMass r)
        ((NbinomRegular.law (par r p)).real {0},(NbinomRegular.law (par r p)).real {1},
          (NbinomRegular.law (par r p)).real {2}) := by
      unfold oddsFromMass
      have hR : (0:ℝ)<r := by exact_mod_cast hr
      have h0 : (r:ℝ)*(NbinomRegular.law (par r p)).real {0}≠0 := by positivity [hpos 0]
      have h1 : ((r:ℝ)+1)*(NbinomRegular.law (par r p)).real {1}≠0 := by positivity [hpos 1]
      fun_prop (disch := assumption)
    have H' := PoissonCornerCellConsistency.continuous_consistent hcont hc
    rwa [NbinomRegular.singleton hpar,NbinomRegular.singleton hpar,NbinomRegular.singleton hpar,
      show oddsFromMass r (NbinomRegular.mass (par r p) 0,NbinomRegular.mass (par r p) 1,NbinomRegular.mass (par r p) 2)=(1-p,1-p) from mass_odds_face hr hp] at H'
  have h2 := hcell 2
  rw [Consistent,tendstoInMeasure_iff_norm] at H hq h2 ⊢
  intro ε hε
  have hA := H ε hε
  have hB := hq p hp.1
  have hC := h2 _ (hpos 2)
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa only [add_zero] using (hA.add hB).add hC) (Eventually.of_forall fun _ ↦ bot_le) ?_
  refine Eventually.of_forall fun n ↦ (measure_mono (t:=
    ({w | ε≤‖recover r (q n w).1 (q n w).2-(p,0)‖} ∪
      {w | p≤‖q n w-(1-p,1-p)‖}) ∪
      {w | (NbinomRegular.law (par r p)).real {2}≤‖f n w 2-(NbinomRegular.law (par r p)).real {2}‖}) ?_).trans
      ((measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _))
  intro w hw
  by_contra hbad
  simp only [mem_union,mem_setOf_eq,not_or,not_le] at hbad
  have hc : 0<f n w 2 := by
    rw [Real.norm_eq_abs] at hbad
    linarith [(abs_lt.mp hbad.2).1]
  have ho : (q n w).1<1 := by
    have HH : |(q n w).1-(1-p)|≤‖q n w-(1-p,1-p)‖ := by
      rw [Prod.norm_def,Real.norm_eq_abs]; exact le_max_left _ _
    linarith [(abs_lt.mp (HH.trans_lt hbad.1.2)).2]
  have he := recover_label hr (hz n w) hc ho
  change recover r (q n w).1 (q n w).2=z n w at he
  rw [he] at hbad
  exact (not_lt_of_ge hw) hbad.1.1



open Disc2NegHyperExpansion (logCell sample_rate_bound)
open Disc2NegHyperMoments (orthScore orthInfo orth_score_moments)
open Matrix
open scoped InnerProductSpace
local notation "E" => EuclideanSpace ℝ (Fin 2)

theorem truth_mass_pos {r : ℕ} (hr : 0<r) {p : ℝ} (hp : p∈Ioo 0 1) (y : ℕ) :
    0<(NbinomRegular.law (par r p)).real {y} := by
  rw [NbinomRegular.singleton (Disc2NegHyperMoments.par_mem (show (0:ℝ)<r by exact_mod_cast hr) hp)]
  exact NbinomRegular.mass_pos _ _

theorem truth_log {r : ℕ} (hr : 0<r) {p : ℝ} (hp : p∈Ioo 0 1) (y : ℕ) :
    logCell r y p 0=log ((NbinomRegular.law (par r p)).real {y}) := by
  rw [NbinomRegular.singleton (Disc2NegHyperMoments.par_mem (show (0:ℝ)<r by exact_mod_cast hr) hp)]
  exact Disc2NegHyperMoments.face_mass hr hp y

theorem represented_nonneg {r : ℕ} {z : ℝ×ℝ} {Q : ProbabilityMeasure ℕ}
    (h : Represents r z Q) : 0≤z.2 := by
  rcases h with ⟨a,ha,rfl,_⟩|⟨m,n,hr,hm,rfl,rfl⟩ <;> positivity

theorem represented_log {r : ℕ} (hr : 0<r) {z : ℝ×ℝ} {Q : ProbabilityMeasure ℕ}
    (h : Represents r z Q) {y : ℕ} (hy : 0<(Q:Measure ℕ).real {y}) :
    logCell r y z.1 z.2=log ((Q:Measure ℕ).real {y}) ∧
    (∀ i<r,0<z.1-(i:ℝ)*z.2) ∧
    (∀ i<y,0<1-z.1-(i:ℝ)*z.2) ∧
    (∀ i<r+y,0<1-(i:ℝ)*z.2) := by
  rcases h with ⟨a,ha,rfl,hQ⟩|⟨m,n,_,hm,rfl,rfl⟩
  · rw [show (Q:Measure ℕ)=NbinomRegular.law (par r a) from hQ]
    refine ⟨truth_log hr ha y,?_,?_,?_⟩
    · intro i hi; simpa using ha.1
    · intro i hi; simpa using sub_pos.mpr ha.2
    · intro i hi; simp
  · rw [offsetLaw_mass] at hy ⊢
    have hy' : y≤n := by
      by_contra! H
      rw [finite_zero H] at hy
      exact (lt_irrefl _ hy)
    have hN : 0<(m:ℝ)+n := by
      have hm' : (0:ℝ)<m := by exact_mod_cast hr.trans_le hm
      positivity
    refine ⟨Disc2NegHyperExpansion.actual hm hy' (by omega),?_,?_,?_⟩
    · intro i hi
      change 0<(m:ℝ)/(m+n)-i*((m:ℝ)+n)⁻¹
      rw [show (m:ℝ)/(m+n)-i*((m:ℝ)+n)⁻¹=((m:ℝ)-i)/(m+n) by ring]
      exact div_pos (sub_pos.mpr (by exact_mod_cast hi.trans_le hm)) hN
    · intro i hi
      change 0<1-(m:ℝ)/(m+n)-i*((m:ℝ)+n)⁻¹
      rw [show 1-(m:ℝ)/(m+n)-i*((m:ℝ)+n)⁻¹=((n:ℝ)-i)/(m+n) by field_simp <;> ring]
      exact div_pos (sub_pos.mpr (by exact_mod_cast hi.trans_le hy')) hN
    · intro i hi
      change 0<1-i*((m:ℝ)+n)⁻¹
      rw [show 1-i*((m:ℝ)+n)⁻¹=((m:ℝ)+n-i)/(m+n) by field_simp <;> ring]
      exact div_pos (sub_pos.mpr (by exact_mod_cast hi.trans_le (Nat.add_le_add hm hy'))) hN

theorem competitive_positive {r : ℕ} (hr : 0<r) {p : ℝ} (hp : p∈Ioo 0 1)
    {n : ℕ} (d : Fin n→ℕ) (Q : ProbabilityMeasure ℕ)
    (h : (∏ i : Fin n,(NbinomRegular.law (par r p)).real {d i})≤
      ∏ i : Fin n,(Q:Measure ℕ).real {d i}) :
    ∀ i : Fin n,0<(Q:Measure ℕ).real {d i} := by
  have H := (Finset.prod_pos (s:=Finset.univ) (fun i _ ↦ truth_mass_pos hr hp (d i))).trans_le h
  intro i
  by_contra! hh
  have he := le_antisymm hh measureReal_nonneg
  rw [Finset.prod_eq_zero (Finset.mem_univ i) he] at H
  exact (lt_irrefl _ H)

theorem score_direction (r y : ℕ) {p : ℝ} (hp : p∈Ioo 0 1) (h : ℝ×ℝ) :
    RateupHyperFaceScore.scoreP (r+y) p r*h.1+
      RateupHyperFaceScore.scoreT (r+y) p r*h.2 =
    (orthScore r p y) 0*(h.1+(1-p)*h.2)+(orthScore r p y) 1*h.2 := by
  simp [orthScore]
  rw [Disc2NegHyperMoments.direction_eq r y hp,Disc2NegHyperMoments.direction_eq r y hp,
    Disc2NegHyperMoments.scoreT_formula r y hp.1 hp.2]
  unfold RateupHyperFaceScore.scoreP RateupHyperFaceScore.scoreT Disc2NegHyperMoments.scoreP
  rw [RateupHyperFaceScore.falling_two,Nat.cast_add]
  field_simp [hp.1.ne',(sub_pos.mpr hp.2).ne']
  ring

theorem score_tight {r : ℕ} (hr : 0<r) {p : ℝ} (hp : p∈Ioo 0 1)
    (s : IIDSample P (NbinomRegular.law (par r p))) :
    BoundedInProbability P (normalizedScore s (orthScore r p)) := by
  have H := orth_score_moments (show (0:ℝ)<r by exact_mod_cast hr) hp
  have C := H.inverse_information_clt s
  let J := orthInfo r p
  have he (x : E) : Matrix.toEuclideanCLM (𝕜:=ℝ) J
      (Matrix.toEuclideanCLM (𝕜:=ℝ) J⁻¹ x)=x := by
    rw [← mul_apply_eq_comp,← map_mul,
      Matrix.mul_nonsing_inv J ((Matrix.isUnit_iff_isUnit_det _).mp H.posDef.isUnit),map_one]
    rfl
  have C' := C.continuous_comp (g:=Matrix.toEuclideanCLM (𝕜:=ℝ) J)
    (Matrix.toEuclideanCLM (𝕜:=ℝ) J).continuous
  exact boundedInProbability_of_limit (C'.congr (fun n ↦ ae_of_all _ fun w ↦ he _) (ae_of_all _ fun _ ↦ rfl))

theorem score_bound {r : ℕ} {p : ℝ} (hp : p∈Ioo 0 1)
    (s : IIDSample P (NbinomRegular.law (par r p))) {n : ℕ} (hn : 0<n)
    (w : Ω) (h : ℝ×ℝ) {B : ℝ} (hB : ‖normalizedScore s (orthScore r p) n w‖≤B) :
    (∑ i : Fin n,(RateupHyperFaceScore.scoreP (r+s.obs i w) p r*h.1+
        RateupHyperFaceScore.scoreT (r+s.obs i w) p r*h.2))≤sqrt (n:ℝ)*(3*B)*‖h‖ := by
  let Z := normalizedScore s (orthScore r p) n w
  have hs : 0<sqrt (n:ℝ) := sqrt_pos_of_pos (by exact_mod_cast hn)
  have h0 : |Z 0|≤B := (by
    rw [← Real.norm_eq_abs]; exact PiLp.norm_apply_le Z 0 : |Z 0|≤‖Z‖).trans hB
  have h1 : |Z 1|≤B := (by
    rw [← Real.norm_eq_abs]; exact PiLp.norm_apply_le Z 1 : |Z 1|≤‖Z‖).trans hB
  have hu : |h.1|≤‖h‖ := by rw [Prod.norm_def,Real.norm_eq_abs]; exact le_max_left _ _
  have hv : |h.2|≤‖h‖ := by rw [Prod.norm_def,Real.norm_eq_abs]; exact le_max_right _ _
  have hc : |h.1+(1-p)*h.2|≤2*‖h‖ := by
    apply (abs_add_le _ _).trans
    rw [abs_mul,abs_of_pos (sub_pos.mpr hp.2)]
    have H := mul_le_mul_of_nonneg_left hv (sub_pos.mpr hp.2).le
    nlinarith [mul_nonneg hp.1.le (norm_nonneg h)]
  have hB0 : 0≤B := (norm_nonneg _).trans hB
  have H0 : Z 0*(h.1+(1-p)*h.2)≤B*(2*‖h‖) :=
    (le_abs_self _).trans (by rw [abs_mul]; exact mul_le_mul h0 hc (abs_nonneg _) hB0)
  have H1 : Z 1*h.2≤B*‖h‖ :=
    (le_abs_self _).trans (by rw [abs_mul]; exact mul_le_mul h1 hv (abs_nonneg _) hB0)
  have H (j : Fin 2) : sqrt (n:ℝ)*Z j=∑ i : Fin n,(orthScore r p (s.obs i w)) j := by
    unfold Z normalizedScore
    rw [PiLp.smul_apply,smul_eq_mul,← mul_assoc,mul_inv_cancel₀ hs.ne',one_mul]
    change (PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 2 ↦ ℝ) j) (∑ i ∈ Finset.range n, orthScore r p (s.obs i w)) = _
    rw [map_sum]
    exact (Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ (orthScore r p (s.obs i w)) j) n).symm
  simp_rw [score_direction r _ hp,Finset.sum_add_distrib,← Finset.sum_mul,← H]
  nlinarith [mul_le_mul_of_nonneg_left (add_le_add H0 H1) hs.le]

theorem length_mean {r : ℕ} (hr : 0<r) {p : ℝ} (hp : p∈Ioo 0 1)
    (s : IIDSample P (NbinomRegular.law (par r p))) :
    ∃ B : ℝ,0<B ∧ Tendsto (fun n : ℕ ↦ P {w | (n:ℝ)*B<
      ∑ i : Fin n,((r+s.obs i w:ℕ):ℝ)}) atTop (𝓝 0) := by
  let f (y : ℕ) := ((r+y:ℕ):ℝ)
  have hi : Integrable f (NbinomRegular.law (par r p)) := by
    have H := Disc2NegHyperMoments.factorial_integrable (show (0:ℝ)<r by exact_mod_cast hr) hp 1
    have H' : Integrable (fun y : ℕ ↦ (y:ℝ)) (NbinomRegular.law (par r p)) := by
      simpa [RateupHyperFaceScore.falling] using H
    simpa [f,Nat.cast_add] using (integrable_const (μ:=NbinomRegular.law (par r p)) (r:ℝ)).add H'
  let m := ∫ y, f y ∂NbinomRegular.law (par r p)
  let B := |m|+1
  have hB : 0<B := by unfold B; positivity
  have hM := s.empiricalMean_tendsto_ae Measurable.of_discrete hi
  have hm (n : ℕ) : AEMeasurable (empiricalMean s f n) P := by
    change AEMeasurable (fun w ↦ (n:ℝ)⁻¹*∑ i∈Finset.range n,f (s.obs i w)) P
    exact (Finset.aemeasurable_fun_sum _ (fun i _ ↦ (Measurable.of_discrete : Measurable f).comp_aemeasurable (s.law i).aemeasurable)).const_mul _
  have H := tendstoInMeasure_of_tendsto_ae (fun n ↦ (hm n).aestronglyMeasurable) hM
  rw [tendstoInMeasure_iff_norm] at H
  refine ⟨B,hB,?_⟩
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (H 1 zero_lt_one)
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  apply measure_mono
  intro w hw
  change (n:ℝ)*B<∑ i : Fin n,f (s.obs i w) at hw
  rw [Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ f (s.obs i w)) n] at hw
  have hn' : 0<(n:ℝ) := by exact_mod_cast hn
  have hh : B<empiricalMean s f n w := by
    unfold empiricalMean
    rw [smul_eq_mul,← div_eq_inv_mul]
    exact (lt_div_iff₀ hn').mpr (by linarith)
  change 1≤‖empiricalMean s f n w-m‖
  rw [Real.norm_eq_abs]
  exact (show 1≤empiricalMean s f n w-m by unfold B at hh; linarith [le_abs_self m]).trans (le_abs_self _)


/-- Actual fitted chart labels are root-n tight even on the infinite
support face. Only likelihood dominance of the true NB is used. -/
theorem labels_tight {r : ℕ} (hr : 0<r) {p : ℝ} (hp : p∈Ioo 0 1)
    (s : IIDSample P (NbinomRegular.law (par r p)))
    (fit : ℕ→Ω→ProbabilityMeasure ℕ) (z : ℕ→Ω→ℝ×ℝ)
    (hz : ∀ n w,Represents r (z n w) (fit n w))
    (hfit : Tendsto (fun n ↦ P {w | (∏ i∈Finset.range n,(fit n w:Measure ℕ).real {s.obs i w}) <
      ∏ i∈Finset.range n,(NbinomRegular.law (par r p)).real {s.obs i w}}) atTop (𝓝 0)) :
    BoundedInProbability P (rootNError z (p,0)) := by
  have hcons := labels_consistent hr hp s fit z hz hfit
  obtain ⟨ell,hell,G,hG,hquad⟩ := Disc2NegHyperRate.curvature_event hr hp s
  obtain ⟨B,hB,hmean⟩ := length_mean hr hp s
  let C := (((r:ℝ)+1)/p+r+1)/(1-p)
  have hC : 0<C := by unfold C; positivity [hp.1,sub_pos.mpr hp.2]
  let δ := min (1/(2*C)) (ell/(16*B*C^3))
  have hδ : 0<δ := lt_min (by positivity) (by positivity)
  rw [Consistent,tendstoInMeasure_iff_norm] at hcons
  have hδP := hcons δ hδ
  let A (n : ℕ) := {w | (∏ i∈Finset.range n,(fit n w:Measure ℕ).real {s.obs i w}) <
      ∏ i∈Finset.range n,(NbinomRegular.law (par r p)).real {s.obs i w}}
  let M (n : ℕ) := {w | (n:ℝ)*B<∑ i : Fin n,((r+s.obs i w:ℕ):ℝ)}
  let D (n : ℕ) := {w | δ≤‖z n w-(p,0)‖}
  have hbad : Tendsto (fun n ↦ P (A n)+P (M n)+P (G n)ᶜ+P (D n)) atTop (𝓝 0) := by
    simpa only [add_zero] using ((hfit.add hmean).add hG).add hδP
  intro η hη
  have hη2 : 0<η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  obtain ⟨K,hK,hK'⟩ := score_tight hr hp s (η/2) hη2
  refine ⟨12*K/ell,by positivity,?_⟩
  filter_upwards [eventually_gt_atTop (0:ℕ),hK',hbad.eventually (Iio_mem_nhds hη2)] with n hn htail hbad'
  let T := {w | K<‖normalizedScore s (orthScore r p) n w‖}
  have hb : P ((A n∪M n)∪(G n)ᶜ∪D n)≤P (A n)+P (M n)+P (G n)ᶜ+P (D n) :=
    (measure_union_le _ _).trans (add_le_add_left
      ((measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _)) _)
  have hU : P (T∪((A n∪M n)∪(G n)ᶜ∪D n))<η := by
    calc
      _ ≤ P T+P ((A n∪M n)∪(G n)ᶜ∪D n) := measure_union_le _ _
      _ < η/2+η/2 := ENNReal.add_lt_add htail (hb.trans_lt hbad')
      _ = η := ENNReal.add_halves _
  refine (measure_mono (t:=T∪((A n∪M n)∪(G n)ᶜ∪D n)) ?_).trans_lt hU
  intro w hw
  by_contra hnot
  simp only [mem_union,not_or,T,A,M,D,mem_setOf_eq,not_lt,mem_compl_iff,not_not,not_le] at hnot
  let h := z n w-(p,0)
  have hs : 0≤h.2 := by simpa [h] using represented_nonneg (hz n w)
  have hsmall : C*‖h‖≤1/2 := by
    have H : ‖h‖≤1/(2*C) := hnot.2.2.le.trans (min_le_left _ _)
    have H' := (le_div_iff₀ (show 0<2*C by positivity)).mp H
    nlinarith
  have hcollar : 4*B*C^3*‖h‖≤ell/4 := by
    have H : ‖h‖≤ell/(16*B*C^3) := hnot.2.2.le.trans (min_le_right _ _)
    have H' := (le_div_iff₀ (show 0<16*B*C^3 by positivity)).mp H
    nlinarith
  let d (i : Fin n) := s.obs i w
  have hd : (∏ i : Fin n,(NbinomRegular.law (par r p)).real {d i})≤
      ∏ i : Fin n,(fit n w:Measure ℕ).real {d i} := by
    rw [Fin.prod_univ_eq_prod_range (fun i : ℕ ↦ (NbinomRegular.law (par r p)).real {s.obs i w}) n,
      Fin.prod_univ_eq_prod_range (fun i : ℕ ↦ (fit n w:Measure ℕ).real {s.obs i w}) n]
    exact hnot.2.1.1.1
  have hpfit := competitive_positive hr hp d (fit n w) hd
  have hlogs (i : Fin n) := represented_log hr (hz n w) (hpfit i)
  have he : p+h.1=(z n w).1 := by dsimp [h]; ring
  have he' : h.2=(z n w).2 := by simp [h]
  have hll : (∑ j : Fin n,logCell r (d j) p 0)≤∑ j : Fin n,logCell r (d j) (p+h.1) h.2 := by
    simp_rw [truth_log hr hp,he,he',fun i ↦ (hlogs i).1]
    rw [← log_prod (fun i _ ↦ (truth_mass_pos hr hp (d i)).ne'),
      ← log_prod (fun i _ ↦ (hpfit i).ne')]
    exact log_le_log (Finset.prod_pos fun i _ ↦ truth_mass_pos hr hp (d i)) hd
  have hleft : ∀ i<r,0<p+h.1-(i:ℝ)*h.2 := by
    rw [he,he']
    exact (hlogs ⟨0,hn⟩).2.1
  have hright : ∀ j : Fin n,∀ i<d j,0<1-p-h.1-(i:ℝ)*h.2 := by
    have heq : 1-p-h.1=1-(z n w).1 := by rw [← he]; ring
    rw [heq,he']
    exact fun j ↦ (hlogs j).2.2.1
  have hden : ∀ j : Fin n,∀ i<r+d j,0<1-(i:ℝ)*h.2 := by
    rw [he']
    exact fun j ↦ (hlogs j).2.2.2
  have H := sample_rate_bound hn d hp.1 hp.2 h hs hB (show 0≤3*K by positivity) hell
    hsmall hleft hright hden hnot.2.1.1.2 (hquad n w hn hnot.2.1.2 h)
    (score_bound hp s hn w h hnot.1) hcollar hll
  change 12*K/ell<‖sqrt (n:ℝ) • h‖ at hw
  rw [norm_smul,Real.norm_eq_abs,abs_of_nonneg (sqrt_nonneg _)] at hw
  exact (not_lt_of_ge (by convert H using 1 <;> ring)) hw


noncomputable def envelope (r y : ℕ) : ℝ := ((r+y+1:ℕ):ℝ)^4

theorem envelope_integrable {r : ℕ} (hr : 0<r) {p : ℝ} (hp : p∈Ioo 0 1) :
    Integrable (envelope r) (NbinomRegular.law (par r p)) := by
  let R := (r:ℝ)+1
  let c : Fin 5→ℝ := ![R^4,4*R^3+6*R^2+4*R+1,6*R^2+12*R+7,4*R+6,1]
  have hf (y : ℕ) : (∑ j : Fin 5,c j*RateupHyperFaceScore.falling (y:ℝ) j.val)=envelope r y := by
    simp [Fin.sum_univ_succ,c,RateupHyperFaceScore.falling,Finset.prod_range_succ,envelope,R]
    push_cast
    ring
  exact (Disc2NegHyperMoments.polynomial_integrable (show (0:ℝ)<r by exact_mod_cast hr) hp c).congr (ae_of_all _ hf)

theorem envelope_bound_ae {r : ℕ} (hr : 0<r) {p : ℝ} (hp : p∈Ioo 0 1)
    (s : IIDSample P (NbinomRegular.law (par r p))) :
    ∃ B : ℝ,0<B ∧ ∀ᵐ w ∂P,∀ᶠ n : ℕ in atTop,
      (∑ i : Fin n,envelope r (s.obs i w))≤(n:ℝ)*B := by
  let m := ∫ y, envelope r y ∂NbinomRegular.law (par r p)
  let B := |m|+1
  have hB : 0<B := by unfold B; positivity
  refine ⟨B,hB,?_⟩
  filter_upwards [s.empiricalMean_tendsto_ae Measurable.of_discrete (envelope_integrable hr hp)] with w hw
  have hmB : m<B := by unfold B; linarith [le_abs_self m]
  filter_upwards [eventually_gt_atTop (0:ℕ),hw.eventually (Iio_mem_nhds hmB)] with n hn h
  rw [Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ envelope r (s.obs i w)) n]
  change (n:ℝ)⁻¹*(∑ i∈Finset.range n,envelope r (s.obs i w))<B at h
  rw [← div_eq_inv_mul] at h
  exact (by
    have H := (div_lt_iff₀ (show (0:ℝ)<n by exact_mod_cast hn)).mp h
    linarith)

noncomputable def localContrast {r : ℕ} {p : ℝ}
    (s : IIDSample P (NbinomRegular.law (par r p))) (n : ℕ) (w : Ω) (h : ℝ×ℝ) :=
  ∑ i : Fin n,(logCell r (s.obs i w) (p+h.1/sqrt (n:ℝ)) (h.2/sqrt (n:ℝ))-
    logCell r (s.obs i w) p 0)

noncomputable def localLinear {r : ℕ} {p : ℝ}
    (s : IIDSample P (NbinomRegular.law (par r p))) (n : ℕ) (w : Ω) (h : ℝ×ℝ) :=
  (normalizedScore s (orthScore r p) n w) 0*(h.1+(1-p)*h.2)+
    (normalizedScore s (orthScore r p) n w) 1*h.2

noncomputable def localQuad {r : ℕ} {p : ℝ}
    (s : IIDSample P (NbinomRegular.law (par r p))) (n : ℕ) (w : Ω) (h : ℝ×ℝ) :=
  localLinear s n w h-Disc2NegHyperRate.info r p h/2

theorem max_small {r : ℕ} {p : ℝ} (hp : p∈Ioo 0 1)
    (s : IIDSample P (NbinomRegular.law (par r p))) {B R : ℝ} (hB : 0<B) (hR : 0<R) :
    ∀ᶠ n : ℕ in atTop,0<n ∧ ∀ w : Ω,
      (∑ i : Fin n,envelope r (s.obs i w))≤(n:ℝ)*B →
      ∀ i : Fin n, ((r+s.obs i w+1:ℕ):ℝ)/min p (1-p)*(R/sqrt (n:ℝ))≤1/2 := by
  let a := min p (1-p)
  have ha : 0<a := lt_min hp.1 (sub_pos.mpr hp.2)
  filter_upwards [eventually_gt_atTop (0:ℕ),
    (tendsto_natCast_atTop_atTop (R:=ℝ)).eventually (eventually_gt_atTop (16*B*R^4/a^4))] with n hn hn'
  refine ⟨hn,fun w hw i ↦ ?_⟩
  have hs : 0<sqrt (n:ℝ) := sqrt_pos_of_pos (by exact_mod_cast hn)
  let y := ((r+s.obs i w+1:ℕ):ℝ)
  have hy : 0≤y := by positivity
  have H : y^4≤(n:ℝ)*B :=
    (Finset.single_le_sum (f:=fun i : Fin n ↦ envelope r (s.obs i w))
      (fun j _ ↦ by unfold envelope; positivity) (Finset.mem_univ i)).trans hw
  change y/a*(R/sqrt (n:ℝ))≤1/2
  by_contra! h
  have hY : a*sqrt (n:ℝ)/2<y*R := by
    have H' := (lt_div_iff₀ (mul_pos ha hs)).mp (show (1:ℝ)/2<y*R/(a*sqrt (n:ℝ)) by
      convert h using 1 <;> ring)
    linarith
  have H' := pow_lt_pow_left₀ hY (by positivity) (by decide : (4:ℕ)≠0)
  have hsq := sq_sqrt (show (0:ℝ)≤n by positivity)
  have hN : 0<(n:ℝ) := by exact_mod_cast hn
  have ht := (div_lt_iff₀ (pow_pos ha 4)).mp hn'
  have hYP : (y*R)^4≤(n:ℝ)*B*R^4 := by rw [mul_pow]; gcongr
  have hh : (a*sqrt (n:ℝ)/2)^4=a^4*(n:ℝ)^2/16 := by
    rw [div_pow,mul_pow,show sqrt (n:ℝ)^4=(sqrt (n:ℝ)^2)^2 by ring,hsq]
    ring
  rw [hh] at H'
  nlinarith [mul_pos (show 0<(n:ℝ) by exact_mod_cast hn) (show 0<(n:ℝ)*a^4-16*B*R^4 by linarith)]

theorem sum_taylor {r : ℕ} {p : ℝ} (hp : p∈Ioo 0 1)
    (s : IIDSample P (NbinomRegular.law (par r p))) {n : ℕ} (hn : 0<n)
    (w : Ω) (h : ℝ×ℝ) {R B : ℝ} (hR : 0<R)
    (hh : ‖h‖≤R) (hB : 0<B)
    (hE : (∑ i : Fin n,envelope r (s.obs i w))≤(n:ℝ)*B)
    (hmax : ∀ i : Fin n,((r+s.obs i w+1:ℕ):ℝ)/min p (1-p)*(R/sqrt (n:ℝ))≤1/2) :
    |localContrast s n w h-localLinear s n w h+Disc2NegHyperRate.meanQuad s n w h/2|≤
      6*B*(R/min p (1-p))^3/sqrt (n:ℝ) := by
  let a := min p (1-p)
  let t := sqrt (n:ℝ)
  have ha : 0<a := lt_min hp.1 (sub_pos.mpr hp.2)
  have ht : 0<t := sqrt_pos_of_pos (by exact_mod_cast hn)
  let v := t⁻¹ • h
  have hv : ‖v‖≤R/t := by
    rw [show ‖v‖=‖t⁻¹ • h‖ from rfl,norm_smul,Real.norm_eq_abs,abs_of_pos (inv_pos.mpr ht)]
    rw [div_eq_inv_mul]; gcongr
  have hv₁ : v.1=h.1/t := by simp [v,smul_eq_mul,div_eq_inv_mul]
  have hv₂ : v.2=h.2/t := by simp [v,smul_eq_mul,div_eq_inv_mul]
  have hs (i : Fin n) := Disc2NegHyperExpansion.jointTaylor r (s.obs i w) hp.1 hp.2 v
    ((mul_le_mul_of_nonneg_left hv (by positivity : 0≤((r+s.obs i w+1:ℕ):ℝ)/a)).trans (hmax i))
  let f (i : Fin n) := logCell r (s.obs i w) (p+v.1) v.2-logCell r (s.obs i w) p 0-
    (RateupHyperFaceScore.scoreP (r+s.obs i w) p r*v.1+RateupHyperFaceScore.scoreT (r+s.obs i w) p r*v.2)+
    RateupHyperFaceScore.cellQuad (r+s.obs i w) p r v/2
  have hb (i : Fin n) : |f i|≤6*envelope r (s.obs i w)*(R/a/t)^3 := by
    apply (hs i).trans
    have H : ((r+s.obs i w+1:ℕ):ℝ)/a*‖v‖≤((r+s.obs i w+1:ℕ):ℝ)*(R/a/t) := by
      have H := mul_le_mul_of_nonneg_left hv (by positivity : 0≤((r+s.obs i w+1:ℕ):ℝ)/a)
      convert H using 1 <;> ring
    calc
      _ ≤ 6*((r+s.obs i w:ℕ):ℝ)*(((r+s.obs i w+1:ℕ):ℝ)*(R/a/t))^3 := by gcongr
      _ = 6*((r+s.obs i w:ℕ):ℝ)*((r+s.obs i w+1:ℕ):ℝ)^3*(R/a/t)^3 := by ring
      _ ≤ _ := by
        unfold envelope
        have he : ((r+s.obs i w+1:ℕ):ℝ)^4=
          ((r+s.obs i w+1:ℕ):ℝ)*((r+s.obs i w+1:ℕ):ℝ)^3 := by ring
        rw [he]
        rw [show 6*(((r+s.obs i w+1:ℕ):ℝ)*((r+s.obs i w+1:ℕ):ℝ)^3)*(R/a/t)^3 =
          6*((r+s.obs i w+1:ℕ):ℝ)*((r+s.obs i w+1:ℕ):ℝ)^3*(R/a/t)^3 by ring]
        exact mul_le_mul_of_nonneg_right
          (mul_le_mul_of_nonneg_right
            (mul_le_mul_of_nonneg_left (by exact_mod_cast (Nat.le_succ (r+s.obs i w))) (by norm_num : (0:ℝ)≤6))
            (by positivity)) (by positivity)
  have hquad (i : Fin n) : RateupHyperFaceScore.cellQuad (r+s.obs i w) p r v=
      (t^2)⁻¹*RateupHyperFaceScore.cellQuad (r+s.obs i w) p r h := by
    unfold RateupHyperFaceScore.cellQuad
    rw [hv₁,hv₂]
    ring
  have hqsum : (∑ i : Fin n,RateupHyperFaceScore.cellQuad (r+s.obs i w) p r v)/2=
      Disc2NegHyperRate.meanQuad s n w h/2 := by
    simp_rw [hquad,← Finset.mul_sum]
    unfold Disc2NegHyperRate.meanQuad empiricalMean
    rw [Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ RateupHyperFaceScore.cellQuad (r+s.obs i w) p r h) n,
      smul_eq_mul,show t^2=(n:ℝ) from sq_sqrt (by positivity)]
  have hproj (j : Fin 2) : (normalizedScore s (orthScore r p) n w) j=
      t⁻¹*∑ i : Fin n,(orthScore r p (s.obs i w)) j := by
    unfold normalizedScore
    rw [PiLp.smul_apply,smul_eq_mul]
    congr 1
    change (PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 2 ↦ ℝ) j) (∑ i ∈ Finset.range n, orthScore r p (s.obs i w)) = _
    rw [map_sum]
    exact (Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ (orthScore r p (s.obs i w)) j) n).symm
  have hlin : (∑ i : Fin n,(RateupHyperFaceScore.scoreP (r+s.obs i w) p r*v.1+
      RateupHyperFaceScore.scoreT (r+s.obs i w) p r*v.2))=localLinear s n w h := by
    simp_rw [score_direction r _ hp,Finset.sum_add_distrib,← Finset.sum_mul,hv₁,hv₂]
    unfold localLinear
    rw [hproj,hproj]
    ring
  have he : (∑ i : Fin n,f i)=localContrast s n w h-localLinear s n w h+
      Disc2NegHyperRate.meanQuad s n w h/2 := by
    unfold f
    rw [Finset.sum_add_distrib,Finset.sum_sub_distrib,← Finset.sum_div,hlin,hqsum]
    unfold localContrast
    simp only [hv₁,hv₂,t]

  rw [← he]
  calc
    _ ≤ ∑ i : Fin n,|f i| := Finset.abs_sum_le_sum_abs _ _
    _ ≤ ∑ i : Fin n,6*envelope r (s.obs i w)*(R/a/t)^3 := Finset.sum_le_sum (fun i _ ↦ hb i)
    _ = 6*(∑ i : Fin n,envelope r (s.obs i w))*(R/a/t)^3 := by rw [← Finset.sum_mul,← Finset.mul_sum]
    _ ≤ 6*((n:ℝ)*B)*(R/a/t)^3 := by gcongr
    _ = _ := by
      have ht2 : t^2=(n:ℝ) := sq_sqrt (by positivity)
      change 6*((n:ℝ)*B)*(R/a/t)^3=6*B*(R/a)^3/t
      rw [← ht2]
      change 6*(t^2*B)*(R/a/t)^3=6*B*(R/a)^3/t
      field_simp [ht.ne',ha.ne']
      <;> ring


theorem quad_error {r : ℕ} {p : ℝ}
    (s : IIDSample P (NbinomRegular.law (par r p))) (n : ℕ) (w : Ω) (h : ℝ×ℝ)
    {R : ℝ} (hR : 0<R) (hh : ‖h‖≤R) :
    |Disc2NegHyperRate.meanQuad s n w h-Disc2NegHyperRate.info r p h|≤
      (2*|Disc2NegHyperRate.meanQuad s n w (1,0)-Disc2NegHyperRate.info r p (1,0)|+
       2*|Disc2NegHyperRate.meanQuad s n w (0,1)-Disc2NegHyperRate.info r p (0,1)|+
       |Disc2NegHyperRate.meanQuad s n w (1,1)-Disc2NegHyperRate.info r p (1,1)|)*R^2 := by
  let e (h : ℝ×ℝ) := Disc2NegHyperRate.meanQuad s n w h-Disc2NegHyperRate.info r p h
  have he : e h=e (1,0)*h.1^2+e (0,1)*h.2^2+(e (1,1)-e (1,0)-e (0,1))*(h.1*h.2) := by
    unfold e
    rw [Disc2NegHyperRate.meanQuad_basis s n w h,Disc2NegHyperRate.info_basis r p h]
    ring
  change |e h|≤_
  rw [he]
  have hu : |h.1|≤R := (by rw [Prod.norm_def,Real.norm_eq_abs]; exact le_max_left _ _ : |h.1|≤‖h‖).trans hh
  have hv : |h.2|≤R := (by rw [Prod.norm_def,Real.norm_eq_abs]; exact le_max_right _ _ : |h.2|≤‖h‖).trans hh
  have hU : h.1^2≤R^2 := by rw [← sq_abs h.1]; exact pow_le_pow_left₀ (abs_nonneg _) hu 2
  have hV : h.2^2≤R^2 := by rw [← sq_abs h.2]; exact pow_le_pow_left₀ (abs_nonneg _) hv 2
  have hUV : |h.1*h.2|≤R^2 := by rw [abs_mul,pow_two]; exact mul_le_mul hu hv (abs_nonneg _) hR.le
  have h1 : |e (1,0)*h.1^2|≤|e (1,0)| *R^2 := by rw [abs_mul,abs_of_nonneg (sq_nonneg h.1)]; gcongr
  have h2 : |e (0,1)*h.2^2|≤|e (0,1)| *R^2 := by rw [abs_mul,abs_of_nonneg (sq_nonneg h.2)]; gcongr
  have h3 : |(e (1,1)-e (1,0)-e (0,1))*(h.1*h.2)|≤(|e (1,1)|+|e (1,0)|+|e (0,1)|)*R^2 := by
    rw [abs_mul]
    have H := (abs_sub (e (1,1)-e (1,0)) (e (0,1))).trans
      (add_le_add (abs_sub (e (1,1)) (e (1,0))) (le_refl |e (0,1)|))
    exact mul_le_mul H hUV (abs_nonneg _) (by positivity)
  have H := (abs_add_le (e (1,0)*h.1^2+e (0,1)*h.2^2) ((e (1,1)-e (1,0)-e (0,1))*(h.1*h.2))).trans
    (add_le_add (abs_add_le _ _) le_rfl)
  change _≤(2*|e (1,0)|+2*|e (0,1)|+|e (1,1)|)*R^2
  linarith

/-- Uniform normalized LAN and the growing-support window, on the same
event of probability tending to one. -/
theorem LAN_ae {r : ℕ} (hr : 0<r) {p : ℝ} (hp : p∈Ioo 0 1)
    (s : IIDSample P (NbinomRegular.law (par r p))) {R ε : ℝ} (hR : 0<R) (hε : 0<ε) :
    ∀ᵐ w ∂P,∀ᶠ n : ℕ in atTop,
      (∀ i : Fin n,((r+s.obs i w+1:ℕ):ℝ)/min p (1-p)*(R/sqrt (n:ℝ))≤1/2) ∧
      (∀ h : ℝ×ℝ,‖h‖≤R → |localContrast s n w h-localQuad s n w h|<ε) := by
  obtain ⟨B,hB,hE⟩ := envelope_bound_ae hr hp s
  filter_upwards [hE,Disc2NegHyperRate.meanQuad_tendsto hr hp s (1,0),
    Disc2NegHyperRate.meanQuad_tendsto hr hp s (0,1),Disc2NegHyperRate.meanQuad_tendsto hr hp s (1,1)] with w hw h1 h2 h3
  let e (n : ℕ) (h : ℝ×ℝ) := Disc2NegHyperRate.meanQuad s n w h-Disc2NegHyperRate.info r p h
  let F (n : ℕ) := (2*|e n (1,0)|+2*|e n (0,1)|+|e n (1,1)|)*R^2/2
  have hF : Tendsto F atTop (𝓝 0) := by
    have h1' := (h1.sub (tendsto_const_nhds (x:=Disc2NegHyperRate.info r p (1,0)))).abs.const_mul 2
    have h2' := (h2.sub (tendsto_const_nhds (x:=Disc2NegHyperRate.info r p (0,1)))).abs.const_mul 2
    have h3' := (h3.sub (tendsto_const_nhds (x:=Disc2NegHyperRate.info r p (1,1)))).abs
    simpa [F,e] using (((h1'.add h2').add h3').mul_const (R^2)).div_const 2
  have ht : Tendsto (fun n : ℕ ↦ 6*B*(R/min p (1-p))^3/sqrt (n:ℝ)) atTop (𝓝 0) := by
    have H := tendsto_inv_atTop_zero.comp (tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
    simpa [div_eq_mul_inv] using H.const_mul (6*B*(R/min p (1-p))^3)
  have H := (ht.add hF).eventually (Iio_mem_nhds (show 0+0<ε by simpa using hε))
  filter_upwards [hw,max_small hp s hB hR,H] with n hn hm hb
  have hmax := hm.2 w hn
  refine ⟨hmax,fun h hh ↦ ?_⟩
  have H := sum_taylor hp s hm.1 w h hR hh hB hn hmax
  have hQ := quad_error s n w h hR hh
  have he : localContrast s n w h-localQuad s n w h =
    (localContrast s n w h-localLinear s n w h+Disc2NegHyperRate.meanQuad s n w h/2)-
    (Disc2NegHyperRate.meanQuad s n w h-Disc2NegHyperRate.info r p h)/2 := by
    unfold localQuad
    ring
  rw [he]
  apply (abs_sub _ _).trans_lt
  have hQ' : |(Disc2NegHyperRate.meanQuad s n w h-Disc2NegHyperRate.info r p h)/2|≤F n := by
    rw [abs_div,abs_of_pos (by norm_num : 0<(2:ℝ))]
    exact div_le_div_of_nonneg_right hQ (by norm_num)
  exact (add_le_add H hQ').trans_lt hb

/-- The failure event depends only on the finite discrete data vector, so
no uncountable measurability hypothesis on likelihood windows is needed. -/
theorem LAN_prob {r : ℕ} (hr : 0<r) {p : ℝ} (hp : p∈Ioo 0 1)
    (s : IIDSample P (NbinomRegular.law (par r p))) {R ε : ℝ} (hR : 0<R) (hε : 0<ε) :
    Tendsto (fun n ↦ P {w | ¬((∀ i : Fin n,((r+s.obs i w+1:ℕ):ℝ)/min p (1-p)*(R/sqrt (n:ℝ))≤1/2) ∧
      (∀ h : ℝ×ℝ,‖h‖≤R → |localContrast s n w h-localQuad s n w h|<ε))}) atTop (𝓝 0) := by
  apply RateupHyperMLE.null_eventually_failure
  · intro n
    let data (w : Ω) := fun i : Fin n ↦ s.obs i w
    have hdata : AEMeasurable data P := AEMeasurable.of_eval fun i ↦ (s.law i).aemeasurable
    let S : Set (Fin n→ℕ) := {x | ¬((∀ i : Fin n,((r+x i+1:ℕ):ℝ)/min p (1-p)*(R/sqrt (n:ℝ))≤1/2) ∧
      (∀ h : ℝ×ℝ,‖h‖≤R → |(∑ i : Fin n,(logCell r (x i) (p+h.1/sqrt (n:ℝ)) (h.2/sqrt (n:ℝ))-
        logCell r (x i) p 0))-
        ((((sqrt (n:ℝ))⁻¹ • ∑ i : Fin n,orthScore r p (x i)) : E) 0*(h.1+(1-p)*h.2)+
          (((sqrt (n:ℝ))⁻¹ • ∑ i : Fin n,orthScore r p (x i)) : E) 1*h.2-
          Disc2NegHyperRate.info r p h/2)|<ε))}
    have he : {w | ¬((∀ i : Fin n,((r+s.obs i w+1:ℕ):ℝ)/min p (1-p)*(R/sqrt (n:ℝ))≤1/2) ∧
      (∀ h : ℝ×ℝ,‖h‖≤R → |localContrast s n w h-localQuad s n w h|<ε))}=data⁻¹'S := by
      ext w
      simp only [S,data,mem_preimage,mem_setOf_eq,localContrast,localQuad,localLinear,normalizedScore]
      rw [Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ orthScore r p (s.obs i w))]
    rw [he]
    exact hdata.nullMeasurableSet_preimage MeasurableSet.of_discrete
  · filter_upwards [LAN_ae hr hp s hR hε] with w hw
    filter_upwards [hw] with n hn
    exact fun H ↦ H hn


def model (r : ℕ) : Set (ProbabilityMeasure ℕ) := {Q | ∃ z,Represents r z Q}

noncomputable def truth (r : ℕ) (p : ℝ) (hr : 0<r) (hp : p∈Ioo 0 1) : ProbabilityMeasure ℕ :=
  ⟨NbinomRegular.law (par r p),inferInstance⟩

theorem truth_mem {r : ℕ} (hr : 0<r) {p : ℝ} (hp : p∈Ioo 0 1) :
    truth r p hr hp∈model r := ⟨(p,0),Or.inl ⟨p,hp,rfl,rfl⟩⟩

theorem competitive_of_mle {r : ℕ} (hr : 0<r) {p : ℝ} (hp : p∈Ioo 0 1)
    (s : IIDSample P (NbinomRegular.law (par r p))) (fit : ℕ→Ω→ProbabilityMeasure ℕ)
    (hfit : Tendsto (fun n ↦ P {w | ¬IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w))
      (model r) (fit n w)}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {w | (∏ i∈Finset.range n,(fit n w:Measure ℕ).real {s.obs i w}) <
      ∏ i∈Finset.range n,(NbinomRegular.law (par r p)).real {s.obs i w}}) atTop (𝓝 0) := by
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hfit
    (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
  intro w hw h
  have H : (∏ i : Fin n,(truth r p hr hp:Measure ℕ).real {s.obs i w})≤
      ∏ i : Fin n,(fit n w:Measure ℕ).real {s.obs i w} := h (truth_mem hr hp)
  rw [Fin.prod_univ_eq_prod_range (fun i : ℕ ↦ (fit n w:Measure ℕ).real {s.obs i w}),
    Fin.prod_univ_eq_prod_range (fun i : ℕ ↦ (truth r p hr hp:Measure ℕ).real {s.obs i w})] at H
  exact (not_lt_of_ge H) hw

theorem represented_feasible {r : ℕ} {p t : ℝ} {z : ℝ×ℝ} {Q : ProbabilityMeasure ℕ}
    (h : Represents r z Q) :
    t • (z-(p,0))∈RateupHyperMesh.feasible 0 p t := by
  rcases h with ⟨a,ha,rfl,_⟩|⟨m,n,hr,hm,rfl,rfl⟩
  · exact Or.inl ⟨by simp,a,⟨ha.1.le,ha.2.le⟩,rfl⟩
  · right
    refine ⟨m+n,m,Nat.zero_le _,by omega,by omega,?_⟩
    ext <;> simp [smul_eq_mul,div_eq_mul_inv,Nat.cast_add]

theorem local_representation {r : ℕ} (hr : 0<r) {p t R : ℝ} (hp : p∈Ioo 0 1)
    (ht : 0<t) (hR : 0<R) {n : ℕ} (hn : 0<n) (d : Fin n→ℕ)
    (hmax : ∀ i : Fin n,((r+d i+1:ℕ):ℝ)/min p (1-p)*(R/t)≤1/2)
    (h : ℝ×ℝ) (hh : h∈RateupHyperMesh.feasible 0 p t) (hhn : ‖h‖≤R) :
    ∃ z Q,Represents r z Q ∧ t • (z-(p,0))=h ∧ ∀ i : Fin n,0<(Q:Measure ℕ).real {d i} := by
  let a := min p (1-p)
  have ha : 0<a := lt_min hp.1 (sub_pos.mpr hp.2)
  have hu : |h.1|≤R := (by rw [Prod.norm_def,Real.norm_eq_abs]; exact le_max_left _ _ : |h.1|≤‖h‖).trans hhn
  have hv : |h.2|≤R := (by rw [Prod.norm_def,Real.norm_eq_abs]; exact le_max_right _ _ : |h.2|≤‖h‖).trans hhn
  have hsmall (i : Fin n) : ((r+d i+1:ℕ):ℝ)*(R/t)≤a/2 := by
    have H := mul_le_mul_of_nonneg_right (hmax i) ha.le
    change ((r+d i+1:ℕ):ℝ)/a*(R/t)*a≤1/2*a at H
    have he : ((r+d i+1:ℕ):ℝ)/a*(R/t)*a=((r+d i+1:ℕ):ℝ)*(R/t) := by field_simp
    rw [he] at H
    linarith
  have hRsmall : R/t≤a/2 := by
    have H := hsmall ⟨0,hn⟩
    have H' : R/t≤((r+d ⟨0,hn⟩+1:ℕ):ℝ)*(R/t) := by
      exact le_mul_of_one_le_left (by positivity) (by exact_mod_cast (show 1≤r+d ⟨0,hn⟩+1 by omega))
    exact H'.trans H
  have hz0 : 0<p+h.1/t := by
    have H := (div_le_div_of_nonneg_right (abs_le.mp hu).1 ht.le)
    rw [neg_div] at H
    linarith [min_le_left p (1-p)]
  have hz1 : p+h.1/t<1 := by
    have H := div_le_div_of_nonneg_right (abs_le.mp hu).2 ht.le
    linarith [min_le_right p (1-p)]
  rcases hh with ⟨hh0,b,hb,he⟩|⟨N,K,_,hN,hK,he⟩
  · have hb' : b=p+h.1/t := by rw [he]; field_simp; ring
    have hb'' : b∈Ioo (0:ℝ) 1 := by rw [hb']; exact ⟨hz0,hz1⟩
    refine ⟨(b,0),truth r b hr hb'',Or.inl ⟨b,hb'',rfl,rfl⟩,?_,?_⟩
    · ext <;> simp [smul_eq_mul,he,hh0]
    · intro i; exact truth_mass_pos hr hb'' _
  · let M := N-K
    have hNr : 0<(N:ℝ) := by positivity
    have hMN : K+M=N := by dsimp [M]; omega
    have hMN' : (K:ℝ)+(M:ℝ)=N := by exact_mod_cast hMN
    have hz : (K:ℝ)/N=p+h.1/t := by rw [he]; simp; field_simp; ring
    have hs : (N:ℝ)⁻¹=h.2/t := by rw [he]; simp; field_simp
    have hθ : (N:ℝ)⁻¹≤R/t := by
      rw [hs]; exact div_le_div_of_nonneg_right (abs_le.mp hv).2 ht.le
    have hm (i : Fin n) : (r:ℝ)*(N:ℝ)⁻¹<(K:ℝ)/N := by
      have H := mul_le_mul_of_nonneg_left hθ (Nat.cast_nonneg (α:=ℝ) r)
      have H' := div_le_div_of_nonneg_right (abs_le.mp hu).1 ht.le
      rw [neg_div] at H'
      have H'' : ((r:ℝ)+1)*(R/t)≤a/2 := by
        apply le_trans _ (hsmall i)
        gcongr
        norm_num
      rw [hz]
      nlinarith [min_le_left p (1-p)]
    have hy (i : Fin n) : ((d i:ℕ):ℝ)*(N:ℝ)⁻¹<1-(K:ℝ)/N := by
      have H := mul_le_mul_of_nonneg_left hθ (Nat.cast_nonneg (α:=ℝ) (d i))
      have H' := div_le_div_of_nonneg_right (abs_le.mp hu).2 ht.le
      have H'' : ((d i:ℝ)+1)*(R/t)≤a/2 := by
        apply le_trans _ (hsmall i)
        gcongr
        norm_num
      rw [hz]
      nlinarith [min_le_right p (1-p)]
    have hrK : r≤K := by
      have H := mul_lt_mul_of_pos_right (hm ⟨0,hn⟩) hNr
      field_simp [hNr.ne'] at H
      exact_mod_cast H.le
    have hdM (i : Fin n) : d i≤M := by
      have H := mul_lt_mul_of_pos_right (hy i) hNr
      field_simp [hNr.ne'] at H
      have H' : (d i:ℝ)<M := by linarith
      exact_mod_cast H'.le
    refine ⟨((K:ℝ)/N,(N:ℝ)⁻¹),offsetLaw r K M hr hrK,?_,?_,?_⟩
    · exact Or.inr ⟨K,M,hr,hrK,by rw [hMN'],rfl⟩
    · rw [he]; ext <;> simp [smul_eq_mul,div_eq_mul_inv]
    · intro i; rw [offsetLaw_mass]; exact NegHypergeometricCells.mass_pos hr hrK (hdM i)

theorem localContrast_eq {r : ℕ} (hr : 0<r) {p : ℝ} (hp : p∈Ioo 0 1)
    (s : IIDSample P (NbinomRegular.law (par r p))) {n : ℕ} (hn : 0<n) (w : Ω)
    {z : ℝ×ℝ} {Q : ProbabilityMeasure ℕ} (hrep : Represents r z Q)
    (hpos : ∀ i : Fin n,0<(Q:Measure ℕ).real {s.obs i w}) :
    localContrast s n w (sqrt (n:ℝ) • (z-(p,0)))=
      log (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w) Q)-
      ∑ i : Fin n,logCell r (s.obs i w) p 0 := by
  have ht : 0<sqrt (n:ℝ) := sqrt_pos_of_pos (by exact_mod_cast hn)
  have h1 : p+(sqrt (n:ℝ) • (z-(p,0))).1/sqrt (n:ℝ)=z.1 := by simp [smul_eq_mul,ht.ne']
  have h2 : (sqrt (n:ℝ) • (z-(p,0))).2/sqrt (n:ℝ)=z.2 := by simp [smul_eq_mul,ht.ne']
  unfold localContrast Lattice.massLikelihood
  rw [Finset.sum_sub_distrib]
  simp_rw [h1,h2,fun i : Fin n ↦ (represented_log hr hrep (hpos i)).1]
  rw [log_prod (fun i _ ↦ (hpos i).ne')]

theorem local_maximizes {r : ℕ} (hr : 0<r) {p : ℝ} (hp : p∈Ioo 0 1)
    (s : IIDSample P (NbinomRegular.law (par r p))) {n : ℕ} (hn : 0<n) (w : Ω)
    {z : ℝ×ℝ} {Q : ProbabilityMeasure ℕ} (hrep : Represents r z Q)
    (hfit : IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w)) (model r) Q)
    {R : ℝ} (hR : 0<R)
    (hmax : ∀ i : Fin n,((r+s.obs i w+1:ℕ):ℝ)/min p (1-p)*(R/sqrt (n:ℝ))≤1/2) :
    ∀ h∈RateupHyperMesh.feasible 0 p (sqrt (n:ℝ)),‖h‖≤R →
      localContrast s n w h≤localContrast s n w (sqrt (n:ℝ) • (z-(p,0))) := by
  intro h hh hhn
  obtain ⟨z',Q',hr',he,hpos⟩ := local_representation hr hp
    (sqrt_pos_of_pos (by exact_mod_cast hn)) hR hn (fun i ↦ s.obs i w) hmax h hh hhn
  have hd : (∏ i : Fin n,(NbinomRegular.law (par r p)).real {s.obs i w})≤
      ∏ i : Fin n,(Q:Measure ℕ).real {s.obs i w} := hfit (truth_mem hr hp)
  have hQ := competitive_positive hr hp (fun i : Fin n ↦ s.obs i w) Q hd
  rw [← he,localContrast_eq hr hp s hn w hr' hpos,localContrast_eq hr hp s hn w hrep hQ]
  apply sub_le_sub_right
  apply log_le_log
  · exact Finset.prod_pos fun i _ ↦ hpos i
  · exact hfit ⟨z',hr'⟩


open Disc2NegHyperMoments (orthInfoP orthInfoT)
open RateupHyperProjection (loss)

theorem orth_info_pos {r : ℕ} (hr : 0<r) {p : ℝ} (hp : p∈Ioo 0 1) :
    0<orthInfoP r p ∧ 0<orthInfoT r p := by
  have hR : (0:ℝ)<r := by exact_mod_cast hr
  unfold orthInfoP orthInfoT
  constructor <;> positivity [hp.1,sub_pos.mpr hp.2]

noncomputable def center {r : ℕ} {p : ℝ}
    (s : IIDSample P (NbinomRegular.law (par r p))) (n : ℕ) (w : Ω) :=
  ((normalizedScore s (orthScore r p) n w) 0/orthInfoP r p,
    (normalizedScore s (orthScore r p) n w) 1/orthInfoT r p)

noncomputable def gaussian (r : ℕ) (p : ℝ) : Measure (ℝ×ℝ) :=
  (gaussianReal 0 (1/orthInfoP r p).toNNReal).prod (gaussianReal 0 (1/orthInfoT r p).toNNReal)

noncomputable instance (r : ℕ) (p : ℝ) : IsProbabilityMeasure (gaussian r p) := by
  unfold gaussian
  infer_instance

theorem center_CLT {r : ℕ} (hr : 0<r) {p : ℝ} (hp : p∈Ioo 0 1)
    (s : IIDSample P (NbinomRegular.law (par r p))) :
    TendstoInDistribution (center s) atTop id (fun _ ↦ P) (gaussian r p) := by
  obtain ⟨hA,hB⟩ := orth_info_pos hr hp
  have H := (orth_score_moments (show (0:ℝ)<r by exact_mod_cast hr) hp).inverse_information_clt s
  have H' := H.continuous_comp (g:=fun v : E ↦ (v 0,v 1))
    ((PiLp.continuous_apply 2 _ 0).prodMk (PiLp.continuous_apply 2 _ 1))
  have hinv : (orthInfo r p)⁻¹=Matrix.diagonal ![1/orthInfoP r p,1/orthInfoT r p] := by
    apply Matrix.inv_eq_right_inv
    rw [orthInfo,Matrix.diagonal_mul_diagonal]
    ext i j
    fin_cases i <;> fin_cases j <;> simp [hA.ne',hB.ne']
  have he (n : ℕ) (w : Ω) : (fun v : E ↦ (v 0,v 1))
      (Matrix.toEuclideanCLM (𝕜:=ℝ) (orthInfo r p)⁻¹ (normalizedScore s (orthScore r p) n w)) =
      center s n w := by
    rw [hinv]
    unfold center
    ext <;> simp [Matrix.mulVec_diagonal] <;> ring
  have H'' := H'.congr (fun n ↦ ae_of_all _ fun w ↦ he n w) (ae_of_all _ fun _ ↦ rfl)
  rw [hinv] at H''
  have hmap := RateupJointFunctional.diagonal_pair (1/orthInfoP r p) (1/orthInfoT r p) (by positivity) (by positivity)
  refine ⟨H''.forall_aemeasurable,aemeasurable_id,?_⟩
  have Hlim : (⟨(multivariateGaussian (0:E) (Matrix.diagonal ![1/orthInfoP r p,1/orthInfoT r p])).map
      (fun v : E ↦ (v 0,v 1)),inferInstance⟩ : ProbabilityMeasure (ℝ×ℝ)) =
      ⟨gaussian r p,inferInstance⟩ := Subtype.ext hmap
  simp only [Measure.map_id]
  simpa only [Function.comp_id,Hlim] using H''.tendsto

noncomputable def shear (p : ℝ) (h : ℝ×ℝ) := (h.1+(1-p)*h.2,h.2)
noncomputable def unshear (p : ℝ) (h : ℝ×ℝ) := (h.1-(1-p)*h.2,h.2)

theorem shear_inverse (p : ℝ) (h : ℝ×ℝ) : unshear p (shear p h)=h := by
  ext <;> simp [unshear,shear]
theorem inverse_shear (p : ℝ) (h : ℝ×ℝ) : shear p (unshear p h)=h := by
  ext <;> simp [unshear,shear]
theorem continuous_shear (p : ℝ) : Continuous (shear p) := by unfold shear; fun_prop
theorem continuous_unshear (p : ℝ) : Continuous (unshear p) := by unfold unshear; fun_prop

noncomputable def chartLoss (r : ℕ) (p : ℝ) (z h : ℝ×ℝ) :=
  loss (orthInfoP r p) (orthInfoT r p) z (shear p h)

theorem continuous_loss (r : ℕ) (p : ℝ) :
    Continuous (fun w : (ℝ×ℝ)×(ℝ×ℝ) ↦ chartLoss r p w.1 w.2) := by
  unfold chartLoss loss shear
  fun_prop

theorem loss_quad {r : ℕ} (hr : 0<r) {p : ℝ} (hp : p∈Ioo 0 1)
    (s : IIDSample P (NbinomRegular.law (par r p))) (n : ℕ) (w : Ω) (h : ℝ×ℝ) :
    chartLoss r p (center s n w) h=chartLoss r p (center s n w) 0-2*localQuad s n w h := by
  obtain ⟨hA,hB⟩ := orth_info_pos hr hp
  unfold chartLoss loss shear center localQuad localLinear Disc2NegHyperRate.info
  simp only [Prod.fst_zero,Prod.snd_zero,zero_mul,add_zero,zero_sub,neg_sq]
  field_simp [hA.ne',hB.ne']
  ring

theorem approximate_mesh_fit {r : ℕ} (hr : 0<r) {p : ℝ} (hp : p∈Ioo 0 1)
    (s : IIDSample P (NbinomRegular.law (par r p))) (fit : ℕ→Ω→ProbabilityMeasure ℕ)
    (z : ℕ→Ω→ℝ×ℝ) (hz : ∀ n w,Represents r (z n w) (fit n w))
    (hfit : Tendsto (fun n ↦ P {w | ¬IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w))
      (model r) (fit n w)}) atTop (𝓝 0)) :
    let D (n : ℕ) := RateupHyperMesh.feasible 0 p (sqrt (n:ℝ))
    let X := rootNError z (p,0)
    ∀ S>0,∀ ε>0,Tendsto (fun n ↦ P {w | ¬(X n w∈D n ∧
      ∀ v∈D n,‖v‖≤S → chartLoss r p (center s n w) (X n w)≤
        chartLoss r p (center s n w) v+ε)}) atTop (𝓝 0) := by
  dsimp only
  intro S hS ε hε
  let D (n : ℕ) := RateupHyperMesh.feasible 0 p (sqrt (n:ℝ))
  let X := rootNError z (p,0)
  have htight := labels_tight hr hp s fit z hz (competitive_of_mle hr hp s fit hfit)
  refine tendsto_order.2 ⟨fun _ h ↦ Eventually.of_forall fun _ ↦ h.trans_le bot_le,?_⟩
  intro η hη
  have hη2 : 0<η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  obtain ⟨R,hR,hRt⟩ := htight (η/2) hη2
  let T := max R S+1
  have hT : 0<T := by dsimp [T]; linarith [le_max_left R S]
  have hlan := LAN_prob hr hp s hT (show 0<ε/4 by positivity)
  let E₁ (n : ℕ) := {w | ¬IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w)) (model r) (fit n w)}
  let E₂ (n : ℕ) := {w | ¬((∀ i : Fin n,((r+s.obs i w+1:ℕ):ℝ)/min p (1-p)*(T/sqrt (n:ℝ))≤1/2) ∧
    (∀ h : ℝ×ℝ,‖h‖≤T → |localContrast s n w h-localQuad s n w h|<ε/4))}
  have hE : Tendsto (fun n ↦ P (E₁ n)+P (E₂ n)) atTop (𝓝 0) := by simpa only [add_zero] using hfit.add hlan
  filter_upwards [eventually_gt_atTop (0:ℕ),hRt,hE.eventually (Iio_mem_nhds hη2)] with n hn htail hbad
  have H : P ({w | R<‖X n w‖}∪(E₁ n∪E₂ n))<η := by
    calc
      _ ≤ P {w | R<‖X n w‖}+(P (E₁ n)+P (E₂ n)) :=
        (measure_union_le _ _).trans (add_le_add_right (measure_union_le _ _) _)
      _ < η/2+η/2 := ENNReal.add_lt_add htail hbad
      _ = η := ENNReal.add_halves η
  refine (measure_mono (t:={w | R<‖X n w‖}∪(E₁ n∪E₂ n)) ?_).trans_lt H
  intro w hfail
  by_contra hnot
  simp only [mem_union,mem_setOf_eq,E₁,E₂,not_or,not_lt,not_not] at hnot
  have hlocal := local_maximizes hr hp s hn w (hz n w) hnot.2.1 hT hnot.2.2.1
  apply hfail
  refine ⟨represented_feasible (hz n w),?_⟩
  intro v hv hvs
  have Hv : ‖v‖≤T := hvs.trans (by dsimp [T]; linarith [le_max_right R S])
  have HX : ‖X n w‖≤T := hnot.1.trans (by dsimp [T]; linarith [le_max_left R S])
  have Hl := hlocal v hv Hv
  have H₁ := abs_lt.mp (hnot.2.2.2 v Hv)
  have H₂ := abs_lt.mp (hnot.2.2.2 (X n w) HX)
  rw [loss_quad hr hp s n w (X n w),loss_quad hr hp s n w v]
  change localContrast s n w v≤localContrast s n w (X n w) at Hl
  linarith


theorem shear_fan {a q : ℕ} (hq : 0<q) (h : ℝ×ℝ) :
    shear ((a:ℝ)/q) h∈HyperRationalMesh.raySet q ↔ h∈HyperRationalMesh.raySet q := by
  constructor
  · intro H
    rcases H with H|⟨H,j,hj⟩
    · exact Or.inl H
    · refine Or.inr ⟨H,j-(q:ℤ)+(a:ℤ),?_⟩
      change (q:ℝ)*(h.1+(1-(a:ℝ)/q)*h.2)=(j:ℝ)*h.2 at hj
      push_cast
      field_simp [show (q:ℝ)≠0 by positivity] at hj
      nlinarith
  · intro H
    rcases H with H|⟨H,j,hj⟩
    · exact Or.inl H
    · refine Or.inr ⟨H,j+(q:ℤ)-(a:ℤ),?_⟩
      change (q:ℝ)*h.1=(j:ℝ)*h.2 at hj
      change (q:ℝ)*(h.1+(1-(a:ℝ)/q)*h.2)=((j+(q:ℤ)-(a:ℤ):ℤ):ℝ)*h.2
      push_cast
      field_simp [show (q:ℝ)≠0 by positivity]
      nlinarith

/-- The actual held-stopping-count fit, including the NB closure,
has the sheared Chernoff law at every irrational marked fraction. -/
theorem irrational_mle_limit {r : ℕ} (hr : 0<r) {p : ℝ} (hp : p∈Ioo 0 1)
    (hirr : Irrational p) (s : IIDSample P (NbinomRegular.law (par r p)))
    (fit : ℕ→Ω→ProbabilityMeasure ℕ) (z : EstimatorSequence Ω (ℝ×ℝ))
    (hz : ∀ n w,Represents r (z.estimate n w) (fit n w))
    (hfit : Tendsto (fun n ↦ P {w | ¬IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w))
      (model r) (fit n w)}) atTop (𝓝 0)) :
    TendstoInDistribution (rootNError z.estimate (p,0)) atTop
      (fun g : ℝ×ℝ ↦ unshear p (g.1,max 0 g.2)) (fun _ ↦ P) (gaussian r p) := by
  obtain ⟨hC,hD,hrec⟩ := RateupHyperMesh.irrational_mesh 0 hp.1 hp.2 hirr
  have ht : Tendsto (fun n : ℕ ↦ sqrt (n:ℝ)) atTop atTop :=
    tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  apply RateupMeshTransfer.mesh_limit hC (fun n ↦ RateupHyperMesh.feasible 0 p (sqrt (n:ℝ)))
    (ht.eventually (eventually_gt_atTop (0:ℝ)) |>.mono fun t h ↦ hD _ h)
    (fun y hy ε hε ↦ ht.eventually (hrec y hy ε hε)) (continuous_loss r p) (center s) _
    (center_CLT hr hp s)
  · intro n
    unfold rootNError
    exact ((z.measurable_estimate n).sub_const _ |>.const_smul (sqrt (n:ℝ))).aemeasurable
  · exact labels_tight hr hp s fit z.estimate hz (competitive_of_mle hr hp s fit hfit)
  · exact approximate_mesh_fit hr hp s fit z.estimate hz hfit
  · exact ((continuous_unshear p).comp (continuous_fst.prodMk (continuous_const.max continuous_snd))).measurable
  · obtain ⟨hA,hB⟩ := orth_info_pos hr hp
    refine ae_of_all _ fun g x hx hmin ↦ ?_
    have H := RateupHyperProjection.halfPlane_projection hA hB g
    have hx' : 0≤(shear p x).2 := hx
    have hb : unshear p (g.1,max 0 g.2)∈RateupHyperMesh.halfPlane := by
      change 0≤max 0 g.2
      exact le_max_left _ _
    have hm := hmin _ hb
    unfold chartLoss at hm
    rw [inverse_shear] at hm
    have he := (H.2 (shear p x) hx').2 (le_antisymm (H.2 _ hx').1 hm)
    rw [← he,shear_inverse]

/-- On rational faces the shear shifts the integer ray index by q-a,
so the very same closed fan admits the diagonal information projection. -/
theorem rational_mle_limit {r : ℕ} (hr : 0<r) {p : ℝ} (hp : p∈Ioo 0 1)
    (a q : ℕ) (ha : 0<a) (haq : a<q) (hc : Nat.Coprime a q) (hpq : p=(a:ℝ)/q)
    (s : IIDSample P (NbinomRegular.law (par r p)))
    (fit : ℕ→Ω→ProbabilityMeasure ℕ) (z : EstimatorSequence Ω (ℝ×ℝ))
    (hz : ∀ n w,Represents r (z.estimate n w) (fit n w))
    (hfit : Tendsto (fun n ↦ P {w | ¬IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w))
      (model r) (fit n w)}) atTop (𝓝 0)) :
    ∃ b : (ℝ×ℝ)→(ℝ×ℝ),Measurable b ∧
      (∀ g,b g∈HyperRationalMesh.raySet q ∧
        ∀ h∈HyperRationalMesh.raySet q,chartLoss r p g (b g)≤chartLoss r p g h) ∧
      TendstoInDistribution (rootNError z.estimate (p,0)) atTop b (fun _ ↦ P) (gaussian r p) := by
  have hq : 0<q := by omega
  obtain ⟨hA,hB⟩ := orth_info_pos hr hp
  obtain ⟨b,hb,hbm⟩ := RateupHyperFan.measurable_fan_projection hA hB hq
  have hs (h : ℝ×ℝ) : shear p h∈HyperRationalMesh.raySet q ↔ h∈HyperRationalMesh.raySet q := by
    rw [hpq]; exact shear_fan hq h
  let c (g : ℝ×ℝ) := unshear p (b g)
  have hc' : ∀ g,c g∈HyperRationalMesh.raySet q ∧
      ∀ h∈HyperRationalMesh.raySet q,chartLoss r p g (c g)≤chartLoss r p g h := by
    intro g
    have H : shear p (c g)=b g := inverse_shear p _
    refine ⟨(hs _).mp (H ▸ (hbm g).1),fun h hh ↦ ?_⟩
    unfold chartLoss
    rw [H]
    exact (hbm g).2 _ ((hs _).mpr hh)
  refine ⟨c,(continuous_unshear p).measurable.comp hb,hc',?_⟩
  obtain ⟨hC,hD,hrec⟩ := RateupHyperMesh.rational_mesh 0 a q ha haq hc
  rw [← hpq] at hD hrec
  have ht : Tendsto (fun n : ℕ ↦ sqrt (n:ℝ)) atTop atTop :=
    tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  apply RateupMeshTransfer.mesh_limit hC (fun n ↦ RateupHyperMesh.feasible 0 p (sqrt (n:ℝ)))
    (ht.eventually (eventually_gt_atTop (0:ℝ)) |>.mono fun t h ↦ hD _ h)
    (fun y hy ε hε ↦ ht.eventually (hrec y hy ε hε)) (continuous_loss r p) (center s) _
    (center_CLT hr hp s)
  · intro n
    unfold rootNError
    exact ((z.measurable_estimate n).sub_const _ |>.const_smul (sqrt (n:ℝ))).aemeasurable
  · exact labels_tight hr hp s fit z.estimate hz (competitive_of_mle hr hp s fit hfit)
  · exact approximate_mesh_fit hr hp s fit z.estimate hz hfit
  · exact (continuous_unshear p).measurable.comp hb
  · have hU : (1/orthInfoP r p).toNNReal≠0 := ne_of_gt (Real.toNNReal_pos.mpr (by positivity))
    have hV : (1/orthInfoT r p).toNNReal≠0 := ne_of_gt (Real.toNNReal_pos.mpr (by positivity))
    filter_upwards [RateupHyperFan.unique_fan_ae hA hB hq hU hV] with g hg x hx hmin
    have hmin' : ∀ y∈HyperRationalMesh.raySet q,
        loss (orthInfoP r p) (orthInfoT r p) g (shear p x)≤
          loss (orthInfoP r p) (orthInfoT r p) g y := by
      intro y hy
      have hh : unshear p y∈HyperRationalMesh.raySet q := (hs _).mp (by rwa [inverse_shear])
      have H := hmin _ hh
      unfold chartLoss at H
      rwa [inverse_shear] at H
    have H := hg (shear p x) (b g) ((hs _).mpr hx) (hbm g).1 hmin' (hbm g).2
    change x=unshear p (b g)
    rw [← H,shear_inverse]

#print axioms labels_tight
#print axioms LAN_prob
#print axioms irrational_mle_limit
#print axioms rational_mle_limit
end Asymptotics.Disc2NegHyperFit
end
