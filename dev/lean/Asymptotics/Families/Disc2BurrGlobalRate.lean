module

public import Asymptotics.Families.Disc2BurrGlobalCollar
public import Asymptotics.Families.LeftGammaClosure
import all Asymptotics.Families.Disc2BurrMixedRate
import Mathlib.Tactic

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.Disc2BurrGlobalRate
open Disc2BurrMixedRate

local notation "sp" => UnivariateML.BurrHeld.softplus

/-- Physical data chart for the positive-width law or the sharp Pareto.
At zero width the endpoint must not exceed the smallest observation. -/
def admissible {n : ℕ} (d : Fin n→ℝ) (p : Burr.Chart) : Prop :=
  0<p.1 ∧ 0≤p.2.2 ∧ (p.2.2=0 → ∀ i,p.2.1≤d i)

noncomputable def value {n : ℕ} (d : Fin n→ℝ) (p : Burr.Chart) : ℝ :=
  (n:ℝ)*log p.1-p.1*∑ i,d i+
    if p.2.2=0 then (n:ℝ)*p.1*p.2.1 else edge d p.1 p.2.1 p.2.2

theorem value_finite {n : ℕ} (d : Fin n→ℝ) {A b w : ℝ} (hA : 0<A) (hw : 0<w) :
    value d (A,b,w)=∑ i,Burr.logDensity (d i) (BurrParetoEdge.chart A b w) := by
  unfold value edge
  simp only [hw.ne',if_false]
  simp_rw [BurrParetoEdge.logDensity_eq hA hw]
  simp only [Finset.sum_sub_distrib,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,
    ← Finset.mul_sum]
  ring

theorem finite_edge_nonneg {n : ℕ} (d : Fin n→ℝ) (hd : ∀ i,0≤d i)
    {p : Burr.Chart} (hp : admissible d p) (hw : 0<p.2.2)
    (hf : IsMaxOn (value d) {p | admissible d p} p) :
    0≤edge d p.1 p.2.1 p.2.2 := by
  have H := hf (show admissible d (p.1,0,0) from ⟨hp.1,le_rfl,fun _ ↦ hd⟩)
  change value d (p.1,0,0)≤value d p at H
  simp [value,hw.ne'] at H
  linarith

/-- Numerical constants for the arbitrary-accuracy contact collar. -/
theorem collar_constants {a : ℝ} (ha : 0<a) :
    ∃ B ρ b c q δ b₂ c₂ : ℝ, a<B ∧ 0<ρ ∧ ρ≤1 ∧ 6<ρ*(6+sp (-6)) ∧
      1<q ∧ 0<b ∧ b*q≤c ∧ c<1-δ ∧ 0<δ ∧
      0<b₂ ∧ b₂*q≤c₂ ∧ c₂<2/(1+2*δ) ∧ ρ*B≤b*a ∧ (3/2)*B≤b₂*a := by
  let r := 6/(6+sp (-6))
  have hs := Disc2BurrParetoWidth.extra_pos
  have hr : 0<r := by dsimp [r]; positivity
  have hr1 : r<1 := by dsimp [r]; apply (div_lt_iff₀ (by positivity)).2; linarith
  let ρ := (r+1)/2
  have hρ : 0<ρ := by dsimp [ρ]; positivity
  have hρ1 : ρ<1 := by dsimp [ρ]; linarith
  have hρgap : 6<ρ*(6+sp (-6)) := by
    have H : r<ρ := by dsimp [ρ]; linarith
    exact (div_lt_iff₀ (by positivity)).mp H
  let b := (ρ+1)/2
  let c := (b+1)/2
  have hb : 0<b := by dsimp [b]; positivity
  have hbc : b<c := by dsimp [c,b]; linarith
  have hc : c<1 := by dsimp [c,b]; linarith
  have hρb : ρ<b := by dsimp [b]; linarith
  let B := a+min (a/12) ((b-ρ)*a/(2*ρ))
  have hB : a<B := by dsimp [B]; exact lt_add_of_pos_right _ (lt_min (by positivity) (by positivity [sub_pos.mpr hρb]))
  have hB1 : B≤a+a/12 := by dsimp [B]; gcongr; exact min_le_left _ _
  have hBmark : ρ*B≤b*a := by
    have H := mul_le_mul_of_nonneg_left (add_le_add_right (min_le_right (a/12) ((b-ρ)*a/(2*ρ))) a) hρ.le
    change ρ*B≤_ at H
    rw [show ρ*(a+(b-ρ)*a/(2*ρ))=ρ*a+(b-ρ)*a/2 by field_simp <;> ring] at H
    nlinarith only [H,mul_pos (sub_pos.mpr hρb) ha]
  let δ := min ((1-c)/2) (1/100)
  have hδ : 0<δ := lt_min (by positivity [sub_pos.mpr hc]) (by norm_num)
  have hδ1 : δ≤1/100 := min_le_right _ _
  have hcδ : c<1-δ := by have H : δ≤(1-c)/2 := min_le_left _ _; linarith
  let q := 1+min ((c-b)/(2*b)) (1/100)
  have hq : 1<q := lt_add_of_pos_right _ (lt_min (by positivity [sub_pos.mpr hbc]) (by norm_num))
  have hq1 : q≤1+1/100 := by dsimp [q]; gcongr; exact min_le_right _ _
  have hbcq : b*q≤c := by
    have H := mul_le_mul_of_nonneg_left (add_le_add_right (min_le_left ((c-b)/(2*b)) (1/100)) 1) hb.le
    change b*q≤_ at H
    rw [show b*(1+(c-b)/(2*b))=b+(c-b)/2 by field_simp <;> ring] at H
    linarith
  refine ⟨B,ρ,b,c,q,δ,7/4,15/8,hB,hρ,hρ1.le,hρgap,hq,hb,hbcq,hcδ,hδ,by norm_num,?_,?_,hBmark,?_⟩
  · linarith
  · apply (lt_div_iff₀ (by positivity : 0<1+2*δ)).2
    linarith
  · linarith

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

def fitEvent {a : ℝ} (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω Burr.Chart) (n : ℕ) (ω : Ω) : Prop :=
  let d : Fin n→ℝ := fun i ↦ s.obs i ω
  admissible d (m.estimate n ω) ∧ IsMaxOn (value d) {p | admissible d p} (m.estimate n ω)

set_option maxHeartbeats 500000 in
theorem width_tight {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω Burr.Chart)
    (hf : Tendsto (fun n ↦ P {ω | ¬fitEvent s m n ω}) atTop (𝓝 0)) :
    BoundedInProbability P (fun n ω ↦ (n:ℝ)*(m.estimate n ω).2.2) := by
  obtain ⟨B,ρ,b,c,q,δ,b₂,c₂,hBa,hρ,hρ1,hρgap,hq,hb,hbc,hc,hδ,hb₂,hbc₂,hc₂,hBmark,hBcount⟩ := collar_constants ha
  let ε := min (B-a) (δ/a)
  have hε : 0<ε := lt_min (sub_pos.mpr hBa) (div_pos hδ ha)
  obtain ⟨G,hG,hnear⟩ := Disc2BurrGlobalCollar.finite_competitors_near ha s hε
  obtain ⟨J,hJ,hobs⟩ := GenGammaFreePowerConfine.mean_event ha s (e:=1) one_pos
  let H (n : ℕ) := G n∩J n∩{ω | fitEvent s m n ω}
  have hH : Tendsto (fun n ↦ P (H n)ᶜ) atTop (𝓝 0) :=
    GenGammaFreePowerConfine.failure_inter (GenGammaFreePowerConfine.failure_inter hG hJ) hf
  intro η hη
  have hη2 : 0<η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  let F (M : ℝ) := ENNReal.ofReal ((1/(1-δ-c)^2)/(a*M)*(1-q⁻¹)⁻¹) +
    ENNReal.ofReal ((2/(2/(1+2*δ)-c₂)^2)/(a*M)*(1-q⁻¹)⁻¹)
  have hterm (C : ℝ) : Tendsto (fun M : ℝ ↦ ENNReal.ofReal (C/(a*M)*(1-q⁻¹)⁻¹)) atTop (𝓝 0) := by
    have ht : Tendsto (fun M : ℝ ↦ C/a*(1-q⁻¹)⁻¹*M⁻¹) atTop (𝓝 0) := by
      simpa using tendsto_inv_atTop_zero.const_mul (C/a*(1-q⁻¹)⁻¹)
    have H' := ENNReal.continuous_ofReal.continuousAt.tendsto.comp ht
    refine (show Tendsto (fun M ↦ ENNReal.ofReal (C/a*(1-q⁻¹)⁻¹*M⁻¹)) atTop (𝓝 0) from by simpa [Function.comp_def] using H').congr ?_
    intro M; congr 1; simp [div_eq_mul_inv,mul_inv_rev,mul_assoc,mul_left_comm,mul_comm]
  have ht : Tendsto F atTop (𝓝 0) := by
    simpa only [F,add_zero] using (hterm (1/(1-δ-c)^2)).add (hterm (2/(2/(1+2*δ)-c₂)^2))
  obtain ⟨M,hM,hFM⟩ := ((eventually_gt_atTop (0:ℝ)).and (ht.eventually (Iio_mem_nhds hη2))).exists
  refine ⟨M,hM.le,?_⟩
  filter_upwards [eventually_gt_atTop (0:ℕ),hH.eventually (Iio_mem_nhds hη2)] with n hn hHn
  have hnR : (0:ℝ)<n := by exact_mod_cast hn
  let Bad : Set Ω := {ω | ∃ A x w : ℝ,0<A ∧ A≤B ∧ 0<w ∧ M/(n:ℝ)≤w ∧ a*w≤δ ∧
      0≤edge (fun i : Fin n ↦ s.obs i ω) A x w}
  have hsub : {ω | M<‖(n:ℝ)*(m.estimate n ω).2.2‖}⊆(H n)ᶜ∪Bad := by
    intro ω hω
    by_cases hgood : ω∈H n
    · right
      let p := m.estimate n ω
      let d : Fin n→ℝ := fun i ↦ s.obs i ω
      have hp := hgood.2.1
      have hfit := hgood.2.2
      have hA : 0<p.1 := hp.1
      have hw0 : 0≤p.2.2 := hp.2.1
      have hwbig : M<(n:ℝ)*p.2.2 := by
        change M<‖(n:ℝ)*p.2.2‖ at hω
        rwa [Real.norm_eq_abs,abs_of_nonneg (mul_nonneg hnR.le hw0)] at hω
      have hw : 0<p.2.2 := by by_contra! H'; nlinarith [mul_nonpos_of_nonneg_of_nonpos hnR.le H']
      have hd : ∀ i,0≤d i := fun i ↦ (hobs n ω hgood.1.2).1 i |>.le
      have H' := hfit (show admissible d (a,0,0) from ⟨ha,le_rfl,fun _ ↦ hd⟩)
      change value d (a,0,0)≤value d p at H'
      have hval : value d (a,0,0)=∑ i, (log a-a*d i) := by
        simp [value,Finset.sum_sub_distrib,Finset.sum_const,← Finset.mul_sum]
      rw [hval,value_finite d hA hw] at H'
      have hN := hnear n ω hn hgood.1.1 (BurrParetoEdge.chart p.1 p.2.1 p.2.2)
        (BurrParetoEdge.chart_mem hA hw) H'
      have hco : (BurrParetoEdge.chart p.1 p.2.1 p.2.2).1*(BurrParetoEdge.chart p.1 p.2.1 p.2.2).2.1=p.1 := by
        unfold BurrParetoEdge.chart; dsimp; field_simp
      have hwi : (BurrParetoEdge.chart p.1 p.2.1 p.2.2).2.1⁻¹=p.2.2 := by simp [BurrParetoEdge.chart]
      rw [hco,hwi] at hN
      have hAB : p.1≤B := by linarith [(abs_lt.mp (hN.1.trans_le (min_le_left _ _))).2]
      have hwδ : a*p.2.2≤δ := by
        have H' := mul_le_mul_of_nonneg_left (hN.2.2.le.trans (min_le_right _ _)) ha.le
        have he : a*(δ/a)=δ := by field_simp
        rw [he] at H'
        exact H'
      exact ⟨p.1,p.2.1,p.2.2,hA,hAB,hw,(div_le_iff₀ hnR).mpr (by linarith),hwδ,
        finite_edge_nonneg d hd hp hw hfit⟩
    · exact Or.inl hgood
  calc
    _≤P ((H n)ᶜ∪Bad) := measure_mono hsub
    _≤P (H n)ᶜ+P Bad := measure_union_le _ _
    _<η/2+η/2 := ENNReal.add_lt_add hHn
      ((width_collar ha hM (ha.trans hBa) hρ hρ1 hρgap hq hb hbc hc hb₂ hbc₂ hc₂ hBmark hBcount s hn).trans_lt hFM)
    _=η := ENNReal.add_halves _


/-- Every supported sharp optimum uses the sample minimum as endpoint. -/
theorem sharp_endpoint {n : ℕ} (hn : 0<n) (d : Fin n→ℝ) {p : Burr.Chart}
    (hp : admissible d p) (hw : p.2.2=0)
    (hf : IsMaxOn (value d) {p | admissible d p} p) :
    p.2.1=Twopiece4GedProfilePath.first hn d := by
  have H := hf (show admissible d (p.1,Twopiece4GedProfilePath.first hn d,0) from
    ⟨hp.1,le_rfl,fun _ ↦ Twopiece4GedProfilePath.first_le hn d⟩)
  change value d (p.1,Twopiece4GedProfilePath.first hn d,0)≤value d p at H
  simp [value,hw] at H
  have hnR : (0:ℝ)<n := by exact_mod_cast hn
  have hf' := (le_of_mul_le_mul_left (by linarith only [H] :
      (n:ℝ)*p.1*Twopiece4GedProfilePath.first hn d≤(n:ℝ)*p.1*p.2.1) (mul_pos hnR hp.1))
  obtain ⟨j,hj⟩ := Twopiece4GedProfilePath.first_witness hn d
  exact le_antisymm (hj ▸ hp.2.2 hw j) hf'

/-- Endpoint nonnegativity for either optimal branch. -/
theorem fit_endpoint_nonneg {n : ℕ} (hn : 0<n) (d : Fin n→ℝ) (hd : ∀ i,0≤d i)
    {p : Burr.Chart} (hp : admissible d p)
    (hf : IsMaxOn (value d) {p | admissible d p} p) : 0≤p.2.1 := by
  rcases eq_or_lt_of_le hp.2.1 with h|h
  · have h' := sharp_endpoint hn d hp h.symm hf
    obtain ⟨j,hj⟩ := Twopiece4GedProfilePath.first_witness hn d
    rw [h',hj]; exact hd j
  · exact endpoint_nonneg hn d hp.1 h (finite_edge_nonneg d hd hp h hf)

theorem positive_near {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a))
    {ε : ℝ} (hε : 0<ε) :
    ∃ G : ℕ→Set Ω,Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω,0<n → ω∈G n →
        ∀ p : Burr.Chart, admissible (fun i : Fin n ↦ s.obs i ω) p → 0<p.2.2 →
          IsMaxOn (value (fun i : Fin n ↦ s.obs i ω)) {p | admissible (fun i : Fin n ↦ s.obs i ω) p} p →
          |p.1-a|<ε ∧ |p.2.1|<ε ∧ p.2.2<ε := by
  obtain ⟨G,hG,hnear⟩ := Disc2BurrGlobalCollar.finite_competitors_near ha s hε
  obtain ⟨J,hJ,hobs⟩ := GenGammaFreePowerConfine.mean_event ha s (e:=1) one_pos
  refine ⟨fun n ↦ G n∩J n,GenGammaFreePowerConfine.failure_inter hG hJ,?_⟩
  intro n ω hn hω p hp hw hf
  let d : Fin n→ℝ := fun i ↦ s.obs i ω
  have hd : ∀ i,0≤d i := fun i ↦ (hobs n ω hω.2).1 i |>.le
  have H := hf (show admissible d (a,0,0) from ⟨ha,le_rfl,fun _ ↦ hd⟩)
  change value d (a,0,0)≤value d p at H
  have hval : value d (a,0,0)=∑ i, (log a-a*d i) := by
    simp [value,Finset.sum_sub_distrib,Finset.sum_const,← Finset.mul_sum]
  rw [hval,value_finite d hp.1 hw] at H
  have hN := hnear n ω hn hω.1 (BurrParetoEdge.chart p.1 p.2.1 p.2.2)
    (BurrParetoEdge.chart_mem hp.1 hw) H
  have hco : (BurrParetoEdge.chart p.1 p.2.1 p.2.2).1*(BurrParetoEdge.chart p.1 p.2.1 p.2.2).2.1=p.1 := by
    unfold BurrParetoEdge.chart; dsimp; field_simp
  have hwi : (BurrParetoEdge.chart p.1 p.2.1 p.2.2).2.1⁻¹=p.2.2 := by simp [BurrParetoEdge.chart]
  rw [hco,hwi] at hN
  exact hN

/-- Global endpoint localization in the n-scaled coordinate, including
the sharp optimizer and the positive-width optimizer. -/
theorem endpoint_tight {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω Burr.Chart)
    (hf : Tendsto (fun n ↦ P {ω | ¬fitEvent s m n ω}) atTop (𝓝 0)) :
    BoundedInProbability P (fun n ω ↦ (n:ℝ)*(m.estimate n ω).2.1) := by
  have ht := width_tight ha s m hf
  obtain ⟨G,hG,hnear⟩ := positive_near ha s (ε:=a) ha
  obtain ⟨J,hJ,hobs⟩ := GenGammaFreePowerConfine.mean_event ha s (e:=1) one_pos
  let H (n : ℕ) := G n∩J n∩{ω | fitEvent s m n ω}
  have hH : Tendsto (fun n ↦ P (H n)ᶜ) atTop (𝓝 0) :=
    GenGammaFreePowerConfine.failure_inter (GenGammaFreePowerConfine.failure_inter hG hJ) hf
  intro η hη
  have hη3 : 0<η/3 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  obtain ⟨M₀,hM₀,hMt⟩ := ht (η/3) hη3
  let M := max 1 M₀
  have hM : 0<M := one_pos.trans_le (le_max_left _ _)
  have hR : Tendsto (fun R : ℝ ↦ ENNReal.ofReal (16/(a*R))) atTop (𝓝 0) := by
    have he : Tendsto (fun R : ℝ ↦ 16/a*R⁻¹) atTop (𝓝 0) := by
      simpa using tendsto_inv_atTop_zero.const_mul (16/a)
    have H' := ENNReal.continuous_ofReal.continuousAt.tendsto.comp he
    simpa [Function.comp_def,div_eq_mul_inv,mul_inv_rev,mul_assoc,mul_comm,mul_left_comm] using H'
  obtain ⟨R,hRlow,hRp⟩ := ((eventually_gt_atTop (24*M)).and (hR.eventually (Iio_mem_nhds hη3))).exists
  have hR0 : 0<R := (by positivity : 0<24*M).trans hRlow
  have hRM : 3*(2*a)*M≤a*R/4 := by nlinarith [mul_le_mul_of_nonneg_left hRlow.le ha.le]
  refine ⟨2*R,by positivity,?_⟩
  filter_upwards [eventually_gt_atTop (0:ℕ),hMt,hH.eventually (Iio_mem_nhds hη3),
    (tendsto_natCast_atTop_atTop (R:=ℝ)).eventually (eventually_ge_atTop (a*R))] with n hn hMt hHn hnR'
  have hnR : (0:ℝ)<n := by exact_mod_cast hn
  let v := R/(2*(n:ℝ))
  have hv : 0<v := by unfold v; positivity
  have hvδ : a*v≤1/2 := by
    unfold v; rw [← mul_div_assoc]; apply (div_le_iff₀ (by positivity)).mpr; linarith
  have hcut : 2*v=R/(n:ℝ) := by unfold v; ring
  let Bad := {ω | Twopiece3UniformCounts.count s n (Iic (2*v)) ω<a*R/4}
  have hBad : P Bad≤ENNReal.ofReal (16/(a*R)) := by
    have H' := Disc2BurrCollar.count_failure ha hv (c:=(1/2:ℝ)) (δ:=(1/2:ℝ)) (by norm_num) hvδ s hn
    have hval : (1/2:ℝ)*(n:ℝ)*a*v=a*R/4 := by unfold v; field_simp; ring
    have hbound : (2/(2/(1+2*(1/2:ℝ))-1/2)^2)/((n:ℝ)*a*v)=16/(a*R) := by unfold v; field_simp <;> ring
    rw [hval,hbound] at H'
    exact H'
  let W := {ω | M₀<‖(n:ℝ)*(m.estimate n ω).2.2‖}
  have hsub : {ω | 2*R<‖(n:ℝ)*(m.estimate n ω).2.1‖}⊆((H n)ᶜ∪W)∪Bad := by
    intro ω hω
    by_contra H'
    simp only [mem_union,mem_compl_iff,not_or,not_not] at H'
    obtain ⟨⟨hgood,hW⟩,hbad⟩ := H'
    let p := m.estimate n ω
    let d : Fin n→ℝ := fun i ↦ s.obs i ω
    have hp := hgood.2.1
    have hf' := hgood.2.2
    have hd : ∀ i,0≤d i := fun i ↦ (hobs n ω hgood.1.2).1 i |>.le
    have hb0 := fit_endpoint_nonneg hn d hd hp hf'
    have hbig : 2*R<(n:ℝ)*p.2.1 := by
      change 2*R<‖(n:ℝ)*p.2.1‖ at hω
      rwa [Real.norm_eq_abs,abs_of_nonneg (mul_nonneg hnR.le hb0)] at hω
    have hwM : (n:ℝ)*p.2.2≤M := by
      have H' : ‖(n:ℝ)*p.2.2‖≤M₀ := le_of_not_gt hW
      rw [Real.norm_eq_abs,abs_of_nonneg (mul_nonneg hnR.le hp.2.1)] at H'
      exact H'.trans (le_max_right _ _)
    have hcnt : a*R/4≤Twopiece3UniformCounts.count s n (Iic (2*v)) ω := le_of_not_gt hbad
    rw [count_eq,hcut] at hcnt
    have heq : (Finset.univ.filter (fun i : Fin n ↦ s.obs i ω≤R/(n:ℝ))) =
        (Finset.univ.filter (fun i : Fin n ↦ (n:ℝ)*d i≤R)) := by
      ext i; simp only [Finset.mem_filter,Finset.mem_univ,true_and]
      rw [le_div_iff₀ hnR,mul_comm]
    rw [heq] at hcnt
    rcases eq_or_lt_of_le hp.2.1 with h0|hw
    · have hnon : (Finset.univ.filter (fun i : Fin n ↦ (n:ℝ)*d i≤R)).Nonempty := by
        apply Finset.card_pos.mp
        exact_mod_cast (lt_of_lt_of_le (by positivity : 0<a*R/4) hcnt)
      obtain ⟨j,hj⟩ := hnon
      have hj' := (Finset.mem_filter.mp hj).2
      have Hb := mul_le_mul_of_nonneg_left (hp.2.2 h0.symm j) hnR.le
      linarith
    · have hnear' := hnear n ω hn hgood.1.1 p hp hw hf'
      have hAB : p.1≤2*a := by linarith [(abs_lt.mp hnear'.1).2]
      exact not_lt_of_ge (endpoint_upper hn d hp.1 hAB hw hM hR0 hwM (hRM.trans hcnt)
        (finite_edge_nonneg d hd hp hw hf')) hbig
  calc
    _≤P (((H n)ᶜ∪W)∪Bad) := measure_mono hsub
    _≤P (H n)ᶜ+P W+P Bad := (measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _)
    _<η/3+η/3+η/3 := ENNReal.add_lt_add (ENNReal.add_lt_add hHn hMt) (hBad.trans_lt hRp)
    _=η := by
      have H : (3:ℝ≥0∞)*(η/3)=η := ENNReal.mul_div_cancel (by norm_num) (by norm_num)
      have h3 : (1+1+1:ℝ≥0∞)=3 := by norm_num
      calc
        η/3+η/3+η/3=(1+1+1:ℝ≥0∞)*(η/3) := by simp [add_mul]
        _=η := by rw [h3]; exact H

#print axioms endpoint_tight
#print axioms width_tight
end Asymptotics.Disc2BurrGlobalRate
end
