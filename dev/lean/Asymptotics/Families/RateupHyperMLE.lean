module

public import Asymptotics.Families.RateupHyperLAN
import all Asymptotics.Families.RateupHyperLAN
import all Asymptotics.Families.RateupHyperFaceScore
public import Asymptotics.Families.RateupHyperFan
import all Asymptotics.Families.RateupHyperMesh
import all Asymptotics.Families.RateupHyperProjection
public import Asymptotics.Families.RateupMeshTransfer
public import Asymptotics.Face.Halfspace
import all Asymptotics.Families.HypergeometricCells
import all Asymptotics.Lattice.Atom

set_option linter.style.header false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal unitInterval NNReal
namespace Asymptotics.RateupHyperMLE
open RateupHyperMesh RateupHyperLAN RateupHyperFaceScore RateupHyperProjection
open HypergeometricCells (law law_mass)
open UnivariateML.Hypergeometric (mass Compatible)

/-- A probability law together with its actual reported inverse-population
and marked-fraction labels. The binomial face is included in the model. -/
def Represents (m : ℕ) (z : ℝ×ℝ) (Q : ProbabilityMeasure ℕ) : Prop :=
  (∃ p : I,z=((p:ℝ),0) ∧ Q=⟨binomial m p,inferInstance⟩) ∨
  (∃ (N : ℕ) (K d : Fin (N+1)),0<N ∧ d.val=m ∧
    z=((K.val:ℝ)/N,(N:ℝ)⁻¹) ∧ Q=law N K d)

def model (m : ℕ) : Set (ProbabilityMeasure ℕ) := {Q | ∃ z,Represents m z Q}

noncomputable def scaled (p s : ℝ) (z : ℝ×ℝ) := (s*(z.1-p),s*z.2)

theorem represented_feasible {m : ℕ} {p s : ℝ} {z : ℝ×ℝ} {Q : ProbabilityMeasure ℕ}
    (h : Represents m z Q) : scaled p s z∈feasible m p s := by
  rcases h with ⟨a,rfl,rfl⟩|⟨N,K,d,hN,hd,rfl,rfl⟩
  · exact Or.inl ⟨by simp [scaled],a,a.property,rfl⟩
  · right
    refine ⟨N,K.val,by omega,hN,by omega,?_⟩
    simp [scaled,div_eq_mul_inv]

theorem feasible_representation {m : ℕ} {p s : ℝ} {h : ℝ×ℝ} (hh : h∈feasible m p s) :
    ∃ z Q, Represents m z Q ∧ scaled p s z=h := by
  rcases hh with ⟨h0,a,ha,h1⟩|⟨N,K,hm,hN,hK,rfl⟩
  · refine ⟨(a,0),⟨binomial m ⟨a,ha⟩,inferInstance⟩,Or.inl ⟨⟨a,ha⟩,rfl,rfl⟩,?_⟩
    exact Prod.ext h1.symm (by simp [scaled,h0])
  · let K' : Fin (N+1) := ⟨K,by omega⟩
    let d : Fin (N+1) := ⟨m,by omega⟩
    refine ⟨((K:ℝ)/N,(N:ℝ)⁻¹),law N K' d,Or.inr ⟨N,K',d,hN,rfl,rfl,rfl⟩,?_⟩
    simp [scaled,div_eq_mul_inv]

/-- Positive endpoint cells imply that the represented law contains all
cells and the smooth chart log really is its log mass. -/
theorem full_support {m : ℕ} (hm : 2≤m) {z : ℝ×ℝ} {Q : ProbabilityMeasure ℕ}
    (h : Represents m z Q) (h0 : 0<(Q:Measure ℕ).real {0}) (hM : 0<(Q:Measure ℕ).real {m}) :
    ∀ x≤m,0<(Q:Measure ℕ).real {x} ∧ logCell m x z=log ((Q:Measure ℕ).real {x}) := by
  rcases h with ⟨a,rfl,rfl⟩|⟨N,K,d,hN,hd,rfl,rfl⟩
  · have ha : 0<(a:ℝ) := by
      by_contra! hn
      have he : (a:ℝ)=0 := le_antisymm hn a.property.1
      simp [binomial_real_singleton,he,show m≠0 by omega] at hM
    have ha1 : (a:ℝ)<1 := by
      by_contra! hn
      have he : (a:ℝ)=1 := le_antisymm a.property.2 hn
      simp [binomial_real_singleton,he,show m≠0 by omega] at h0
    intro x hx
    change 0<(binomial m a).real {x} ∧ logCell m x (a,0)=log ((binomial m a).real {x})
    rw [binomial_real_singleton]
    exact ⟨mul_pos (mul_pos (by exact_mod_cast Nat.choose_pos hx) (pow_pos ha _)) (pow_pos (sub_pos.mpr ha1) _),
      logCell_face hx ha ha1⟩
  · rw [law_mass,hd,HypergeometricCells.mass_pos_iff] at h0 hM
    have hK : m≤K.val := hM.2.2.1
    have hNK : m≤N-K.val := by have H := h0.2.2.2.2; omega
    intro x hx
    rw [law_mass,hd]
    refine ⟨(HypergeometricCells.mass_pos_iff _ _ _ _).mpr ?_,logCell_finite hx (by omega) (by omega) hN (by omega) (by omega)⟩
    unfold Compatible
    omega

theorem recover_labels {m : ℕ} (hm : 2≤m) {z : ℝ×ℝ} {Q : ProbabilityMeasure ℕ}
    (h : Represents m z Q) (h0 : 0<(Q:Measure ℕ).real {0}) (hM : 0<(Q:Measure ℕ).real {m}) :
    let y := HyperFaceRecoveryChart.cellOdds m ((Q:Measure ℕ).real {0},
      (Q:Measure ℕ).real {1},(Q:Measure ℕ).real {2})
    (HyperFaceRecoveryChart.markedFraction m y.1 y.2,
      HyperFaceRecoveryChart.invPopulation m y.1 y.2)=z := by
  rcases h with ⟨a,rfl,rfl⟩|⟨N,K,d,hN,hd,rfl,rfl⟩
  · have ha : 0<(a:ℝ) := by
      by_contra! hn
      have he : (a:ℝ)=0 := le_antisymm hn a.property.1
      simp [binomial_real_singleton,he,show m≠0 by omega] at hM
    have ha1 : (a:ℝ)<1 := by
      by_contra! hn
      have he : (a:ℝ)=1 := le_antisymm a.property.2 hn
      simp [binomial_real_singleton,he,show m≠0 by omega] at h0
    dsimp only [ProbabilityMeasure.coe_mk]
    rw [HyperFaceRecoveryChart.binomial_odds hm a ⟨ha,ha1⟩]
    exact Prod.ext (HyperFaceRecoveryChart.recovery_binomial a ⟨ha,ha1⟩).2
      (HyperFaceRecoveryChart.recovery_binomial a ⟨ha,ha1⟩).1
  · rw [law_mass,hd,HypergeometricCells.mass_pos_iff] at h0 hM
    have hK : m≤K.val := hM.2.2.1
    have hNK : m≤N-K.val := by have H := h0.2.2.2.2; omega
    dsimp only
    simp_rw [law_mass,hd]
    obtain ⟨h1,h2⟩ := HyperFaceRecoveryChart.physical_recovery (K:=K.val) (N:=N) hm (by omega) (by omega)
    exact Prod.ext h2 h1

theorem local_full_support {m : ℕ} {p s R : ℝ} (hp : 0<p) (hp1 : p<1) (hs : 0<s)
    (hR : (m+1)*R/s<min p (1-p)) {z : ℝ×ℝ} {Q : ProbabilityMeasure ℕ}
    (h : Represents m z Q) (hz : ‖scaled p s z‖≤R) :
    0<(Q:Measure ℕ).real {0} ∧ 0<(Q:Measure ℕ).real {m} := by
  have hr : |z.1-p|≤R/s := by
    have H : |s*(z.1-p)|≤R := (show |(scaled p s z).1|≤‖scaled p s z‖ by
      rw [Prod.norm_def,Real.norm_eq_abs]; exact le_max_left _ _).trans hz
    rw [abs_mul,abs_of_pos hs] at H
    exact (le_div_iff₀ hs).mpr (by linarith)
  have ht : |z.2|≤R/s := by
    have H : |s*z.2|≤R := (show |(scaled p s z).2|≤‖scaled p s z‖ by
      rw [Prod.norm_def,Real.norm_eq_abs]; exact le_max_right _ _).trans hz
    rw [abs_mul,abs_of_pos hs] at H
    exact (le_div_iff₀ hs).mpr (by linarith)
  have hR0 : 0≤R/s := (abs_nonneg _).trans hr
  have hP : (m:ℝ)*(R/s)<z.1 := by
    have H := hR.trans_le (min_le_left _ _)
    rw [mul_div_assoc,add_mul,one_mul] at H
    linarith [(abs_le.mp hr).1]
  have hQ : (m:ℝ)*(R/s)<1-z.1 := by
    have H := hR.trans_le (min_le_right _ _)
    rw [mul_div_assoc,add_mul,one_mul] at H
    linarith [(abs_le.mp hr).2]
  rcases h with ⟨a,rfl,rfl⟩|⟨N,K,d,hN,hd,rfl,rfl⟩
  · have ha : 0<(a:ℝ) := (mul_nonneg (Nat.cast_nonneg _) hR0).trans_lt hP
    have ha1 : 0<1-(a:ℝ) := (mul_nonneg (Nat.cast_nonneg _) hR0).trans_lt hQ
    simp only [ProbabilityMeasure.coe_mk,binomial_real_singleton]
    constructor
    · exact mul_pos (mul_pos (by simp) (pow_pos ha _)) (pow_pos ha1 _)
    · exact mul_pos (mul_pos (by simp) (pow_pos ha _)) (pow_pos ha1 _)
  · have hNr : 0<(N:ℝ) := by positivity
    have ht' : (N:ℝ)⁻¹≤R/s := by simpa [abs_of_nonneg (inv_nonneg.mpr hNr.le)] using ht
    have hK : (m:ℝ)<(K.val:ℝ) := by
      have H := (mul_le_mul_of_nonneg_left ht' (Nat.cast_nonneg m)).trans_lt hP
      change (m:ℝ)*(N:ℝ)⁻¹<(K.val:ℝ)/N at H
      have H' := mul_lt_mul_of_pos_right H hNr
      field_simp [hNr.ne'] at H'
      exact H'
    have hNK : (m:ℝ)<(N:ℝ)-(K.val:ℝ) := by
      have H := (mul_le_mul_of_nonneg_left ht' (Nat.cast_nonneg m)).trans_lt hQ
      change (m:ℝ)*(N:ℝ)⁻¹<1-(K.val:ℝ)/N at H
      have H' := mul_lt_mul_of_pos_right H hNr
      field_simp [hNr.ne'] at H'
      linarith
    rw [law_mass,law_mass,hd,HypergeometricCells.mass_pos_iff,HypergeometricCells.mass_pos_iff]
    have hK' : m<K.val := by exact_mod_cast hK
    have hNK' : m+K.val<N := by exact_mod_cast (show (m:ℝ)+(K.val:ℝ)<N by linarith)
    unfold Compatible
    omega

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem truth_mem (m : ℕ) (p : I) :
    (⟨binomial m p,inferInstance⟩:ProbabilityMeasure ℕ)∈model m :=
  ⟨(p,0),Or.inl ⟨p,rfl,rfl⟩⟩

theorem positive_cell_from_rate {c : ℝ} (hc : 0<c) (f : ℕ→Ω→ℝ)
    (h : BoundedInProbability P (rootNError f c)) :
    Tendsto (fun n ↦ P {w | ¬0<f n w}) atTop (𝓝 0) := by
  refine tendsto_order.2 ⟨fun _ ha ↦ Eventually.of_forall fun _ ↦ ha.trans_le bot_le,?_⟩
  intro η hη
  obtain ⟨R,hR,hRt⟩ := h η hη
  have hs : Tendsto (fun n : ℕ ↦ sqrt (n:ℝ)) atTop atTop :=
    tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  filter_upwards [hRt,hs.eventually (eventually_gt_atTop (R/c))] with n hn hn'
  refine (measure_mono (t:={w | R<‖rootNError f c n w‖}) ?_).trans_lt hn
  intro w hw
  have H : R<sqrt (n:ℝ)*c := (div_lt_iff₀ hc).mp hn'
  change R<‖rootNError f c n w‖
  unfold rootNError
  rw [smul_eq_mul,Real.norm_eq_abs,abs_mul,abs_of_nonneg (sqrt_nonneg _)]
  have hh : c≤|f n w-c| := by exact (show c≤ -(f n w-c) by linarith [le_of_not_gt hw]).trans (neg_le_abs _)
  exact H.trans_le (mul_le_mul_of_nonneg_left hh (sqrt_nonneg _))

theorem endpoint_positive {m : ℕ} {p : I} (hp : 0<(p:ℝ)) (hp1 : (p:ℝ)<1)
    (sample : IIDSample P (binomial m p)) (fit : ℕ→Ω→ProbabilityMeasure ℕ)
    (hfit : Tendsto (fun n ↦ P {w | ¬IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ sample.obs i w))
      (model m) (fit n w)}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {w | ¬(0<(fit n w:Measure ℕ).real {0} ∧ 0<(fit n w:Measure ℕ).real {m})})
      atTop (𝓝 0) := by
  have H (k : ℕ) (hk : k≤m) := FiniteSupportCompetitiveRate.binomial_cell_tight m p ⟨hp,hp1⟩
    sample (model m) (truth_mem m p) fit hfit hk
  have hpos (k : ℕ) (hk : k≤m) : 0<(binomial m p).real {k} := by
    rw [binomial_real_singleton]
    exact mul_pos (mul_pos (by exact_mod_cast Nat.choose_pos hk) (pow_pos hp _)) (pow_pos (sub_pos.mpr hp1) _)
  have h0 := positive_cell_from_rate (hpos 0 (by omega)) _ (H 0 (by omega))
  have hM := positive_cell_from_rate (hpos m le_rfl) _ (H m le_rfl)
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (show Tendsto (fun n ↦ P {w | ¬0<(fit n w:Measure ℕ).real {0}} +
      P {w | ¬0<(fit n w:Measure ℕ).real {m}}) atTop (𝓝 0) from by rw [← add_zero (0:ℝ≥0∞)]; exact h0.add hM)
    (Eventually.of_forall fun _ ↦ bot_le)
  exact Eventually.of_forall fun n ↦ (measure_mono (by intro w hw; exact not_and_or.mp hw)).trans (measure_union_le _ _)

/-- Root-n tightness of the actual integer labels (including the
infinite-population label) follows from three-cell recovery. -/
theorem labels_tight {m : ℕ} (hm : 2≤m) {p : I} (hp : 0<(p:ℝ)) (hp1 : (p:ℝ)<1)
    (sample : IIDSample P (binomial m p)) (fit : ℕ→Ω→ProbabilityMeasure ℕ)
    (a : EstimatorSequence Ω (ℝ×ℝ)) (ha : ∀ n w,Represents m (a.estimate n w) (fit n w))
    (hfit : Tendsto (fun n ↦ P {w | ¬IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ sample.obs i w))
      (model m) (fit n w)}) atTop (𝓝 0)) :
    BoundedInProbability P (fun n w ↦ scaled p (sqrt (n:ℝ)) (a.estimate n w)) := by
  let y (n : ℕ) (w : Ω) := HyperFaceRecoveryChart.cellOdds m ((fit n w:Measure ℕ).real {0},
      (fit n w:Measure ℕ).real {1},(fit n w:Measure ℕ).real {2})
  let b (n : ℕ) (w : Ω) := (HyperFaceRecoveryChart.markedFraction m (y n w).1 (y n w).2,
      HyperFaceRecoveryChart.invPopulation m (y n w).1 (y n w).2)
  have H := HyperFaceRecoveryChart.recovered_chart_rate hm p ⟨hp,hp1⟩ sample (model m) (truth_mem m p) fit hfit
  have ht : BoundedInProbability P (rootNError b ((p:ℝ),0)) := HyperFaceRecoveryChart.pair_tight H.2 H.1
  have hpos := endpoint_positive hp hp1 sample fit hfit
  intro η hη
  have hη2 : 0<η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  obtain ⟨R,hR,hRt⟩ := ht (η/2) hη2
  refine ⟨R,hR,?_⟩
  filter_upwards [hRt,hpos.eventually (Iio_mem_nhds hη2)] with n hn hn'
  have hsub : {w | R<‖scaled p (sqrt (n:ℝ)) (a.estimate n w)‖}⊆
      {w | R<‖rootNError b ((p:ℝ),0) n w‖} ∪
      {w | ¬(0<(fit n w:Measure ℕ).real {0} ∧ 0<(fit n w:Measure ℕ).real {m})} := by
    intro w hw
    by_cases h : 0<(fit n w:Measure ℕ).real {0} ∧ 0<(fit n w:Measure ℕ).real {m}
    · left
      have he : b n w=a.estimate n w := recover_labels hm (ha n w) h.1 h.2
      change R<‖rootNError b ((p:ℝ),0) n w‖
      unfold rootNError
      rw [he]
      have he' : sqrt (n:ℝ) • (a.estimate n w-((p:ℝ),0))=scaled p (sqrt (n:ℝ)) (a.estimate n w) := by
        ext <;> simp [scaled,smul_eq_mul]
      rw [he']
      exact hw
    · exact Or.inr h
  calc
    _≤P (_∪_) := measure_mono hsub
    _≤_ := measure_union_le _ _
    _<η/2+η/2 := ENNReal.add_lt_add hn hn'
    _=η := ENNReal.add_halves η

theorem localContrast_eq {m : ℕ} (hm : 2≤m) {p : I}
    (sample : IIDSample P (binomial m p)) (n : ℕ) (hn : 0<n) (w : Ω) (hw : ∀ i,sample.obs i w≤m)
    {z : ℝ×ℝ} {Q : ProbabilityMeasure ℕ} (hrep : Represents m z Q)
    (h0 : 0<(Q:Measure ℕ).real {0}) (hM : 0<(Q:Measure ℕ).real {m}) :
    localContrast sample n w (scaled p (sqrt (n:ℝ)) z)=
      log (Lattice.massLikelihood (fun i : Fin n ↦ sample.obs i w) Q)-
      ∑ i∈Finset.range n,logCell m (sample.obs i w) (p,0) := by
  have hs : 0<sqrt (n:ℝ) := sqrt_pos_of_pos (by exact_mod_cast hn)
  have he : ((p:ℝ)+(scaled (p:ℝ) (sqrt (n:ℝ)) z).1/sqrt (n:ℝ),
      (scaled (p:ℝ) (sqrt (n:ℝ)) z).2/sqrt (n:ℝ))=z := by
    ext <;> simp [scaled,hs.ne']
  unfold localContrast
  rw [Finset.sum_sub_distrib]
  simp_rw [he,fun i ↦ (full_support hm hrep h0 hM _ (hw i)).2]
  unfold Lattice.massLikelihood
  rw [log_prod (fun (i : Fin n) _ ↦ (full_support hm hrep h0 hM _ (hw i)).1.ne'),
    Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ log ((Q:Measure ℕ).real {sample.obs i w}))]

theorem local_maximizes {m : ℕ} (hm : 2≤m) {p : I} (hp : 0<(p:ℝ)) (hp1 : (p:ℝ)<1)
    (sample : IIDSample P (binomial m p)) (n : ℕ) (hn : 0<n) (w : Ω) (hw : ∀ i,sample.obs i w≤m)
    {z : ℝ×ℝ} {Q : ProbabilityMeasure ℕ} (hrep : Represents m z Q)
    (h0 : 0<(Q:Measure ℕ).real {0}) (hM : 0<(Q:Measure ℕ).real {m})
    (hfit : IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ sample.obs i w)) (model m) Q)
    {R : ℝ} (hR : (m+1)*R/sqrt (n:ℝ)<min (p:ℝ) (1-p)) :
    ∀ h∈feasible m p (sqrt (n:ℝ)),‖h‖≤R →
      localContrast sample n w h≤localContrast sample n w (scaled p (sqrt (n:ℝ)) z) := by
  intro h hh hhn
  obtain ⟨z',Q',hr,he⟩ := feasible_representation hh
  have hpos := local_full_support hp hp1 (sqrt_pos_of_pos (by exact_mod_cast hn)) hR hr (by rwa [he])
  rw [← he,localContrast_eq hm sample n hn w hw hr hpos.1 hpos.2,
    localContrast_eq hm sample n hn w hw hrep h0 hM]
  apply sub_le_sub_right
  apply log_le_log
  · unfold Lattice.massLikelihood
    exact Finset.prod_pos fun i _ ↦ (full_support hm hr hpos.1 hpos.2 _ (hw i)).1
  · exact hfit ⟨z',hr⟩

theorem null_eventually_failure {E : ℕ→Set Ω} (hE : ∀ n,NullMeasurableSet (E n) P)
    (h : ∀ᵐ w ∂P,∀ᶠ n in atTop,w∉E n) :
    Tendsto (fun n ↦ P (E n)) atTop (𝓝 0) := by
  let S (n : ℕ) := ⋃ k : ℕ, ⋃ (_ : n≤k),E k
  have hS (n : ℕ) : NullMeasurableSet (S n) P := NullMeasurableSet.iUnion fun k ↦
    NullMeasurableSet.iUnion fun _ ↦ hE k
  have hanti : Antitone S := by
    intro n k hnk w hw
    obtain ⟨j,hj,hw⟩ := mem_iUnion₂.mp hw
    exact mem_iUnion₂.mpr ⟨j,hnk.trans hj,hw⟩
  have hnull : P (⋂ n,S n)=0 := by
    have he : (⋂ n,S n)={w | ¬w∉⋂ n,S n} := by ext w; simp
    rw [he,← ae_iff]
    filter_upwards [h] with w hw
    obtain ⟨n,hn⟩ := eventually_atTop.mp hw
    intro hbad
    obtain ⟨k,hk,hw'⟩ := mem_iUnion₂.mp (mem_iInter.mp hbad n)
    exact hn k hk hw'
  have ht := tendsto_measure_iInter_atTop hS hanti ⟨0,measure_ne_top _ _⟩
  rw [hnull] at ht
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds ht
    (Eventually.of_forall fun _ ↦ bot_le)
  exact Eventually.of_forall fun n ↦ measure_mono (fun w hw ↦ mem_iUnion₂.mpr ⟨n,le_rfl,hw⟩)

theorem uniform_LAN_prob {m : ℕ} {p : I} (hp : 0<(p:ℝ)) (hp1 : (p:ℝ)<1)
    (sample : IIDSample P (binomial m p)) {R ε : ℝ} (hR : 0<R) (hε : 0<ε) :
    Tendsto (fun n ↦ P {w | ∃ h : ℝ×ℝ,‖h‖≤R ∧ ε ≤ |localContrast sample n w h-localQuad sample n w h|})
      atTop (𝓝 0) := by
  apply null_eventually_failure
  · intro n
    let data (w : Ω) := fun i : Fin n ↦ sample.obs i w
    have hdata : AEMeasurable data P := AEMeasurable.of_eval fun i ↦ (sample.law i).aemeasurable
    let S : Set (Fin n→ℕ) := {x | ∃ h : ℝ×ℝ,‖h‖≤R ∧ ε ≤ |(∑ i : Fin n, (logCell m (x i) (p+h.1/sqrt (n:ℝ),h.2/sqrt (n:ℝ))-logCell m (x i) (p,0)))-
        (((sqrt (n:ℝ))⁻¹*∑ i : Fin n, scoreP m p (x i))*h.1+((sqrt (n:ℝ))⁻¹*∑ i : Fin n, scoreT m p (x i))*h.2-
          (infoP m p*h.1^2+infoT m*h.2^2)/2)|}
    have he : {w | ∃ h : ℝ×ℝ,‖h‖≤R ∧ ε ≤ |localContrast sample n w h-localQuad sample n w h|}
        = data ⁻¹' S := by
      ext w
      simp only [S,data,mem_preimage,mem_setOf_eq,localContrast,localQuad,partialScore]
      simp_rw [← Fin.sum_univ_eq_sum_range]
    rw [he]
    exact hdata.nullMeasurableSet_preimage (MeasurableSet.of_discrete)
  · filter_upwards [uniform_LAN hp hp1 sample] with w hw
    filter_upwards [hw R hR ε hε] with n hn
    rintro ⟨h,hh,he⟩
    exact (not_le_of_gt (hn h hh)) he

noncomputable def center {m : ℕ} {p : I} (sample : IIDSample P (binomial m p)) (n : ℕ) (w : Ω) :=
  ((partialScore sample n w).1/infoP m p,(partialScore sample n w).2/infoT m)

theorem loss_quad {m : ℕ} (hm : 2≤m) {p : I} (hp : 0<(p:ℝ)) (hp1 : (p:ℝ)<1)
    (sample : IIDSample P (binomial m p)) (n : ℕ) (w : Ω) (h : ℝ×ℝ) :
    loss (infoP m p) (infoT m) (center sample n w) h =
      loss (infoP m p) (infoT m) (center sample n w) 0-2*localQuad sample n w h := by
  unfold loss center localQuad
  simp only [Prod.fst_zero,Prod.snd_zero,zero_sub,neg_sq]
  field_simp [(infoP_pos hm hp hp1).ne',(infoT_pos hm).ne']
  ring

/-- Actual integer-label MLEs are approximate minimizers of the
information quadratic on all fixed feasible chart windows. -/
theorem approximate_mesh_fit {m : ℕ} (hm : 2≤m) {p : I} (hp : 0<(p:ℝ)) (hp1 : (p:ℝ)<1)
    (sample : IIDSample P (binomial m p)) (fit : ℕ→Ω→ProbabilityMeasure ℕ)
    (a : EstimatorSequence Ω (ℝ×ℝ)) (ha : ∀ n w,Represents m (a.estimate n w) (fit n w))
    (hfit : Tendsto (fun n ↦ P {w | ¬IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ sample.obs i w))
      (model m) (fit n w)}) atTop (𝓝 0)) :
    let D (n : ℕ) := feasible m p (sqrt (n:ℝ))
    let X (n : ℕ) (w : Ω) := scaled p (sqrt (n:ℝ)) (a.estimate n w)
    ∀ S>0,∀ ε>0,Tendsto (fun n ↦ P {w | ¬(X n w∈D n ∧
      ∀ v∈D n,‖v‖≤S → loss (infoP m p) (infoT m) (center sample n w) (X n w)≤
        loss (infoP m p) (infoT m) (center sample n w) v+ε)}) atTop (𝓝 0) := by
  dsimp only
  intro S hS ε hε
  let D (n : ℕ) := feasible m p (sqrt (n:ℝ))
  let X (n : ℕ) (w : Ω) := scaled p (sqrt (n:ℝ)) (a.estimate n w)
  have htight := labels_tight hm hp hp1 sample fit a ha hfit
  have hpos := endpoint_positive hp hp1 sample fit hfit
  refine tendsto_order.2 ⟨fun _ h ↦ Eventually.of_forall fun _ ↦ h.trans_le bot_le,?_⟩
  intro η hη
  have hη2 : 0<η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  obtain ⟨R,hR,hRt⟩ := htight (η/2) hη2
  let T := max R S+1
  have hT : 0<T := by dsimp [T]; linarith [le_max_left R S]
  have hlan := uniform_LAN_prob hp hp1 sample hT (show 0<ε/4 by positivity)
  let E₁ (n : ℕ) := {w | ¬IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ sample.obs i w)) (model m) (fit n w)}
  let E₂ (n : ℕ) := {w | ¬(0<(fit n w:Measure ℕ).real {0} ∧ 0<(fit n w:Measure ℕ).real {m})}
  let E₃ (n : ℕ) := {w | ∃ h : ℝ×ℝ,‖h‖≤T ∧ ε/4 ≤ |localContrast sample n w h-localQuad sample n w h|}
  have hE : Tendsto (fun n ↦ P (E₁ n)+P (E₂ n)+P (E₃ n)) atTop (𝓝 0) := by
    simpa only [zero_add] using (hfit.add hpos).add hlan
  have hs : Tendsto (fun n : ℕ ↦ (m+1)*S/sqrt (n:ℝ)) atTop (𝓝 0) := by
    have H := tendsto_inv_atTop_zero.comp (tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
    simpa [div_eq_mul_inv] using H.const_mul ((m+1)*S)
  filter_upwards [eventually_gt_atTop (0:ℕ),hRt,hE.eventually (Iio_mem_nhds hη2),
    hs.eventually (Iio_mem_nhds (lt_min hp (sub_pos.mpr hp1)))] with n hn htail hbad hsmall
  have H : P ({w | R<‖X n w‖}∪((E₁ n∪E₂ n)∪E₃ n))<η := by
    calc
      _ ≤ P {w | R<‖X n w‖}+(P (E₁ n)+P (E₂ n)+P (E₃ n)) := by
        refine (measure_union_le _ _).trans (add_le_add_right ?_ _)
        exact (measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _)
      _ < η/2+η/2 := ENNReal.add_lt_add htail hbad
      _ = η := ENNReal.add_halves η
  refine lt_of_le_of_lt (measure_mono_ae ?_) H
  filter_upwards [obs_support sample] with w hw
  intro hfail
  by_contra hnot
  simp only [mem_union,mem_setOf_eq,not_or,not_lt] at hnot
  have hwfit : IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ sample.obs i w)) (model m) (fit n w) :=
    not_not.mp hnot.2.1.1
  have hwpos : 0<(fit n w:Measure ℕ).real {0} ∧ 0<(fit n w:Measure ℕ).real {m} :=
    not_not.mp hnot.2.1.2
  have hlocal := local_maximizes hm hp hp1 sample n hn w hw (ha n w) hwpos.1 hwpos.2 hwfit hsmall
  have hlan' (h : ℝ×ℝ) (hh : ‖h‖≤T) :
      |localContrast sample n w h-localQuad sample n w h|<ε/4 :=
    lt_of_not_ge (fun he ↦ hnot.2.2 ⟨h,hh,he⟩)
  apply hfail
  refine ⟨represented_feasible (ha n w),?_⟩
  intro v hv hvs
  have H := hlocal v hv hvs
  have H₁ := abs_lt.mp (hlan' v (hvs.trans (by dsimp [T]; linarith [le_max_right R S])))
  have H₂ := abs_lt.mp (hlan' (X n w) (hnot.1.trans (by dsimp [T]; linarith [le_max_left R S])))
  change loss (infoP m p) (infoT m) (center sample n w) (X n w)≤loss (infoP m p) (infoT m) (center sample n w) v+ε
  rw [loss_quad hm hp hp1 sample n w (X n w),loss_quad hm hp hp1 sample n w v]
  change localContrast sample n w v≤localContrast sample n w (X n w) at H
  linarith

/-- Irrational binomial face: the integer chart fills the half-plane
and the fitted inverse population has the Chernoff positive-part law. -/
theorem irrational_mle_limit {m : ℕ} (hm : 2≤m) {p : I}
    (hp : 0<(p:ℝ)) (hp1 : (p:ℝ)<1) (hirr : Irrational (p:ℝ))
    (sample : IIDSample P (binomial m p)) (fit : ℕ→Ω→ProbabilityMeasure ℕ)
    (a : EstimatorSequence Ω (ℝ×ℝ)) (ha : ∀ n w,Represents m (a.estimate n w) (fit n w))
    (hfit : Tendsto (fun n ↦ P {w | ¬IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ sample.obs i w))
      (model m) (fit n w)}) atTop (𝓝 0)) :
    TendstoInDistribution (fun (n : ℕ) w ↦ scaled p (sqrt (n:ℝ)) (a.estimate n w)) atTop
      (fun z : ℝ×ℝ ↦ (z.1,max 0 z.2)) (fun _ ↦ P)
      ((gaussianReal 0 (1/infoP m p).toNNReal).prod (gaussianReal 0 (1/infoT m).toNNReal)) := by
  obtain ⟨hC,hD,hrec⟩ := irrational_mesh m hp hp1 hirr
  have hs : Tendsto (fun n : ℕ ↦ sqrt (n:ℝ)) atTop atTop :=
    tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  apply RateupMeshTransfer.mesh_limit hC (fun n ↦ feasible m p (sqrt (n:ℝ)))
    (hs.eventually (eventually_gt_atTop (0:ℝ)) |>.mono fun s h ↦ hD _ h)
    (fun y hy ε hε ↦ hs.eventually (hrec y hy ε hε))
    (loss_continuous (infoP m p) (infoT m)) (center sample) _
    (score_CLT hm hp hp1 sample)
  · intro n
    exact (((continuous_const.mul ((continuous_fst.sub continuous_const))).prodMk
      (continuous_const.mul continuous_snd)).measurable.comp (a.measurable_estimate n)).aemeasurable
  · exact labels_tight hm hp hp1 sample fit a ha hfit
  · exact approximate_mesh_fit hm hp hp1 sample fit a ha hfit
  · exact (continuous_fst.prodMk (continuous_const.max continuous_snd)).measurable
  · exact ae_of_all _ fun z x hx hmin ↦
      ((halfPlane_projection (infoP_pos hm hp hp1) (infoT_pos hm) z).2 x hx).2
        (le_antisymm ((halfPlane_projection (infoP_pos hm hp hp1) (infoT_pos hm) z).2 x hx).1
          (hmin _ (halfPlane_projection (infoP_pos hm hp hp1) (infoT_pos hm) z).1))

/-- Rational binomial face: the limit is the unique Gaussian
information projection on the closed integer-slope fan (a.s.). -/
theorem rational_mle_limit {m : ℕ} (hm : 2≤m) {p : I}
    (hp : 0<(p:ℝ)) (hp1 : (p:ℝ)<1) (r q : ℕ) (hr : 0<r) (hrq : r<q)
    (hc : Nat.Coprime r q) (hpq : (p:ℝ)=(r:ℝ)/q)
    (sample : IIDSample P (binomial m p)) (fit : ℕ→Ω→ProbabilityMeasure ℕ)
    (a : EstimatorSequence Ω (ℝ×ℝ)) (ha : ∀ n w,Represents m (a.estimate n w) (fit n w))
    (hfit : Tendsto (fun n ↦ P {w | ¬IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ sample.obs i w))
      (model m) (fit n w)}) atTop (𝓝 0)) :
    ∃ b : (ℝ×ℝ)→(ℝ×ℝ),Measurable b ∧
      (∀ z,b z∈HyperRationalMesh.raySet q ∧
        ∀ h∈HyperRationalMesh.raySet q,loss (infoP m p) (infoT m) z (b z)≤loss (infoP m p) (infoT m) z h) ∧
      TendstoInDistribution (fun (n : ℕ) w ↦ scaled p (sqrt (n:ℝ)) (a.estimate n w)) atTop b (fun _ ↦ P)
        ((gaussianReal 0 (1/infoP m p).toNNReal).prod (gaussianReal 0 (1/infoT m).toNNReal)) := by
  have hq : 0<q := by omega
  have hA := infoP_pos hm hp hp1
  have hB := infoT_pos hm
  obtain ⟨b,hb,hbm⟩ := RateupHyperFan.measurable_fan_projection hA hB hq
  refine ⟨b,hb,hbm,?_⟩
  obtain ⟨hC,hD,hrec⟩ := rational_mesh m r q hr hrq hc
  rw [← hpq] at hD hrec
  have hs : Tendsto (fun n : ℕ ↦ sqrt (n:ℝ)) atTop atTop :=
    tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  apply RateupMeshTransfer.mesh_limit hC (fun n ↦ feasible m p (sqrt (n:ℝ)))
    (hs.eventually (eventually_gt_atTop (0:ℝ)) |>.mono fun s h ↦ hD _ h)
    (fun y hy ε hε ↦ hs.eventually (hrec y hy ε hε))
    (loss_continuous (infoP m p) (infoT m)) (center sample) _
    (score_CLT hm hp hp1 sample)
  · intro n
    exact (((continuous_const.mul ((continuous_fst.sub continuous_const))).prodMk
      (continuous_const.mul continuous_snd)).measurable.comp (a.measurable_estimate n)).aemeasurable
  · exact labels_tight hm hp hp1 sample fit a ha hfit
  · exact approximate_mesh_fit hm hp hp1 sample fit a ha hfit
  · exact hb
  · have hU : (1/infoP m p).toNNReal≠0 := by exact ne_of_gt (Real.toNNReal_pos.mpr (by positivity))
    have hV : (1/infoT m).toNNReal≠0 := by exact ne_of_gt (Real.toNNReal_pos.mpr (by positivity))
    filter_upwards [RateupHyperFan.unique_fan_ae hA hB hq hU hV] with z hz x hx hxmin
    exact hz x (b z) hx (hbm z).1 hxmin (hbm z).2

/-- The atom of the limiting inverse-population coordinate is exactly
one half (the rest has the positive Gaussian density). -/
theorem chernoff_atom {V : ℝ≥0} (hV : V≠0) :
    (gaussianReal 0 V).map (fun z : ℝ ↦ max 0 z) {0}=1/2 := by
  have hmeas : Measurable (fun z : ℝ ↦ max 0 z) := (continuous_const.max continuous_id).measurable
  rw [Measure.map_apply hmeas (measurableSet_singleton _)]
  have he : (fun z : ℝ ↦ max 0 z) ⁻¹' {0}=Iic 0 := by
    ext z
    simp only [mem_preimage,mem_singleton_iff,mem_Iic]
    exact ⟨fun h ↦ h ▸ le_max_right 0 z, max_eq_left⟩
  rw [he,Face.gaussian_half_nonpositive V hV]

end Asymptotics.RateupHyperMLE
end
