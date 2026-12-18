module
public import Asymptotics.Families.Rate2JointGrid
public import Asymptotics.Families.Rate2SoftminStability
import all Asymptotics.Endpoint.PowerBeta
import all Asymptotics.Edge.PoissonWindow
import all Asymptotics.Families.Rate2SoftminStability

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal
namespace Asymptotics.Rate2JointHardWindow
open Rate2JointGrid Threshold Endpoint Rate2SoftminStability

/-- A sentinel at the truncation radius guarantees nonemptiness. The
clipped hard extremum is meaningful even when no mark lies in the window. -/
noncomputable def cappedMin {J : Type*} [Fintype J] (M : ℝ) (y : J→ℝ) :=
  firstMark (fun i : Option J ↦ i.elim M y)

theorem cappedMin_le_cap {J : Type*} [Fintype J] (M : ℝ) (y : J→ℝ) :
    cappedMin M y≤M := firstMark_le _ none

theorem cappedMin_le_mark {J : Type*} [Fintype J] (M : ℝ) (y : J→ℝ) (i : J) :
    cappedMin M y≤y i := firstMark_le _ (some i)

noncomputable def occupied {m : ℕ} (k : Fin m→ℕ) : Finset ℕ :=
  insert m ((Finset.univ.filter (fun j : Fin m ↦ 0<k j)).image Fin.val)

noncomputable def firstCell {m : ℕ} (k : Fin m→ℕ) : ℕ :=
  (occupied k).min' (by exact ⟨m,Finset.mem_insert_self _ _⟩)

noncomputable def gridMin {m : ℕ} (h : ℝ) (k : Fin m→ℕ) : ℝ :=
  min (m*h) (((firstCell k:ℝ)+1)*h)

theorem firstCell_le {m : ℕ} (k : Fin m→ℕ) : firstCell k≤m :=
  Finset.min'_le _ _ (Finset.mem_insert_self _ _)

theorem firstCell_mem {m : ℕ} (k : Fin m→ℕ) : firstCell k∈occupied k :=
  Finset.min'_mem _ _

theorem gridMin_approx {J : Type*} [Fintype J] (y : J→ℝ)
    (hy : ∀ i,0<y i) {m : ℕ} {h : ℝ} (hh : 0<h)
    (k : Fin m→ℕ)
    (hk : ∀ j : Fin m, k j=(Finset.univ.filter (fun i : J ↦
      y i∈Ioc ((j.val:ℝ)*h) (((j.val:ℝ)+1)*h))).card) :
    |cappedMin (m*h) y-gridMin h k|≤h := by
  classical
  let K := firstCell k
  have hKm : K≤m := firstCell_le k
  have hnone (j : ℕ) (hj : j<K) (i : J) :
      y i∉Ioc ((j:ℝ)*h) (((j:ℝ)+1)*h) := by
    intro hi
    let j' : Fin m := ⟨j,hj.trans_le hKm⟩
    have hpos : 0<k j' := by
      rw [hk]
      exact Finset.card_pos.mpr ⟨i,Finset.mem_filter.mpr ⟨Finset.mem_univ i,hi⟩⟩
    have hmem : j∈occupied k := Finset.mem_insert_of_mem
      (Finset.mem_image.mpr ⟨j',Finset.mem_filter.mpr ⟨Finset.mem_univ _,hpos⟩,rfl⟩)
    exact (not_le_of_gt hj) (Finset.min'_le _ _ hmem)
  have hlow (i : J) : (K:ℝ)*h≤y i := by
    by_contra! hb
    have hz : y i/h∈Ioc (0:ℝ) (K:ℝ) :=
      ⟨div_pos (hy i) hh,((div_lt_iff₀ hh).2 hb).le⟩
    have H := indicator_integer_boxes K (fun _ : ℝ ↦ (1:ℝ)) (y i/h)
    rw [indicator_of_mem hz] at H
    have H' : ∀ j∈Finset.range K,(Ioc (j:ℝ) ((j:ℝ)+1)).indicator
        (fun _ : ℝ ↦ (1:ℝ)) (y i/h)=0 := by
      intro j hj
      apply indicator_of_notMem
      intro hj'
      exact hnone j (Finset.mem_range.mp hj) i
        ⟨(lt_div_iff₀ hh).1 hj'.1,(div_le_iff₀ hh).1 hj'.2⟩
    rw [Finset.sum_eq_zero H'] at H
    norm_num at H
  have hlow' : (K:ℝ)*h≤cappedMin (m*h) y := by
    unfold cappedMin firstMark
    apply Finset.le_inf'
    intro i _
    cases i with
    | none => exact mul_le_mul_of_nonneg_right (by exact_mod_cast hKm) hh.le
    | some i => exact hlow i
  by_cases he : K=m
  · have hmin : cappedMin (m*h) y=m*h := by
      exact le_antisymm (cappedMin_le_cap _ _) (by simpa [he] using hlow')
    unfold gridMin
    change |cappedMin (m*h) y-min (m*h) (((K:ℝ)+1)*h)|≤h
    rw [hmin,he,min_eq_left (by nlinarith),sub_self,abs_zero]
    exact hh.le
  · have hKlt : K<m := lt_of_le_of_ne hKm he
    have hmem := firstCell_mem k
    change K∈insert m _ at hmem
    have hmem' := Finset.mem_of_mem_insert_of_ne hmem he
    obtain ⟨j,hj,hjK⟩ := Finset.mem_image.mp hmem'
    have hpos : 0<k j := (Finset.mem_filter.mp hj).2
    rw [hk] at hpos
    obtain ⟨i,hi⟩ := Finset.card_pos.mp hpos
    have hcell := (Finset.mem_filter.mp hi).2
    rw [hjK] at hcell
    have hupper : cappedMin (m*h) y≤((K:ℝ)+1)*h :=
      (cappedMin_le_mark _ _ i).trans hcell.2
    have hupper' : ((K:ℝ)+1)*h≤m*h :=
      mul_le_mul_of_nonneg_right (by exact_mod_cast Nat.succ_le_of_lt hKlt) hh.le
    change |cappedMin (m*h) y-min (m*h) (((K:ℝ)+1)*h)|≤h
    rw [min_eq_right hupper',abs_of_nonpos (sub_nonpos.mpr hupper)]
    linarith only [hlow']

theorem cappedMin_continuous {J : Type*} [Fintype J] (M : ℝ) :
    Continuous (cappedMin (J:=J) M) := by
  unfold cappedMin firstMark
  apply Continuous.finset_inf'_apply
  rintro i _
  cases i
  · exact continuous_const
  · exact continuous_apply _

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {T : Type*} [MetricSpace T] [CompactSpace T] [SecondCountableTopology T]

noncomputable def sampleMinCap (M : ℝ≥0) (s : IIDSample P (uniformLaw 0 1))
    (n : ℕ) (ω : Ω) (b : Bool) :=
  cappedMin (M:ℝ) (fun i : Fin n ↦ edgeDepth n b (s.obs i.val ω))

noncomputable def raceMinCap (M : ℝ≥0) (z : ℕ→ℝ) :=
  cappedMin (M:ℝ) (fun i : Fin (stdPoissonProcess M z) ↦
    (TauCeti.Probability.arrival stdPoissonInterarrival (i.val+1) z:ℝ))

theorem sampleMinCap_measurable (M : ℝ≥0) (s : IIDSample P (uniformLaw 0 1))
    (n : ℕ) (b : Bool) : AEMeasurable (fun ω ↦ sampleMinCap M s n ω b) P := by
  apply (cappedMin_continuous (J:=Fin n) (M:ℝ)).measurable.comp_aemeasurable
  apply AEMeasurable.of_eval
  intro i
  exact (show Measurable (edgeDepth n b) by cases b <;> unfold edgeDepth <;> fun_prop).comp_aemeasurable
    (s.law i.val).aemeasurable

theorem raceMinCap_measurable (M : ℝ≥0) : Measurable (raceMinCap M) := by
  let F (z : (ℕ→ℝ)×ℕ) := cappedMin (M:ℝ) (fun i : Fin z.2 ↦
    (TauCeti.Probability.arrival stdPoissonInterarrival (i.val+1) z.1:ℝ))
  have hm : Measurable F := by
    apply measurable_from_prod_countable_left
    intro n
    apply (cappedMin_continuous (J:=Fin n) (M:ℝ)).measurable.comp
    apply Measurable.of_eval
    intro i
    exact measurable_subtype_coe.comp (TauCeti.Probability.measurable_arrival measurable_stdPoissonInterarrival (i.val+1))
  exact hm.comp (measurable_id.prodMk (measurable_stdPoissonProcess M))

theorem sampleMinCap_approx {m : ℕ} {h : ℝ≥0} (hh : 0<h)
    (s : IIDSample P (uniformLaw 0 1)) {n : ℕ} (hn : 0<n)
    (hnM : 2*((m:ℝ)*(h:ℝ))<n) (ω : Ω) (b : Bool)
    (hs : ∀ i : Fin n, s.obs i.val ω∈Ioo (0:ℝ) 1) :
    |sampleMinCap ((m:ℝ≥0)*h) s n ω b-
        gridMin (h:ℝ) (fun j : Fin m ↦ sampleCounts s (uniformGrid m h) n ω (b,j))|≤h := by
  have hcard (j : Fin m) := sample_cell_card s (uniformGrid m h) (uniformGrid_mono m h)
    (M:=(m:ℝ≥0)*h) rfl hn (by simpa using hnM) ω b j
  refine gridMin_approx (fun i : Fin n ↦ edgeDepth n b (s.obs i.val ω)) ?_ (show 0<(h:ℝ) from hh)
    (fun j : Fin m ↦ sampleCounts s (uniformGrid m h) n ω (b,j)) ?_
  · intro i
    have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
    cases b
    · exact mul_pos hn' (hs i).1
    · exact mul_pos hn' (sub_pos.mpr (hs i).2)
  · intro j
    simpa [uniformGrid,Nat.cast_add] using (hcard j).symm

theorem raceMinCap_approx {m : ℕ} {h : ℝ≥0} (hh : 0<h)
    (z : ℕ→ℝ)
    (hz : Tendsto (fun n ↦ TauCeti.Probability.arrival stdPoissonInterarrival n z) atTop atTop) :
    |raceMinCap ((m:ℝ≥0)*h) z-
       gridMin (h:ℝ) (fun j : Fin m ↦ stdPoissonProcess (uniformGrid m h j.succ) z-
          stdPoissonProcess (uniformGrid m h j.castSucc) z)|≤h := by
  let M := (m:ℝ≥0)*h
  let y (i : Fin (stdPoissonProcess M z)) :=
    (TauCeti.Probability.arrival stdPoissonInterarrival (i.val+1) z:ℝ)
  refine gridMin_approx y ?_ (show 0<(h:ℝ) from hh)
    (fun j : Fin m ↦ stdPoissonProcess (uniformGrid m h j.succ) z-
      stdPoissonProcess (uniformGrid m h j.castSucc) z) ?_
  · intro i
    exact (race_window_mem z hz M i).1
  · intro j
    have H := race_cell_card z hz (a:=uniformGrid m h j.castSucc) (b:=uniformGrid m h j.succ)
      (M:=M) (uniformGrid_mono m h (by simp [Fin.le_iff_val_le_val]))
      (uniformGrid_mono m h (Fin.le_last _))
    simpa [y,uniformGrid,Nat.cast_add] using H.symm

/-- Joint truncated path and clipped hard extrema, including empty windows. -/
theorem window_pair_hard_limit (M : ℝ≥0) (hM : 0<M)
    (f : ℝ→C(T,ℝ)) (hfM : Measurable f) {L : ℝ} (hL : 0≤L)
    (hf : ∀ u v a,|f u a-f v a|≤L*|u-v|)
    (s : IIDSample P (uniformLaw 0 1)) :
    TendstoInDistribution (fun n ω ↦ ((windowSample M f s n ω false,sampleMinCap M s n ω false),
        (windowSample M f s n ω true,sampleMinCap M s n ω true)))
      atTop (fun z : RacePair ↦ ((windowRace M f z.1,raceMinCap M z.1),(windowRace M f z.2,raceMinCap M z.2)))
      (fun _ ↦ P) racePairLaw := by
  apply grid_payload_limit s _ _
    (fun n ↦ ((windowSample_measurable M f hfM s n false).prodMk (sampleMinCap_measurable M s n false)).prodMk
      ((windowSample_measurable M f hfM s n true).prodMk (sampleMinCap_measurable M s n true)))
    ((((windowRace_measurable M f hfM).prodMk (raceMinCap_measurable M)).comp measurable_fst).prodMk
      (((windowRace_measurable M f hfM).prodMk (raceMinCap_measurable M)).comp measurable_snd)).aemeasurable
  intro ε hε η hη
  have hnon : ∀ᵐ z ∂racePairLaw,
      Tendsto (fun n ↦ TauCeti.Probability.arrival stdPoissonInterarrival n z.1) atTop atTop ∧
      Tendsto (fun n ↦ TauCeti.Probability.arrival stdPoissonInterarrival n z.2) atTop atTop := by
    have h := TauCeti.Probability.ae_tendsto_arrival_atTop_of_expMeasure (r:=1)
      iIndepFun_stdPoissonInterarrival hasLaw_stdPoissonInterarrival
    have hm1 : MeasurePreserving (Prod.fst : RacePair→(ℕ→ℝ)) racePairLaw stdExpSpace :=
      ⟨measurable_fst,by simp [racePairLaw]⟩
    have hm2 : MeasurePreserving (Prod.snd : RacePair→(ℕ→ℝ)) racePairLaw stdExpSpace :=
      ⟨measurable_snd,by simp [racePairLaw]⟩
    exact (hm1.quasiMeasurePreserving.ae h).and (hm2.quasiMeasurePreserving.ae h)
  let C (K : ℕ) : Set RacePair := {z | K<stdPoissonProcess M z.1 ∨ K<stdPoissonProcess M z.2}
  have hCm (K : ℕ) : MeasurableSet (C K) :=
    (measurableSet_lt measurable_const ((measurable_stdPoissonProcess M).comp measurable_fst)).union
      (measurableSet_lt measurable_const ((measurable_stdPoissonProcess M).comp measurable_snd))
  have hanti : Antitone C := by
    intro k l h z hz
    exact hz.imp (h.trans_lt) (h.trans_lt)
  have he : (⋂ K,C K)=∅ := by
    ext z
    simp only [mem_iInter,mem_empty_iff_false,iff_false]
    intro hz
    exact (hz (max (stdPoissonProcess M z.1) (stdPoissonProcess M z.2))).elim
      (not_lt_of_ge (le_max_left _ _)) (not_lt_of_ge (le_max_right _ _))
  have htail := tendsto_measure_iInter_atTop (μ:=racePairLaw)
    (fun K ↦ (hCm K).nullMeasurableSet) hanti ⟨0,measure_ne_top _ _⟩
  rw [he,measure_empty] at htail
  have htail' := (ENNReal.continuousAt_toReal (by norm_num : (0:ℝ≥0∞)≠⊤)).tendsto.comp htail
  obtain ⟨K,hK⟩ := (htail'.eventually (Iio_mem_nhds (show (0:ℝ≥0∞).toReal<η/2 by simp; positivity))).exists
  have hK' : racePairLaw.real (C K)<η/2 := hK
  obtain ⟨m,hm⟩ := exists_nat_gt (max 1 (max (L*(M:ℝ)*K/ε) ((M:ℝ)/ε)))
  have hm0 : 0<m := by
    have H : (1:ℝ)<m := (le_max_left _ _).trans_lt hm
    exact Nat.cast_pos.mp (zero_lt_one.trans H)
  let h : ℝ≥0 := M/m
  have hh : 0<h := div_pos hM (Nat.cast_pos.mpr hm0)
  have hmM : (m:ℝ≥0)*h=M := by dsimp [h]; field_simp [(Nat.cast_pos.mpr hm0 : (0:ℝ≥0)<m).ne']
  have hsmall : L*(h:ℝ)*K≤ε := by
    have hm' : 0<(m:ℝ) := Nat.cast_pos.mpr hm0
    have H := (div_lt_iff₀ hε).1 (((le_max_left _ _).trans (le_max_right _ _)).trans_lt hm)
    dsimp [h]
    push_cast
    rw [show L*((M:ℝ)/(m:ℝ))*K=(L*(M:ℝ)*K)/(m:ℝ) by ring]
    exact (div_le_iff₀ hm').2 (by nlinarith only [H])
  have hmesh : (h:ℝ)≤ε := by
    have H := (div_lt_iff₀ hε).1 (((le_max_right _ _).trans (le_max_right _ _)).trans_lt hm)
    change (M:ℝ)/((m:ℝ))≤ε
    exact (div_le_iff₀ (Nat.cast_pos.mpr hm0)).2 (by linarith)
  let t := uniformGrid m h
  let F (k : Bool×Fin m→ℕ) :=
    ((gridPath h f k false,gridMin (h:ℝ) (fun j ↦ k (false,j))),
      (gridPath h f k true,gridMin (h:ℝ) (fun j ↦ k (true,j))))
  let B : Set (Bool×Fin m→ℕ) := {k | (K:ℝ)<∑ j : Fin m,(k (false,j):ℝ) ∨
    (K:ℝ)<∑ j : Fin m,(k (true,j):ℝ)}
  have hB : racePairLaw.real {z | raceCounts t z∈B}=racePairLaw.real (C K) := by
    apply measureReal_congr
    filter_upwards [hnon] with z hz
    change ((K:ℝ)<∑ j : Fin m,(raceCounts t z (false,j):ℝ) ∨
      (K:ℝ)<∑ j : Fin m,(raceCounts t z (true,j):ℝ)) ↔ _
    change ((K:ℝ)<∑ j : Fin m, (↑(stdPoissonProcess (uniformGrid m h j.succ) z.1-
      stdPoissonProcess (uniformGrid m h j.castSucc) z.1):ℝ) ∨
      (K:ℝ)<∑ j : Fin m,(↑(stdPoissonProcess (uniformGrid m h j.succ) z.2-
      stdPoissonProcess (uniformGrid m h j.castSucc) z.2):ℝ)) ↔ _
    rw [race_grid_total hh z.1 hz.1,race_grid_total hh z.2 hz.2,hmM]
    simp [C]
  refine ⟨m,t,uniformGrid_mono m h,F,?_,?_⟩
  · have hcount := sampleCounts_event s t (uniformGrid_mono m h) B
    rw [hB] at hcount
    filter_upwards [hcount.eventually (Iio_mem_nhds (show racePairLaw.real (C K)<η by linarith)),
      eventually_gt_atTop (0:ℕ),tendsto_natCast_atTop_atTop.eventually (eventually_gt_atTop (2*(M:ℝ)))] with n hnC hn hN
    have hs : ∀ᵐ ω ∂P,∀ i,s.obs i ω∈Ioo (0:ℝ) 1 := by
      apply ae_all_iff.mpr
      intro i
      exact ((s.law i).ae_iff measurableSet_Ioo.mem).mpr
        (Twopiece4SgedMarkedUniform.uniform_on_support (by norm_num : (0:ℝ)<1))
    refine (ENNReal.toReal_mono (measure_ne_top _ _) (measure_mono_ae (t:={ω | sampleCounts s t n ω∈B}) ?_)).trans hnC.le
    filter_upwards [hs] with ω hw hω
    by_contra! hbad
    have hbad' : (∑ j : Fin m,(sampleCounts s t n ω (false,j):ℝ))≤K ∧
        (∑ j : Fin m,(sampleCounts s t n ω (true,j):ℝ))≤K := by simpa [B] using hbad
    have hNM : 2*((m:ℝ)*(h:ℝ))<n := by
      have he := congrArg (fun x : ℝ≥0 ↦ (x:ℝ)) hmM
      push_cast at he
      rwa [he]
    have hL' := sample_window_approx hh f hL hf s hn hNM ω false
    have hR' := sample_window_approx hh f hL hf s hn hNM ω true
    have hML := sampleMinCap_approx hh s hn hNM ω false (fun i ↦ hw i.val)
    have hMR := sampleMinCap_approx hh s hn hNM ω true (fun i ↦ hw i.val)
    rw [hmM] at hL' hR' hML hMR
    have h1 : dist (windowSample M f s n ω false) (gridPath h f (sampleCounts s t n ω) false)≤ε := by
      rw [dist_eq_norm]
      exact hL'.trans ((mul_le_mul_of_nonneg_left hbad'.1 (by positivity)).trans hsmall)
    have h2 : dist (windowSample M f s n ω true) (gridPath h f (sampleCounts s t n ω) true)≤ε := by
      rw [dist_eq_norm]
      exact hR'.trans ((mul_le_mul_of_nonneg_left hbad'.2 (by positivity)).trans hsmall)
    have h3 : dist (sampleMinCap M s n ω false) (gridMin (h:ℝ) (fun j ↦ sampleCounts s t n ω (false,j)))≤ε := by
      rw [Real.dist_eq]
      exact hML.trans hmesh
    have h4 : dist (sampleMinCap M s n ω true) (gridMin (h:ℝ) (fun j ↦ sampleCounts s t n ω (true,j)))≤ε := by
      rw [Real.dist_eq]
      exact hMR.trans hmesh
    change ε<dist ((windowSample M f s n ω false,sampleMinCap M s n ω false),
      (windowSample M f s n ω true,sampleMinCap M s n ω true)) (F (sampleCounts s t n ω)) at hω
    simp only [F,Prod.dist_eq] at hω
    exact (not_le_of_gt hω) (max_le (max_le h1 h3) (max_le h2 h4))
  · refine (ENNReal.toReal_mono (measure_ne_top _ _) (measure_mono_ae (t:=C K) ?_)).trans (hK'.le.trans (by linarith [hη]))
    filter_upwards [hnon] with z hz
    intro hbad
    by_contra! hgood
    have hgood' : stdPoissonProcess M z.1≤K ∧ stdPoissonProcess M z.2≤K := by simpa [C] using hgood
    have hL' := race_window_approx (m:=m) hh f hL hf z.1 hz.1
    have hR' := race_window_approx (m:=m) hh f hL hf z.2 hz.2
    have hML := raceMinCap_approx (m:=m) hh z.1 hz.1
    have hMR := raceMinCap_approx (m:=m) hh z.2 hz.2
    dsimp only at hL' hR'
    rw [hmM] at hL' hR' hML hMR
    change ε<dist ((windowRace M f z.1,raceMinCap M z.1),(windowRace M f z.2,raceMinCap M z.2)) (F (raceCounts t z)) at hbad
    simp only [F,Prod.dist_eq] at hbad
    have h1 : dist (windowRace M f z.1) (gridPath h f (raceCounts t z) false)≤ε := by
      rw [dist_eq_norm]
      exact hL'.trans ((mul_le_mul_of_nonneg_left (by exact_mod_cast hgood'.1) (by positivity)).trans hsmall)
    have h2 : dist (windowRace M f z.2) (gridPath h f (raceCounts t z) true)≤ε := by
      rw [dist_eq_norm]
      exact hR'.trans ((mul_le_mul_of_nonneg_left (by exact_mod_cast hgood'.2) (by positivity)).trans hsmall)
    have h3 : dist (raceMinCap M z.1) (gridMin (h:ℝ) (fun j ↦ raceCounts t z (false,j)))≤ε := by
      rw [Real.dist_eq]
      exact hML.trans hmesh
    have h4 : dist (raceMinCap M z.2) (gridMin (h:ℝ) (fun j ↦ raceCounts t z (true,j)))≤ε := by
      rw [Real.dist_eq]
      exact hMR.trans hmesh
    exact (not_le_of_gt hbad) (max_le (max_le h1 h3) (max_le h2 h4))

#print axioms window_pair_hard_limit
#print axioms gridMin_approx
end Asymptotics.Rate2JointHardWindow
