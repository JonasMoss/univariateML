module

public import Asymptotics.Families.GB2CubicNested

set_option linter.style.header false

/-! # Unique positive width and gain on the half-line

Coherence makes crossings of a cubic envelope on nested windows
increasing events, so a uniform probability bound controls all widths
at once. The continuous drifted criterion then goes to minus infinity.
Its compact winners therefore stabilize exactly, and compact uniqueness
gives uniqueness over every nonnegative width. The limiting report keeps
both the width and the gain at that width. Once a compact report agrees
with the global report, every optimizer on that window attains it, and
the window paths may carry an independent score.

## Deviations

The process is represented by its countably many nested restrictions.
The two limsups define a measurable report also on exceptional paths.
The generic results assume coherent Gaussian sections with cubic drift
and a uniform probability bound for crossing a cubic envelope.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.GB2Cubic
open RateupGlobalWindows hiding radius radius_pos
noncomputable section

def pick (j : ℕ) (g : Paths) := outcome (cap j) g (best g)
def localReport (j : ℕ) (f : Field) := pick j (sectionPath j f)
def report (f : Field) :=
  (limsup (fun j ↦ (localReport j f).1) atTop,limsup (fun j ↦ (localReport j f).2) atTop)

theorem pick_meas (j : ℕ) : Measurable (pick j) :=
  (outcome_continuous _).measurable.comp (measurable_id.prodMk best_measurable)

theorem localReport_meas (j : ℕ) : Measurable (localReport j) :=
  (pick_meas j).comp (section_continuous j).measurable

theorem report_meas : Measurable report :=
  (Measurable.limsup fun j ↦ (localReport_meas j).fst).prodMk
    (Measurable.limsup fun j ↦ (localReport_meas j).snd)

def UniqueBest (g : Paths) := ∀ x y : Window, IsMaxOn g univ x → IsMaxOn g univ y → x = y

private theorem unique_meas : MeasurableSet {g | UniqueBest g} := by
  have he : {g | UniqueBest g} = {g : Paths | ∃ x y : Window,
      x ≠ y ∧ IsMaxOn g univ x ∧ IsMaxOn g univ y}ᶜ := by
    ext g
    simp only [UniqueBest,mem_ofPred_eq,mem_compl_iff]
    constructor
    · rintro h ⟨x,y,hne,hx,hy⟩
      exact hne (h x y hx hy)
    · exact fun h x y hx hy ↦ by_contra fun hne ↦ h ⟨x,y,hne,hx,hy⟩
  rw [he]
  exact RateupArgmaxUnique.measurable_nonunique_max.compl

theorem local_max {f : Field} (hf : Coherent f) (j : ℕ) :
    (localReport j f).1 ∈ Icc 0 (cap j) ∧
    (localReport j f).2 = globalValue f (localReport j f).1 ∧
    IsMaxOn (globalValue f) (Icc 0 (cap j)) (localReport j f).1 := by
  refine ⟨width_bounds (cap_pos j) _,section_eq hf j _,?_⟩
  intro u hu
  obtain ⟨s,rfl⟩ := width_surj (cap_pos j) hu
  change globalValue f (width (cap j) s) ≤
    globalValue f (width (cap j) (best (sectionPath j f)))
  rw [← section_eq hf,← section_eq hf]
  exact best_max _ (mem_univ s)

theorem local_of_global {f : Field} (hf : Coherent f) {j : ℕ}
    (hun : UniqueBest (sectionPath j f)) {u : ℝ} (hu : u ∈ Icc 0 (cap j))
    (hm : IsMaxOn (globalValue f) (Ici 0) u) :
    localReport j f = (u,globalValue f u) := by
  obtain ⟨p,rfl⟩ := width_surj (cap_pos j) hu
  have hp : IsMaxOn (sectionPath j f) univ p := by
    intro s _
    change sectionPath j f s ≤ sectionPath j f p
    rw [section_eq hf,section_eq hf]
    exact hm (width_bounds (cap_pos j) s).1
  unfold localReport pick outcome
  rw [hun _ _ (best_max _) hp,section_eq hf]

structure Solved (f : Field) : Prop where
  continuous : Continuous (globalValue f)
  decay : Tendsto (globalValue f) atTop atBot
  width_pos : 0 < (report f).1
  gain_pos : 0 < (report f).2
  gain_eq : (report f).2 = globalValue f (report f).1
  maximum : IsMaxOn (globalValue f) (Ici 0) (report f).1
  unique : ∀ u ∈ Ici (0:ℝ), IsMaxOn (globalValue f) (Ici 0) u → u = (report f).1
  stable : ∀ᶠ j in atTop, localReport j f = report f

private theorem solve {f : Field} (hf : Coherent f)
    (hu : ∀ j, UniqueBest (sectionPath j f) ∧
      0 < (localReport j f).1 ∧ 0 < (localReport j f).2)
    (ht : Tendsto (globalValue f) atTop atBot) : Solved f := by
  obtain ⟨r,hr⟩ := eventually_atTop.1 (ht.eventually (eventually_le_atBot 0))
  obtain ⟨k,hk⟩ := (radius_tendsto.eventually (eventually_ge_atTop r)).exists
  let a := localReport k f
  obtain ⟨ha,he,hm⟩ := local_max hf k
  have hp : 0 < a.1 ∧ 0 < a.2 := (hu k).2
  have hg : IsMaxOn (globalValue f) (Ici 0) a.1 := by
    intro y hy
    rcases le_total y (cap k) with h|h
    · exact hm (show y ∈ Icc 0 (cap k) from ⟨hy,h⟩)
    · exact (hr y (hk.trans h)).trans (hp.2.le.trans he.le)
  have hs : ∀ᶠ j in atTop, localReport j f = a := by
    filter_upwards [eventually_ge_atTop k] with j hj
    exact (local_of_global hf (hu j).1 ⟨ha.1,ha.2.trans (radius_mono hj)⟩ hg).trans
      (Prod.ext rfl he.symm)
  have eq : report f = a := by
    apply Prod.ext
    · exact (tendsto_const_nhds.congr' (hs.mono fun _ h ↦ congrArg Prod.fst h.symm)).limsup_eq
    · exact (tendsto_const_nhds.congr' (hs.mono fun _ h ↦ congrArg Prod.snd h.symm)).limsup_eq
  refine ⟨globalValue_continuous hf,ht,eq.symm ▸ hp.1,eq.symm ▸ hp.2,
    by rw [eq]; exact he,by rw [eq]; exact hg,?_,by rw [eq]; exact hs⟩
  intro u hu' hm'
  obtain ⟨j,hj,hj'⟩ := (hs.and (radius_tendsto.eventually (eventually_ge_atTop u))).exists
  rw [eq,← hj,local_of_global hf (hu j).1 ⟨hu',hj'⟩ hm']

end
end Asymptotics.GB2Cubic

namespace Asymptotics.HuberHalfLine
open RateupGlobalWindows
open GB2Cubic (Window Paths Field cap cap_pos width width_bounds width_surj sectionPath
  section_eq section_continuous UniqueBest unique_meas localReport localReport_meas report
  report_meas pick pick_meas Solved solve best best_max outcome)

private theorem decay (H : ProbabilityMeasure Field)
    (hcoh : ∀ᵐ f ∂(H : Measure Field), Coherent f)
    (hbound : ∃ c > (0 : ℝ), ∀ η : ℝ≥0∞, 0 < η → ∃ B : ℝ, ∀ j,
      (H : Measure Field) {f | ∃ t : Window, B - c * width (cap j) t ^ 3 < sectionPath j f t} ≤ η) :
    ∀ᵐ f ∂(H : Measure Field), Tendsto (globalValue f) atTop atBot := by
  obtain ⟨c,hc,h⟩ := hbound
  rw [ae_iff]
  apply le_antisymm _ bot_le
  apply ENNReal.le_of_forall_pos_le_add
  intro η hη _
  obtain ⟨B,hB⟩ := h (η : ℝ≥0∞) (by exact_mod_cast hη)
  let E (j : ℕ) := {f : Field | ∃ u ∈ Icc 0 (cap j), B - c*u^3 < globalValue f u}
  have hmono : Monotone E := by
    rintro i j hij f ⟨u,hu,he⟩
    exact ⟨u,⟨hu.1,hu.2.trans (radius_mono hij)⟩,he⟩
  have hE : (H : Measure Field) (⋃ j, E j) ≤ (η : ℝ≥0∞) := by
    rw [hmono.measure_iUnion]
    apply iSup_le
    intro j
    refine (measure_mono_ae ?_).trans (hB j)
    filter_upwards [hcoh] with f hf
    rintro ⟨u,hu,hu'⟩
    obtain ⟨t,rfl⟩ := width_surj (cap_pos j) hu
    exact ⟨t,by rwa [section_eq hf]⟩
  rw [bot_eq_zero,zero_add]
  refine (measure_mono ?_).trans hE
  intro f hf
  by_contra hnot
  apply hf
  have hglobal (u : ℝ) (hu : 0 ≤ u) : globalValue f u ≤ B - c*u^3 := by
    obtain ⟨j,hj⟩ := (radius_tendsto.eventually (eventually_ge_atTop u)).exists
    exact le_of_not_gt fun ht ↦ hnot (mem_iUnion.mpr ⟨j,u,⟨hu,hj⟩,ht⟩)
  refine tendsto_atBot.mpr fun a ↦ ?_
  filter_upwards [eventually_ge_atTop (1 : ℝ),eventually_ge_atTop ((B-a)/c)] with u hu hu'
  have h3 : u ≤ u^3 := by nlinarith [mul_le_mul_of_nonneg_left hu (sq_nonneg u)]
  exact (hglobal u (zero_le_one.trans hu)).trans
    (by linarith only [(div_le_iff₀ hc).mp (hu'.trans h3)])

theorem solved (H : ProbabilityMeasure Field) {k : ℝ} (hk : 0 < k)
    (hcoh : ∀ᵐ f ∂(H : Measure Field), Coherent f)
    (hsec : ∀ j, ∃ (C : Window → Window → ℝ) (Q : ProbabilityMeasure Paths),
      CubicGaussian.Conditions (cap j) k C ∧ CubicGaussian.Marginals C Q ∧
      (H : Measure Field).map (sectionPath j) =
        (Q : Measure Paths).map (fun g ↦ g + CubicGaussian.penalty (cap j) k))
    (hbound : ∃ c > (0 : ℝ), ∀ η : ℝ≥0∞, 0 < η → ∃ B : ℝ, ∀ j,
      (H : Measure Field) {f | ∃ t : Window, B - c * width (cap j) t ^ 3 < sectionPath j f t} ≤ η) :
    ∀ᵐ f ∂(H : Measure Field), Solved f := by
  have hw : ∀ᵐ f ∂(H : Measure Field), ∀ j, UniqueBest (sectionPath j f) ∧
      0 < (localReport j f).1 ∧ 0 < (localReport j f).2 := by
    apply ae_all_iff.mpr
    intro j
    obtain ⟨C,Q,hC,hm,he⟩ := hsec j
    let S := {g : Paths | UniqueBest g ∧ 0 < (pick j g).1 ∧ 0 < (pick j g).2}
    have hS : MeasurableSet S := unique_meas.inter
      ((measurableSet_lt measurable_const (pick_meas j).fst).inter
        (measurableSet_lt measurable_const (pick_meas j).snd))
    change ∀ᵐ f ∂(H : Measure Field), sectionPath j f ∈ S
    apply (ae_map_iff (p := fun g ↦ g ∈ S) (section_continuous j).measurable.aemeasurable hS).mp
    rw [he]
    apply (ae_map_iff (p := fun g ↦ g ∈ S) (measurable_id.add measurable_const).aemeasurable hS).mpr
    filter_upwards [CubicGaussian.unique hC hm (cap_pos j) hk (CubicGaussian.penalty (cap j) k),
      CubicGaussian.positive hC hm (cap_pos j) hk] with g hu hp
    exact ⟨hu,hp⟩
  filter_upwards [hcoh,hw,decay H hcoh hbound] with f hf hu ht
  exact solve hf hu ht

variable {k : ℕ}
local notation "V" => EuclideanSpace ℝ (Fin k)

theorem section_joint {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (j : ℕ) {H : Measure Field} [IsProbabilityMeasure H] {N : Measure V} [IsProbabilityMeasure N]
    {G : ℕ → Ω → Paths} {Z : ℕ → Ω → V} {Q : ProbabilityMeasure Paths} {d : Paths}
    (hg : TendstoInDistribution G atTop (sectionPath j) (fun _ ↦ P) H)
    (h : TendstoInDistribution (fun n ω ↦ (G n ω, Z n ω)) atTop
      (Prod.map (fun f : Paths ↦ f + d) id) (fun _ ↦ P) ((Q : Measure Paths).prod N)) :
    TendstoInDistribution (fun n ω ↦ (G n ω,Z n ω)) atTop
      (Prod.map (sectionPath j) id) (fun _ ↦ P) (H.prod N) := by
  let F (g : Paths) := g + d
  have hf : Measurable F := measurable_id.add measurable_const
  have he : (Q : Measure Paths).map F = H.map (sectionPath j) := by
    have h₁ := h.continuous_comp (g := Prod.fst) continuous_fst
    have hh := congrArg (fun p : ProbabilityMeasure Paths ↦ (p : Measure Paths))
      (tendsto_nhds_unique h₁.tendsto hg.tendsto)
    change ((Q : Measure Paths).prod N).map (F ∘ Prod.fst) = H.map (sectionPath j) at hh
    rwa [← Measure.map_map hf measurable_fst, Measure.map_fst_prod, measure_univ, one_smul] at hh
  have hm := (section_continuous j).measurable
  refine ⟨h.forall_aemeasurable,(hm.prodMap measurable_id).aemeasurable,?_⟩
  convert h.tendsto using 2
  apply congrArg nhds
  apply Subtype.ext
  change (H.prod N).map (Prod.map (sectionPath j) id) =
    ((Q : Measure Paths).prod N).map (Prod.map F id)
  rw [← Measure.map_prod_map _ _ hm measurable_id, ← Measure.map_prod_map _ _ hf measurable_id, he]

private theorem outcome_eq {f : Field} (hf : Coherent f) (hs : Solved f)
    {j : ℕ} (he : localReport j f = report f) {p : Window}
    (hp : IsMaxOn (sectionPath j f) univ p) :
    outcome (cap j) (sectionPath j f) p = report f := by
  have hv : sectionPath j f p = (report f).2 := by
    have h : sectionPath j f p = sectionPath j f (best (sectionPath j f)) :=
      le_antisymm (best_max _ (mem_univ _)) (hp (mem_univ _))
    exact h.trans (congrArg Prod.snd he)
  refine Prod.ext (hs.unique (width (cap j) p) (width_bounds (cap_pos j) p).1 ?_) hv
  intro u hu
  change globalValue f u ≤ globalValue f (width (cap j) p)
  rw [← section_eq hf,hv,hs.gain_eq]
  exact hs.maximum hu

theorem window_stability (H : Measure Field) [IsProbabilityMeasure H] (N : Measure V)
    [IsProbabilityMeasure N] (hcoh : ∀ᵐ f ∂H, Coherent f) (hs : ∀ᵐ f ∂H, Solved f)
    {η : ℝ≥0∞} (hη : 0 < η) :
    ∀ᶠ j in atTop, (H.prod N) {z | ¬ ∀ p : Window,
        IsMaxOn (sectionPath j z.1) univ p →
        (outcome (cap j) (sectionPath j z.1) p,z.2) = (report z.1,z.2)} ≤ η := by
  let G j := {f : Field | localReport j f = report f}
  have hm (j) : MeasurableSet (G j) := measurableSet_eq_fun (localReport_meas j) report_meas
  have ht := tendsto_measure_compl_of_ae_eventually hm (hs.mono fun _ h ↦ h.stable)
  filter_upwards [ht.eventually (gt_mem_nhds hη)] with j hj
  refine (measure_mono_ae (t := Prod.fst ⁻¹' (G j)ᶜ) ?_).trans ?_
  · filter_upwards [Measure.quasiMeasurePreserving_fst.ae (hcoh.and hs)] with z hz he
    intro hg
    exact he fun _ hp ↦ Prod.ext (outcome_eq hz.1 hz.2 hg hp) rfl
  · rw [measurePreserving_fst.measure_preimage (hm j).compl.nullMeasurableSet]
    exact hj.le

/-- Joint law of a marked global report: on each window the path and mark converge
jointly, and with high probability the report is that of a window maximizer. -/
theorem window_law {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {H : Measure Field} [IsProbabilityMeasure H] {N : Measure V} [IsProbabilityMeasure N]
    {Z : ℕ → Ω → V} {X : ℕ → Ω → (ℝ × ℝ) × V} (hX : ∀ n, AEMeasurable (X n) P)
    (hcoh : ∀ᵐ f ∂H, Coherent f) (hs : ∀ᵐ f ∂H, Solved f)
    (hwin : ∀ η : ℝ≥0∞, 0 < η → ∃ G : ℕ → ℕ → Ω → Paths,
      (∀ j, TendstoInDistribution (fun n ω ↦ (G j n ω, Z n ω)) atTop
        (Prod.map (sectionPath j) id) (fun _ ↦ P) (H.prod N)) ∧
      ∀ᶠ j in atTop, ∀ᶠ n in atTop, P {ω | ¬ ∃ t : Window, IsMaxOn (G j n ω) univ t ∧
        (outcome (cap j) (G j n ω) t, Z n ω) = X n ω} ≤ η) :
    TendstoInDistribution X atTop (Prod.map report id) (fun _ ↦ P) (H.prod N) := by
  refine winner_of_windows hX (report_meas.prodMap measurable_id).aemeasurable ?_
  intro η hη F hF
  obtain ⟨G,hG,hc⟩ := hwin η hη
  obtain ⟨j,hstab,hj⟩ := ((window_stability H N hcoh hs hη).and hc).exists
  have hd := (hG j).continuous_comp (g := fun z : Paths × V ↦ (z,z.1)) (by fun_prop)
  have hR : Continuous fun z : (Paths × V) × Window ↦ (outcome (cap j) z.1.1 z.2,z.1.2) :=
    ((GB2Cubic.outcome_continuous _).comp (continuous_fst.fst.prodMk continuous_snd)).prodMk
      continuous_fst.snd
  exact compact_winner_bound (b := Prod.map report id) hR hd hj hstab F hF

end Asymptotics.HuberHalfLine

namespace Asymptotics.GB2Cubic
open LeftGB2DoubleParetoDrift LeftGB2DoubleParetoExperiment SgedSubunit
open RateupGlobalWindows hiding radius radius_pos

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {A B : ℝ} {H : Measure Field} [IsProbabilityMeasure H]

theorem window_bound (hA : 0 < A) (hB : 0 < B) (s : IIDSample P (law A B))
    (hw : Windows hA hB s H) :
    ∃ k > (0:ℝ), ∀ η : ℝ≥0∞, 0 < η → ∃ K : ℝ, ∀ j,
      H {f | ∃ p : Window, K - k * width (cap j) p ^ 3 < sectionPath j f p} ≤ η := by
  obtain ⟨b,k,hb,hk,h⟩ := joint_upper hA hB s
  refine ⟨k,hk,?_⟩
  intro η hη
  obtain ⟨K,_,hK⟩ := h η hη
  refine ⟨K,?_⟩
  intro j
  let E := {g : Paths | ∃ p : Window, K - k * width (cap j) p ^ 3 < g p}
  have he : IsOpen E := by
    simp only [E,ofPred_exists]
    exact isOpen_iUnion fun p ↦ isOpen_lt continuous_const (continuous_eval_const p)
  have hl := hw j
  let L := likelihood hA hB (cap_pos j) s
  have hlim : (H.map (sectionPath j)) E ≤ liminf (fun n ↦ (P.map (L n)) E) atTop :=
    ProbabilityMeasure.le_liminf_measure_open_of_tendsto hl.tendsto he
  rw [Measure.map_apply (section_continuous j).measurable he.measurableSet] at hlim
  refine hlim.trans (liminf_le_of_frequently_le (Eventually.frequently ?_))
  have hr : Tendsto (fun n ↦ (step n * cap j)^3) atTop (𝓝 0) := by
    simpa using (((tendsto_nhdsWithin_iff.mp step_limit).1.mul_const (cap j)).pow 3)
  filter_upwards [hK,eventually_gt_atTop 0,hr.eventually (gt_mem_nhds hb)] with n hn hn' hr'
  rw [Measure.map_apply_of_aemeasurable (hl.forall_aemeasurable n) he.measurableSet]
  refine (measure_mono ?_).trans hn.le
  rintro ω ⟨p,hp⟩
  have ht := scaled_width (cap_pos j) n p
  refine ⟨center,fixedTruth_mem (sharpModel A B),_,ht,?_,?_⟩
  · simp only [energy,sub_self,norm_zero,zero_pow (by decide : 2 ≠ 0),zero_add]
    exact (pow_le_pow_left₀ ht (mul_le_mul_of_nonneg_left
      (width_bounds (cap_pos j) p).2 (step_nonneg n)) 3).trans hr'.le
  · have heq : n * energy center (step n * width (cap j) p) = width (cap j) p ^ 3 := by
      simp only [energy,sub_self,norm_zero,zero_pow (by decide : 2 ≠ 0),zero_add,
        mul_pow,← mul_assoc,step_cube hn',one_mul]
    change K - k * width (cap j) p ^ 3 < likelihood hA hB (cap_pos j) s n ω p at hp
    rw [heq,regular_center,joint_gain,add_sub_cancel_left]
    rw [gain_path] at hp
    exact hp.le

theorem half_line_argmax (hA : 0 < A) (hB : 0 < B) (s : IIDSample P (law A B)) :
    ∃ H : ProbabilityMeasure Field, HalfLaw A B H ∧ Windows hA hB s H ∧
      ∀ᵐ f ∂(H : Measure Field), Solved f := by
  obtain ⟨H,hh,hw⟩ := half_law hA hB s
  refine ⟨H,hh,hw,HuberHalfLine.solved H (information_pos hA hB) hh.coherent (fun j ↦ ?_)
    (window_bound hA hB s hw)⟩
  obtain ⟨Q,hm,he⟩ := hh.sections j
  exact ⟨_,Q,conditions hA hB (cap_pos j),hm,he⟩

end Asymptotics.GB2Cubic
end
