module

public import Asymptotics.Families.FKMLContactGapMarks
public import Asymptotics.Families.FKMLMixedPeak
import all Asymptotics.Families.FKMLJointMarks
import all Asymptotics.Edge.FractionalPair
import Mathlib.Tactic

set_option linter.style.header false

/-! # Contact spacing and opposite fractional likelihood

Issue #142. Transfer disjoint rare-window limits through the compensated
fractional criterion. A regular block can accompany both endpoint statistics.
-/

@[expose] public section
noncomputable section
open Filter Set MeasureTheory ProbabilityTheory Topology
open Asymptotics.Edge.Joint RealInnerProductSpace
open Asymptotics.Endpoint Asymptotics.Edge Asymptotics.Edge.Window
open Asymptotics.Face Asymptotics.RandomDomain
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint.Marks
namespace Asymptotics.FKMLContact

attribute [local instance] poissonLaw_probability

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {t : ℝ} {m : ℕ}
  {G : Type*} [NormedAddCommGroup G] [InnerProductSpace ℝ G] [FiniteDimensional ℝ G]
  [MeasurableSpace G] [BorelSpace G] {T : Measure G} [IsProbabilityMeasure T]
  {S : ℝ → G}

variable (s : IIDSample P unitLaw) (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (hS : Measurable S) (h2 : MemLp S 2 unitLaw)
    (hZ : TendstoInDistribution (normalizedScore s S) atTop id (fun _ ↦ P) T)

private theorem one_domain : (1:ℝ) ∈ Icc (-1:ℝ) 1 := by constructor <;> norm_num

include ht hS h2 hZ

private theorem cut_score (v : Fin m → ℝ) (k : ℕ) :
    TendstoInDistribution (fun n w ↦ (cutRecord 1 (1 / t) (rightGaps s 1 t) v k n w, spacing s t n w, normalizedScore s S n w))
      atTop (fun z : PoissonSpace × ℝ × G ↦ (cutLimit (1 / t) v k z.1, z.2))
      (fun _ ↦ P) ((poissonLaw (1 / t)).prod (contactLaw.prod T)) := by
  have ht' : t ∈ Ioo (0 : ℝ) 1 := ⟨by linarith [ht.1], ht.2⟩
  let g := rightGaps s 1 t
  let d := gap t 1 ∘ (fun p ↦ 1 - inside p)
  have hd : Measurable d := (measurable_gap _ _).comp (measurable_const.sub measurable_inside)
  have he (i) (w) : g.obs i w = d (s.obs i w) := rfl
  have hr := one_domain
  have ht0 : t ∈ Icc (-1:ℝ) 1 := ⟨by linarith [ht.1],ht.2.le⟩
  let M : ℕ := 2 ^ k
  have hM : 0 < M := by unfold M; positivity
  have hl := gap_edge ht' hr
  have ha := Edge.Pair.window_mass s g hd he hl hM
  have hx := mapped (marks_law hl (gap_density ht' hr) ((one_lt_div ht'.1).mpr ht.2)
    g M (features_measurable v))
  have eq1 := arow_eq s g (d := d) he (1 / t) M v
  rw [← eq1] at hx
  have hsmall := (tendsto_const_nhds (x:=(M:ℝ))).div_atTop (scale_tendsto hl)
  have hlow (p : ℝ) : 1 - inside p ≤ d p := by
    have hp := inside_mem p
    exact (Real.self_le_rpow_of_le_one (by linarith [hp.2]) (by linarith [hp.1]) ht.2.le).trans
      (power_le_gap ht'.1 hr ⟨by linarith [hp.2],by linarith [hp.1]⟩)
  have hs (a : ℝ) : ∀ᶠ n in atTop, ∀ p ∈ window t a n, p ∉ d ⁻¹' Iic ((M:ℝ)/scale 1 (1/t) n) := by
    have hu := (tendsto_const_nhds (x:=a)).div_atTop (tendsto_natCast_atTop_atTop (R:=ℝ))
    filter_upwards [(hu.add hsmall).eventually (gt_mem_nhds (by norm_num : (0:ℝ)+0<1))]
      with n hn p hp hq
    have hi : gap 1 t (inside p) ≤ a / (n:ℝ) := hp
    have hj := (power_le_gap one_pos ht0 ⟨(inside_mem p).1.le,(inside_mem p).2⟩).trans hi
    rw [Real.rpow_one] at hj
    have hk : d p ≤ (M:ℝ)/scale 1 (1/t) n := hq
    linarith [hlow p]
  have hu (p : ℝ) : ∀ᶠ n in atTop, p ∉ d ⁻¹' Iic ((M:ℝ)/scale 1 (1/t) n) := by
    filter_upwards [hsmall.eventually (gt_mem_nhds ((sub_pos.mpr (inside_mem p).2).trans_le
      (hlow p)))] with n hn
    exact not_le.mpr hn
  have hj := marks_joint s (arow_meas hd (1 / t) M v)
    (fun n ↦ measurableSet_Iic.preimage hd) (arow_zero hl d M v) ha hs hu ht0 hx hS h2 hZ
  rw [eq1] at hj
  have hL := decode_cont (1 / t) M v
  have hh := hj.continuous_comp (hL.prodMap (continuous_id (X := ℝ × G)))
  refine ⟨hh.forall_aemeasurable,
    ((cut_measurable (1 / t) v k).comp measurable_fst |>.prodMk measurable_snd).aemeasurable, ?_⟩
  have hlim := hh.tendsto
  have hm := marked_measurable (1 / t) M (features_measurable v)
  have eq : Measure.map (Prod.map (decode (1 / t) M v) (id : ℝ × G → ℝ × G) ∘ id)
      (((poissonLaw (1 / t)).map (marked (1 / t) M (features v))).prod (contactLaw.prod T)) =
      Measure.map (fun z : PoissonSpace × ℝ × G ↦ (cutLimit (1 / t) v k z.1, z.2))
        ((poissonLaw (1 / t)).prod (contactLaw.prod T)) := by
    rw [Function.comp_id, ← Measure.map_prod_map _ _ hL.measurable measurable_id,
      Measure.map_map hL.measurable hm]
    exact Measure.map_prod_map _ _ (cut_measurable _ _ _) measurable_id
  simp only [eq] at hlim
  exact hlim

theorem contact_records (v : Fin m → ℝ) :
    TendstoInDistribution (fun n w ↦ (sampleRecord 1 (1 / t) (rightGaps s 1 t) v n w, spacing s t n w, normalizedScore s S n w))
      atTop (fun z : PoissonSpace × ℝ × G ↦ (limitRecord (1 / t) v z.1, z.2))
      (fun _ ↦ P) ((poissonLaw (1 / t)).prod (contactLaw.prod T)) := by
  have ht' : t ∈ Ioo (0 : ℝ) 1 := ⟨by linarith [ht.1], ht.2⟩
  let g := rightGaps s 1 t
  have hr := one_domain
  have a := exponent ht
  have h := approx_record (gap_edge ht' hr) (gap_density ht' hr) a.1 a.2 g v
  have hc := cut_score s ht hS h2 hZ v
  let := isProbabilityMeasure_expMeasure (by norm_num : 0 < (1/2:ℝ))
  have hj := gap_score s (show t ∈ Icc (-1:ℝ) 1 from ⟨by linarith [ht.1],ht.2.le⟩) hS h2 hZ
  have hm n := (sample_measurable 1 (1 / t) g v n).prodMk (hj.forall_aemeasurable n)
  apply (h.pair (Edge.WindowApprox.same P (fun n w ↦ (spacing s t n w,normalizedScore s S n w)))).transfer hm hc
  apply TendstoInMeasure.tendstoInDistribution _ (fun k ↦ (hc k).aemeasurable_limit)
  apply tendstoInMeasure_of_tendsto_ae
    (fun k ↦ (hc k).aemeasurable_limit.aestronglyMeasurable)
  filter_upwards [Measure.quasiMeasurePreserving_fst.ae (cut_tendsto a.1 a.2 v)] with w hw
  exact hw.prodMk_nhds (tendsto_const_nhds (x := w.2))

theorem fractional_transfer {Y : ℕ → Ω → ℝ} (hm : ∀ n, AEMeasurable (Y n) P)
    (hY : ∀ ε > (0 : ℝ), ∀ᶠ i in highProbability P,
      Accurate (rightGaps s 1 t) i.1 i.2 (Y i.1 i.2) ε) :
    TendstoInDistribution (fun n w ↦ ((Y n w, FKMLJoint.objective t 1 (rightGaps s 1 t)
      n w (Y n w)),spacing s t n w,normalizedScore s S n w))
      atTop (fun z : PoissonSpace × ℝ × G ↦ (FKMLJoint.peak (1 / t) z.1, z.2))
      (fun _ ↦ P) ((poissonLaw (1 / t)).prod (contactLaw.prod T)) :=
  FKMLMixed.transfer_joint ht one_domain (rightGaps s 1 t)
    (fun n w ↦ (spacing s t n w,normalizedScore s S n w))
    (fun _ ↦ contact_records s ht hS h2 hZ) hm hY

def fractionalFit (ht : t ∈ Ioo (1 / 2 : ℝ) 1) :=
  poleFit ⟨by linarith [ht.1], ht.2⟩ (by constructor <;> norm_num) (rightGaps s 1 t)

def fractionalPeak (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (n : ℕ) (w : Ω) :=
  (fractionalFit s ht n w,FKMLJoint.objective t 1 (rightGaps s 1 t) n w (fractionalFit s ht n w))

theorem fractional_joint :
    TendstoInDistribution (fun n w ↦ (fractionalPeak s ht n w,spacing s t n w,
      normalizedScore s S n w))
      atTop (fun z : PoissonSpace × ℝ × G ↦ (FKMLJoint.peak (1 / t) z.1, z.2))
      (fun _ ↦ P) ((poissonLaw (1 / t)).prod (contactLaw.prod T)) := by
  have ht' : t ∈ Ioo (0:ℝ) 1 := ⟨by linarith [ht.1],ht.2⟩
  refine fractional_transfer s ht hS h2 hZ (Y:=fractionalFit s ht) (ae_poleFit _ _ _) ?_
  intro ε hε
  filter_upwards [highProbability_atTop P (eventually_gt_atTop 0)] with i hi
  obtain ⟨hf, hs⟩ := poleFit_spec ht' one_domain (rightGaps s 1 t) hi i.2
  exact ⟨hf, by unfold fractionalFit; rw [hs,abs_zero]; exact hε⟩

omit hS h2 hZ in
theorem fractional_limit :
    TendstoInDistribution (fun n w ↦ (fractionalPeak s ht n w,spacing s t n w))
      atTop (fun z : PoissonSpace × ℝ ↦ (FKMLJoint.peak (1 / t) z.1,z.2))
      (fun _ ↦ P) ((poissonLaw (1 / t)).prod contactLaw) := by
  have h := fractional_joint s ht measurable_const (memLp_const _) (null_score s)
  have hl := h.continuous_comp (continuous_id.prodMap continuous_fst)
  let L := fun z : PoissonSpace × ℝ ↦ (FKMLJoint.peak (1 / t) z.1,z.2)
  have e : (Prod.map id Prod.fst ∘ fun z : PoissonSpace × ℝ × ℝ ↦
      (FKMLJoint.peak (1 / t) z.1,z.2)) = L ∘ Prod.map id Prod.fst := rfl
  have hp : Measure.map (Prod.map id (@Prod.fst ℝ ℝ))
      ((poissonLaw (1/t)).prod (contactLaw.prod (Measure.dirac (0:ℝ)))) =
      (poissonLaw (1/t)).prod contactLaw := by
    rw [← Measure.map_prod_map _ _ measurable_id measurable_fst]
    simp [Measure.map_fst_prod]
  have hL : AEMeasurable L ((poissonLaw (1/t)).prod contactLaw) := by
    exact ((peak_measurable (exponent ht).1 (exponent ht).2).comp_quasiMeasurePreserving
      Measure.quasiMeasurePreserving_fst).prodMk measurable_snd.aemeasurable
  refine ⟨hl.forall_aemeasurable,hL,?_⟩
  refine Tendsto.mono_right hl.tendsto (le_of_eq ?_)
  congr 1
  apply Subtype.ext
  change Measure.map (Prod.map id Prod.fst ∘ _) _ = Measure.map L _
  rw [e,← AEMeasurable.map_map_of_aemeasurable _ (measurable_id.prodMap measurable_fst).aemeasurable,hp]
  rwa [hp]

end Asymptotics.FKMLContact
