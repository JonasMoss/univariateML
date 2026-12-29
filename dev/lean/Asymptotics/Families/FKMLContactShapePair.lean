module

public import Asymptotics.Families.FKMLContactShape
import all Asymptotics.Families.FKMLRegularGlobal
import all Asymptotics.Families.FKMLGlobalUSC
import Mathlib.Tactic

set_option linter.style.header false

/-! # Eliminating a free FKML contact shape with location and scale held

Issue #142. Even when the opposite shape varies, setting the contact shape
to one strictly improves the likelihood on every sample of positive values
avoiding the other possible contact at two. Such samples occur almost surely.
-/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory Real
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLContact

def bothShapes : Free := ⟨false,false,true,true⟩

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (s : IIDSample P unitLaw) {r : ℝ} (hr : r ∈ Icc (-1:ℝ) 1)
    {Q : ℕ → Ω → Chart}

theorem opposite_subset : holds r ⟨false,false,false,true⟩ ⊆ holds r bothShapes := by
  simp [holds,bothShapes,subset_def]
  tauto

private theorem positive_gap {p : ℝ} (hp : p ∈ Ioo (0:ℝ) 1) (r : ℝ) :
    0 < gap 1 r p := by
  have h := tail_pos_local r (show 1-p ∈ Ioo (0:ℝ) 1 from
    ⟨sub_pos.mpr hp.2,sub_lt_self _ hp.1⟩)
  rw [← true_gap one_pos]
  simp only [physical,trueParam,tail_linear]
  linarith [hp.1]

private theorem improve {x : ℝ} {z : Chart} (hz : z ∈ holds r bothShapes)
    (ha : z.2.1 < 1) (hx : 0 < x) (hx' : x ≠ 2) (hd : 0 < density x z) :
    density x z < density x (trueParam 1 z.2.2) := by
  have hq := (truth_mem hz.1.2.2 bothShapes).1
  have he : z.1 = (trueParam 1 z.2.2).1 := Prod.ext (hz.2.1 rfl) (hz.2.2.1 rfl)
  have h := ((density_pos_iff hz.1).mp hd).2
  rw [he] at h
  have hb : z.2.2 ≤ 0 ∨ x-1 < 1/z.2.2 := by
    rcases h with h | h | ⟨h,h'⟩
    · exact Or.inl h
    · exact Or.inr h
    change x-1 = 1/z.2.2 at h
    rw [h',div_one] at h
    exact absurd (by linarith : x = 2) hx'
  obtain ⟨u,hu,rfl⟩ := interior_witness (x:=x) hq
    (Or.inr (by change 1-x < 1/(1:ℝ); linarith)) hb
  exact contact_shape_dominates hq hz.1 rfl he rfl ha hu

include hr in
theorem pair_reduction {n : ℕ} (hn : 0 < n) {w : Ω}
    (hx : ∀ i < n, (leftGaps s 1 r).obs i w ≠ 2) {z : Chart}
    (hz : z ∈ holds r bothShapes) (hm : IsMaxOn (logTotal s r n w) (holds r bothShapes) z) :
    z ∈ holds r ⟨false,false,false,true⟩ ∧ IsMaxOn (logTotal s r n w) (holds r ⟨false,false,false,true⟩) z := by
  refine ⟨⟨hz.1,hz.2.1,hz.2.2.1,fun _ ↦ ?_,hz.2.2.2.2⟩,fun _ h ↦ hm (opposite_subset h)⟩
  rcases hz.1.2.1.2.eq_or_lt with ha|ha
  · exact ha
  let y := leftGaps s 1 r
  have hq := truth_mem hr bothShapes
  have hpos (i) (_ : i < n) : 0 < density (y.obs i w) (trueParam 1 r) := by
    change 0 < density (gap 1 r (inside (s.obs i w))) _
    rw [← true_gap one_pos,density_on hq.1 (inside_mem _)]
    exact weight_pos hq.1 (inside_mem _)
  have hf : extendedTotal y logE n w (trueParam 1 r) ≤ extendedTotal y logE n w z := hm hq
  rw [FKMLRegular.total_real _ _ _ _ hpos] at hf
  have hp := FKMLRegular.total_positive y n w hz.1 (ne_bot_of_gt ((EReal.bot_lt_coe _).trans_le hf))
  have hi (i) (h : i < n) : density (y.obs i w) z < density (y.obs i w) (trueParam 1 z.2.2) :=
    improve hz ha (positive_gap (inside_mem _) _) (hx i h) (hp i h)
  have hq' : trueParam 1 z.2.2 ∈ holds r bothShapes := by
    exact ⟨(truth_mem hz.1.2.2 bothShapes).1,fun _ ↦ rfl,fun _ ↦ rfl,by simp [bothShapes]⟩
  have hg : extendedTotal y logE n w (trueParam 1 z.2.2) ≤ extendedTotal y logE n w z := hm hq'
  rw [FKMLRegular.total_real _ _ _ _ (fun i h ↦ (hp i h).trans (hi i h)),
    FKMLRegular.total_real _ _ _ _ hp,EReal.coe_le_coe_iff] at hg
  exact absurd hg (not_le.mpr (Finset.sum_lt_sum_of_nonempty
    (Finset.nonempty_range_iff.mpr hn.ne') (fun i h ↦ log_lt_log
      (hp i (Finset.mem_range.mp h)) (hi i (Finset.mem_range.mp h)))))

include hr in
theorem reduce_both_shapes (h : GlobalFit s r bothShapes Q) :
    GlobalFit s r ⟨false,false,false,true⟩ Q := by
  have hd := (truth_mem hr bothShapes).1
  have hn : ∀ᵐ w ∂P, ∀ i, (FKMLRegular.observed s hd).obs i w ≠ 2 := by
    apply ae_all_iff.mpr
    intro i
    apply (((FKMLRegular.observed s hd).law i).ae_iff
      (show Measurable (fun x : ℝ ↦ x ≠ 2) by fun_prop)).mpr
    rw [Strong.law,ae_withDensity_iff (density_measurable hd).ennreal_ofReal]
    filter_upwards [volume.ae_ne (2:ℝ)] with x hx _ using hx
  filter_upwards [hn,h,FKMLRegular.sample_interior s] with w hw hf hi n h3
  apply pair_reduction s hr (by omega) _ (hf n h3).1 (hf n h3).2
  intro i _
  change gap 1 r (inside (s.obs i w)) ≠ 2
  rw [inside,ite_eq_left (hi i),← true_gap one_pos]
  exact hw i

include hr in
theorem right_reduce_both_shapes (h : RightFit s r bothShapes Q) :
    RightFit s r ⟨false,false,false,true⟩ Q :=
  (right_iff s).mpr (reduce_both_shapes (orientedRight s) hr ((right_iff s).mp h))

end Asymptotics.FKMLContact
