module

public import Asymptotics.Families.FKMLContactPin
import all Asymptotics.Families.FKMLRegularLikelihood
import all Asymptotics.Families.FKMLRegularGlobal
import Mathlib.Tactic

set_option linter.style.header false

/-! # Stationarity when the fitted contact shape is interior

Issue #142. If both shapes lie below one, positive likelihood puts
every observation in the interior. At unit left shape, the fitted
endpoint cannot lie above the sample minimum.
-/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
open Asymptotics.Threshold Asymptotics.Face
namespace Asymptotics.FKMLContact

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (s : IIDSample P unitLaw) {t : ℝ} {q : Chart} {f : Free} {n : ℕ} {w : Ω}

private def contactDir : ScoreSpace := WithLp.toLp 2 ![0,0,1,0]

private theorem contact_mem (hf : f.fast = true)
    (hq : q ∈ holds t f) (ha : q.2.1 ∈ Ioo (0:ℝ) 1) :
    ∀ᶠ x : ℝ in 𝓝 0, move q (x • contactDir) ∈ holds t f := by
  have h : Tendsto (fun x : ℝ ↦ q.2.1+x) (𝓝 0) (𝓝 q.2.1) := by
    simpa using (show Continuous (fun x : ℝ ↦ q.2.1+x) by fun_prop).tendsto 0
  filter_upwards [h.eventually (Ioo_mem_nhds ha.1 ha.2)] with x hx
  rw [show move q (x • contactDir) = (q.1,q.2.1+x,q.2.2) by simp [move,contactDir]]
  exact ⟨⟨hq.1.1,⟨by linarith [hx.1],hx.2.le⟩,hq.1.2.2⟩,hq.2.1,hq.2.2.1,
    by simp [hf],hq.2.2.2.2⟩

private theorem contact_log {u : ℝ} (hq : q ∈ domain) (hp : u ∈ Ioo (0:ℝ) 1) :
    (∀ᶠ x : ℝ in 𝓝 0, 0 < density (physical q u) (move q (x • contactDir))) ∧
    HasDerivAt (fun x : ℝ ↦ logAt q u (x • contactDir)) (leftScore q.2.1 q.2.2 u) 0 := by
  obtain ⟨_,_,_,he⟩ := local_formula hq.1 hp
  have ht : Tendsto (fun x : ℝ ↦ x • contactDir) (𝓝 0) (𝓝 0) := by
    simpa using (show Continuous (fun x : ℝ ↦ x • contactDir) by fun_prop).tendsto 0
  refine ⟨(ht.eventually he).mono (fun _ hh ↦ hh.2.1),?_⟩
  simpa [vector_inner,fullScore,projection,contactDir] using logAt_deriv hq.1 hp contactDir

theorem free_stationary (ht : t ∈ Ico (-1:ℝ) 1) (_hn : 0 < n)
    (_hp : ∀ j, s.obs j w ∈ Ioo (0:ℝ) 1) (hq : q ∈ holds t f)
    (hmax : IsMaxOn (logTotal s t n w) (holds t f) q) (hf : f.fast = true)
    (ha : q.2.1 ∈ Ioo (0:ℝ) 1) (hb : q.2.2 < 1) :
    ∃ v : ℕ → ℝ, (∀ j < n, v j ∈ Ioo (0:ℝ) 1 ∧ physical q (v j) = (leftGaps s 1 t).obs j w) ∧
      ∑ j ∈ Finset.range n, leftScore q.2.1 q.2.2 (v j) = 0 := by
  let g := leftGaps s 1 t
  have hp := fit_positive s ⟨ht.1,ht.2.le⟩ hq hmax
  have hx (j) (hj : j < n) : ∃ u ∈ Ioo (0:ℝ) 1, physical q u = g.obs j w := by
    have h : 0 < density (g.obs j w) q := hp j hj
    unfold density at h
    split at h
    · assumption
    simp [contact,ha.2.ne,hb.ne] at h
  choose! u hu using hx
  refine ⟨u,hu,?_⟩
  have hd (j) (hj : j ∈ Finset.range n) :=
    contact_log hq.1 (hu j (Finset.mem_range.mp hj)).1
  have he : ∀ᶠ x : ℝ in 𝓝 0, ∀ j < n, 0 < density (g.obs j w) (move q (x • contactDir)) := by
    filter_upwards [(eventually_all_finset (Finset.range n)).mpr fun j hj ↦ (hd j hj).1]
      with x hx j hj
    rw [← (hu j hj).2]
    exact hx j (Finset.mem_range.mpr hj)
  have htotal (x : ℝ) (hx : ∀ j < n, 0 < density (g.obs j w) (move q (x • contactDir))) :
      logTotal s t n w (move q (x • contactDir)) =
        ((∑ j ∈ Finset.range n, logAt q (u j) (x • contactDir) : ℝ) : EReal) := by
    rw [logTotal,total_real _ _ _ _ hx]
    congr 1
    refine Finset.sum_congr rfl fun j hj ↦ ?_
    rw [logAt,(hu j (Finset.mem_range.mp hj)).2]
  have hz := htotal 0 he.self_of_nhds
  rw [zero_smul,move_zero] at hz
  have hlocal : IsLocalMax (fun x : ℝ ↦ ∑ j ∈ Finset.range n, logAt q (u j) (x • contactDir)) 0 := by
    filter_upwards [he,contact_mem hf hq ha] with x hx hm'
    have h := isMaxOn_iff.mp hmax _ hm'
    rw [htotal x hx,hz,EReal.coe_le_coe_iff] at h
    simpa only [zero_smul] using h
  exact hlocal.hasDerivAt_eq_zero (HasDerivAt.fun_sum (u:=Finset.range n) fun j hj ↦ (hd j hj).2)

theorem free_support (ht : t ∈ Ico (-1:ℝ) 1) (hn : 0 < n) (hq : q ∈ holds t f)
    (hmax : IsMaxOn (logTotal s t n w) (holds t f) q)
    (ha : q.2.1 = 1) (hb : q.2.2 < 1) :
    q.1.1-q.1.2 ≤ sampleMin (leftGaps s 1 t) n w := by
  have hp := fit_positive s ⟨ht.1,ht.2.le⟩ hq hmax
  have hne := Finset.nonempty_range_iff.mpr hn.ne'
  have he : anchored q.2.2 q.1.2 (q.1.1-q.1.2) = q := by simp [anchored,Prod.ext_iff,ha]
  rw [sampleMin,dite_eq_left hne,Finset.le_inf'_iff]
  intro j hj
  apply anchored_support ⟨hq.1.2.2.1,hb⟩ hq.1.1
  rw [he]
  exact hp j (Finset.mem_range.mp hj)

end Asymptotics.FKMLContact
