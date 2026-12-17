module

public import Asymptotics.Families.SgedFreeChart

set_option linter.style.header false

/-! # Moving SGED maximizers on the closed chart

Recover a limiting trial by keeping its slack at the two first marks.
This preserves feasibility and the exact hard-side decisions. Against
this competitor every converging sequence of global maxima attains
the limiting maximum, with no continuity assumption at contact.

## Deviations

Pathwise along converging subsequences. Existence and tightness of
sample optimizers and uniqueness of the limiting trial are separate.
-/

@[expose] public section
open Real Set Filter Topology
namespace Asymptotics.SgedFree
open BhattRace BhattExperiment Rate2EndpointCriterion
open UnivariateML.TwoPiece2SGED (freeShapeLogLik)

variable {w : Path} {n : ℕ} {u : ℕ → ℕ} {z : ℕ → Trial} {x : Trial}

theorem interior (hn : 0 < n) (hx : x ∈ domain w n)
    (hm : IsMaxOn (score w n) (domain w n) x) (ht : 0 < x.2.2) :
    ∀ a ∈ Ioo (0 : ℝ) 1, ∀ c W, 0 < W →
      freeShapeLogLik (obs (1/2) (1/2) n w) a (n / x.2.2) c W ≤ score w n x := by
  intro a ha c W hW
  let y : Trial := ((n*(a*W-c),n*(c+(1-a)*W-1)),a,x.2.2)
  have hn' : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  have he : width n y = W := by
    simp only [width, totalWidth, y]
    field_simp
    ring
  have hc : Rate2EndpointCriterion.join n y.1.1 y.1.2 a = c := by
    change -y.1.1/n + a * width n y = c
    rw [he]
    simp only [y]
    field_simp
    ring
  have hy : y ∈ domain w n :=
    ⟨⟨ha.1.le,ha.2.le⟩, hx.2.1, he.symm ▸ hW,
      fun h ↦ ((mul_pos ha.1 ht).ne' h).elim, fun h ↦
        ((mul_pos (sub_pos.mpr ha.2) ht).ne' h).elim⟩
  have h : score w n y ≤ score w n x := hm hy
  rw [score_eq w hn y ha ht hy.2.2.1, he, show y.2.1 = a from rfl, hc] at h
  exact h

theorem recover (hw : Good w) (hu : Tendsto u atTop atTop) (hx : x ∈ space w) :
    ∃ y : ℕ → Trial, Tendsto y atTop (𝓝 x) ∧
      (∀ᶠ j in atTop, y j ∈ domain w (u j)) ∧
      Tendsto (fun j ↦ score w (u j) (y j)) atTop (𝓝 (objective w x)) := by
  let d (b : Bool) (D : ℝ) (j : ℕ) := base false w b + D - start false w (u j) b
  have hd (b : Bool) (D : ℝ) : Tendsto (d b D) atTop (𝓝 D) := by
    simpa using! (((start_limit hw false b).comp hu).const_sub (base false w b + D))
  let y (j : ℕ) : Trial := ((d true x.1.1 j,d false x.1.2 j),x.2)
  have hy : Tendsto y atTop (𝓝 x) :=
    ((hd true x.1.1).prodMk_nhds (hd false x.1.2)).prodMk_nhds tendsto_const_nhds
  refine ⟨y, hy, ?_, ?_⟩
  · have hn : Tendsto (fun j ↦ (u j : ℝ)) atTop atTop := tendsto_natCast_atTop_atTop.comp hu
    filter_upwards [hn.eventually (eventually_ge_atTop x.2.2),
      (width_limit hu hy).eventually (lt_mem_nhds zero_lt_one)] with j hj hW
    refine ⟨hx.1, ⟨hx.2.1,hj⟩, hW, ?_, ?_⟩
    · intro h
      simp only [y, d, add_sub_cancel]
      linarith only [hx.2.2.1 h]
    · intro h
      simp only [y, d, add_sub_cancel]
      linarith only [hx.2.2.2 h]
  · obtain ⟨v,hv,_,he⟩ := majorant hw hu hy hx.1 hx.2.1 (Eventually.of_forall fun _ ↦ hx.2.1)
    exact hv.congr' (he.mono fun _ h ↦ (h rfl).symm)

/-- Every cluster point of sample maxima is feasible and optimal.
The values converge even if the maximizing fraction is unidentified. -/
theorem cluster (hw : Good w) (hu : Tendsto u atTop atTop) (hz : Tendsto z atTop (𝓝 x))
    (hf : ∀ᶠ j in atTop, z j ∈ domain w (u j))
    (hm : ∀ᶠ j in atTop, IsMaxOn (score w (u j)) (domain w (u j)) (z j)) :
    x ∈ space w ∧ IsMaxOn (objective w) (space w) x ∧
      Tendsto (fun j ↦ score w (u j) (z j)) atTop (𝓝 (objective w x)) := by
  have ha := hz.snd_nhds.fst_nhds
  have hb := hz.snd_nhds.snd_nhds
  have hr := isClosed_Icc.mem_of_tendsto ha (hf.mono fun j h ↦ h.1)
  have ht' : ∀ᶠ j in atTop, 0 ≤ (z j).2.2 := hf.mono fun j h ↦ h.2.1.1
  have ht := ge_of_tendsto hb ht'
  have hW := width_limit hu hz
  have hH := height_limit hu hz ht ht'
  have comp (a : Trial) (ha : a ∈ space w) :
      ∃ f : ℕ → ℝ, Tendsto f atTop (𝓝 (objective w a)) ∧
        ∀ᶠ j in atTop, f j ≤ score w (u j) (z j) := by
    obtain ⟨y,_,hy,he⟩ := recover hw hu ha
    exact ⟨_,he,(hy.and hm).mono fun _ h ↦ h.2 h.1⟩
  let a : Trial := ((-base false w true,-base false w false),0,0)
  have ha' : a ∈ space w := by simp [a,space]
  obtain ⟨f,hf',hle⟩ := comp a ha'
  have hupp := (hH.sub hf').eventually (gt_mem_nhds (lt_add_one _))
  let C := -(x.1.1+x.1.2) + eulerMascheroniConstant*x.2.2 - objective w a + 1
  have hcost : ∀ᶠ j in atTop,
      cost w true (u j) (z j).2.1 (width (u j) (z j)) (z j).1.1 (z j).2.2 ≤ C ∧
      cost w false (u j) (1-(z j).2.1) (width (u j) (z j)) (z j).1.2 (z j).2.2 ≤ C := by
    filter_upwards [hupp,hle] with j hj hk
    change height (u j) (z j) - f j < C at hj
    unfold score at hk
    have hsum := (le_sub_comm.mp hk).trans hj.le
    exact ⟨(le_add_of_nonneg_right (nonneg ..)).trans hsum,
      (le_add_of_nonneg_left (nonneg ..)).trans hsum⟩
  have hx : x ∈ space w := by
    refine ⟨hr,ht,contact_limit hw hu ha hW hz.fst_nhds.fst_nhds hb ?_ (hcost.mono fun _ h ↦ h.1),
      contact_limit hw hu (ha.const_sub 1) hW hz.fst_nhds.snd_nhds hb ?_
        (hcost.mono fun _ h ↦ h.2)⟩
    · exact hf.mono fun j h ↦ ⟨h.1.1,h.2.2.1,h.2.1,h.2.2.2.1⟩
    · exact hf.mono fun j h ↦ ⟨sub_nonneg.mpr h.1.2,h.2.2.1,h.2.1,h.2.2.2.2⟩
  obtain ⟨v,hv,hv',_⟩ := majorant hw hu hz hr ht ht'
  obtain ⟨g,hg,hg'⟩ := comp x hx
  refine ⟨hx,?_,tendsto_of_tendsto_of_tendsto_of_le_of_le' hg hv hg' (.of_forall hv')⟩
  intro y hy
  obtain ⟨k,hk,hk'⟩ := comp y hy
  exact le_of_tendsto_of_tendsto hk hv (hk'.mono fun j h ↦ h.trans (hv' j))

end Asymptotics.SgedFree
