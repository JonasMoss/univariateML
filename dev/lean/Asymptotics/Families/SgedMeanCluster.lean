module

public import Asymptotics.Families.SgedMean

set_option linter.style.header false

/-! # Recovering SGED trials and maxima under a mean constraint

Both adjusted endpoints must move together. Shifting their common
displacement by the larger of the two first-mark errors protects both
hard contacts. The inverse moment chart then enforces the sample mean
exactly, without changing either temperature.

## Deviations

The result concerns convergent subsequences on good marked paths.
Existence of sample maxima, compact containment and uniqueness of the
limiting maximizer are separate questions.
-/

@[expose] public section
open Real Set Filter Topology
namespace Asymptotics.SgedMean
open BhattRace BhattExperiment Rate2EndpointCriterion
open SgedFree (Trial temps score cost height width majorant height_limit contact_limit)
open SgedFreeMoments (out out_zero out_limit out_held)

variable {w : Path} {u : ℕ → ℕ} {z : ℕ → Trial} {x : Trial} {a : Pt}

theorem fraction_spec (ha : a ∈ space w) :
    fraction w a ∈ Icc (0 : ℝ) 1 ∧
    fraction w a * (a.2.1 + a.2.2) = a.2.1 ∧
    (1 - fraction w a) * (a.2.1 + a.2.2) = a.2.2 := by
  have ht := add_nonneg ha.1 ha.2.1
  have hp : fraction w a ∈ Icc (0 : ℝ) 1 ∧ fraction w a * (a.2.1 + a.2.2) = a.2.1 := by
    rw [fraction]
    rcases ht.eq_or_lt with h | h
    · rw [ite_eq_left h.symm, ← h, mul_zero]
      refine ⟨?_, by linarith only [ha.1,ha.2.1,h]⟩
      split <;> simp
    · rw [ite_eq_right h.ne']
      exact ⟨⟨div_nonneg ha.1 ht, (div_le_one h).mpr (le_add_of_nonneg_right ha.2.1)⟩,
        div_mul_cancel₀ _ h.ne'⟩
  exact ⟨hp.1,hp.2,by rw [sub_mul,one_mul,hp.2,add_sub_cancel_left]⟩

theorem recover (hw : Good w) (hu : Tendsto u atTop atTop) (ha : a ∈ space w) :
    ∃ y : ℕ → Trial, Tendsto (fun j ↦ point (y j)) atTop (𝓝 a) ∧
      (∀ᶠ j in atTop, y j ∈ domain w (u j)) ∧
      Tendsto (fun j ↦ score w (u j) (y j)) atTop (𝓝 (criterion w a)) := by
  let r := fraction w a
  let t := a.2.1 + a.2.2
  let err (b : Bool) (j : ℕ) := base false w b - start false w (u j) b
  let d (j : ℕ) := a.1 + max (err true j) (err false j)
  have he (b : Bool) : Tendsto (err b) atTop (𝓝 0) := by
    simpa using! ((start_limit hw false b).comp hu).const_sub (base false w b)
  have hd : Tendsto d atTop (𝓝 a.1) := by
    simpa using! ((he true).max (he false)).const_add a.1
  obtain ⟨hr,hp,hq⟩ := fraction_spec ha
  have ht : 0 ≤ t := add_nonneg ha.1 ha.2.1
  let y (j : ℕ) : Trial := ((out (u j) (d j) (d j) r t,out (u j) (d j) (d j) (1-r) t),r,t)
  let v : Trial :=
    ((a.1 + eulerMascheroniConstant*a.2.1,a.1 + eulerMascheroniConstant*a.2.2),r,t)
  have hy : Tendsto y atTop (𝓝 v) := by
    have hl := out_limit (a := fun _ ↦ r) (b := fun _ ↦ t) hu hd hd tendsto_const_nhds
      (P := a.2.1) (by rw [← hp]; exact tendsto_const_nhds)
    have hr' := out_limit (a := fun _ ↦ 1-r) (b := fun _ ↦ t) hu hd hd tendsto_const_nhds
      (P := a.2.2) (by rw [← hq]; exact tendsto_const_nhds)
    exact (hl.prodMk_nhds hr').prodMk_nhds tendsto_const_nhds
  refine ⟨y,?_,?_,?_⟩
  · have hl := hy.fst_nhds.fst_nhds.sub_const (eulerMascheroniConstant*a.2.1)
    simpa only [y,v,r,t,point,temps,hp,hq,add_sub_cancel_right] using!
      hl.prodMk_nhds (tendsto_const_nhds (x := a.2))
  · have hn : Tendsto (fun j ↦ (u j : ℝ)) atTop atTop := tendsto_natCast_atTop_atTop.comp hu
    filter_upwards [hn.eventually (eventually_ge_atTop t),
      (SgedFree.width_limit hu hy).eventually (lt_mem_nhds zero_lt_one),
      hu.eventually (eventually_gt_atTop 0)] with j hj hW hn'
    refine ⟨⟨hr,⟨ht,hj⟩,hW,?_,?_⟩,(out_held hn' ht).mpr rfl⟩
    · intro h
      change r*t = 0 at h
      change 0 ≤ _ + out _ _ _ r t
      rw [out_zero h]
      have hh := ha.2.2.1 (hp.symm.trans h)
      have hb := le_max_left (err true j) (err false j)
      dsimp only [d,err] at hb ⊢
      linarith only [hh,hb]
    · intro h
      change (1-r)*t = 0 at h
      change 0 ≤ _ + out _ _ _ (1-r) t
      rw [out_zero h]
      have hh := ha.2.2.2 (hq.symm.trans h)
      have hb := le_max_right (err true j) (err false j)
      dsimp only [d,err] at hb ⊢
      linarith only [hh,hb]
  · obtain ⟨f,hf,_,he'⟩ := majorant hw hu hy hr ht (Eventually.of_forall fun _ ↦ ht)
    have hv : SgedFree.objective w v = criterion w a := by
      simp only [SgedFree.objective,criterion,v,r,t,hp,hq]
      ring
    rw [hv] at hf
    exact hf.congr' (he'.mono fun _ h ↦ (h rfl).symm)

theorem point_spec (hx : x ∈ SgedFree.space w)
    (he : x.1.1 - eulerMascheroniConstant * (temps x).1 =
      x.1.2 - eulerMascheroniConstant * (temps x).2) :
    point x ∈ space w ∧ SgedFree.objective w x = criterion w (point x) := by
  refine ⟨⟨mul_nonneg hx.1.1 hx.2.1,mul_nonneg (sub_nonneg.mpr hx.1.2) hx.2.1,?_,?_⟩,?_⟩
  · intro h
    change (temps x).1 = 0 at h
    simpa only [point,h,mul_zero,sub_zero] using! hx.2.2.1 h
  · intro h
    change (temps x).2 = 0 at h
    simpa only [point,he,h,mul_zero,sub_zero] using! hx.2.2.2 h
  · have he' : x.1.1 - eulerMascheroniConstant * (temps x).1 +
        eulerMascheroniConstant * (temps x).2 = x.1.2 := by rw [he,sub_add_cancel]
    simp only [SgedFree.objective,criterion,point,sub_add_cancel,he']
    simp only [temps] at he ⊢
    congr 1
    linarith only [he]

/-- Every convergent subsequence of constrained fits maximizes the
common-displacement criterion, with convergence of the optimal values. -/
theorem cluster (hw : Good w) (hu : Tendsto u atTop atTop) (hz : Tendsto z atTop (𝓝 x))
    (hf : ∀ᶠ j in atTop, fits w (u j) (z j)) :
    point x ∈ space w ∧ IsMaxOn (criterion w) (space w) (point x) ∧
      Tendsto (fun j ↦ score w (u j) (z j)) atTop (𝓝 (criterion w (point x))) := by
  have hd : ∀ᶠ j in atTop, z j ∈ SgedFree.domain w (u j) := hf.mono fun _ h ↦ h.1.1
  have ha := hz.snd_nhds.fst_nhds
  have hb := hz.snd_nhds.snd_nhds
  have hr := isClosed_Icc.mem_of_tendsto ha (hd.mono fun _ h ↦ h.1)
  have ht' : ∀ᶠ j in atTop, 0 ≤ (z j).2.2 := hd.mono fun _ h ↦ h.2.1.1
  have ht := ge_of_tendsto hb ht'
  have hW := SgedFree.width_limit hu hz
  have hH := height_limit hu hz ht ht'
  have comp (a : Pt) (ha : a ∈ space w) :
      ∃ f : ℕ → ℝ, Tendsto f atTop (𝓝 (criterion w a)) ∧
        ∀ᶠ j in atTop, f j ≤ score w (u j) (z j) := by
    obtain ⟨y,_,hy,he⟩ := recover hw hu ha
    exact ⟨_,he,(hy.and hf).mono fun _ h ↦ h.2.2 h.1⟩
  let a : Pt := (-min (base false w true) (base false w false),0,0)
  have ha' : a ∈ space w := by simp [a,space,← sub_eq_add_neg]
  obtain ⟨f,hf',hle⟩ := comp a ha'
  have hupp := (hH.sub hf').eventually (gt_mem_nhds (lt_add_one _))
  let C := -(x.1.1+x.1.2) + eulerMascheroniConstant*x.2.2 - criterion w a + 1
  have hcost : ∀ᶠ j in atTop,
      cost w true (u j) (z j).2.1 (width (u j) (z j)) (z j).1.1 (z j).2.2 ≤ C ∧
      cost w false (u j) (1-(z j).2.1) (width (u j) (z j)) (z j).1.2 (z j).2.2 ≤ C := by
    filter_upwards [hupp,hle] with j hj hk
    change height (u j) (z j) - f j < C at hj
    unfold score at hk
    have hsum := (le_sub_comm.mp hk).trans hj.le
    exact ⟨(le_add_of_nonneg_right (SgedFree.nonneg ..)).trans hsum,
      (le_add_of_nonneg_left (SgedFree.nonneg ..)).trans hsum⟩
  have hx : x ∈ SgedFree.space w := by
    refine ⟨hr,ht,contact_limit hw hu ha hW hz.fst_nhds.fst_nhds hb ?_ (hcost.mono fun _ h ↦ h.1),
      contact_limit hw hu (ha.const_sub 1) hW hz.fst_nhds.snd_nhds hb ?_
        (hcost.mono fun _ h ↦ h.2)⟩
    · exact hd.mono fun _ h ↦ ⟨h.1.1,h.2.2.1,h.2.1,h.2.2.2.1⟩
    · exact hd.mono fun _ h ↦ ⟨sub_nonneg.mpr h.1.2,h.2.2.1,h.2.1,h.2.2.2.2⟩
  have he := SgedFreeMoments.held hu hz.fst_nhds.fst_nhds hz.fst_nhds.snd_nhds
    (ha.mul hb) ((ha.const_sub 1).mul hb) (hf.mono fun _ h ↦ h.1.2)
  obtain ⟨hp,he'⟩ := point_spec hx he
  obtain ⟨v,hv,hv',_⟩ := majorant hw hu hz hr ht ht'
  rw [he'] at hv
  obtain ⟨g,hg,hg'⟩ := comp (point x) hp
  refine ⟨hp,?_,tendsto_of_tendsto_of_tendsto_of_le_of_le' hg hv hg' (.of_forall hv')⟩
  intro y hy
  obtain ⟨k,hk,hk'⟩ := comp y hy
  exact le_of_tendsto_of_tendsto hk hv (hk'.mono fun j h ↦ h.trans (hv' j))

end Asymptotics.SgedMean
