module

public import UnivariateML.Family.ZipfMandelbrotExponent
public import Mathlib.Analysis.Calculus.DSlope
import Mathlib.Analysis.SpecialFunctions.Pow.Continuity
import Mathlib.Analysis.SpecialFunctions.Log.Deriv
import Mathlib.Tactic

set_option linter.style.header false

/-!
# A compact parameter set for both signs of the Zipf–Mandelbrot power

Write t = 1/(v+2), w = (1-t)^|s| and u = exp(-t |s|). For t in (0,1)
and w in (0,1] the third coordinate is determined by the first two.
The point t = 1, w = 0 opens into a full interval of limiting u values.

## Deviations

This module treats the exact finite-rank domain with no artificial bounds
on power or shift. Boundary points are limiting parameters.
-/

@[expose] public section

open Real Set Filter Topology

namespace UnivariateML.ZipfMandelbrot.Compact

noncomputable section

def slopeLog (a : ℝ) := dslope (fun x : ℝ ↦ log (1 + a*x)) 0

theorem slope_zero (a : ℝ) : slopeLog a 0 = a := by
  unfold slopeLog
  rw [dslope_same]
  simpa using (((hasDerivAt_id' (0 : ℝ)).const_mul a).const_add 1).log (by simp) |>.deriv

theorem slope_eq {t : ℝ} (ht : t ≠ 0) (a : ℝ) :
    slopeLog a t = log (1 + a * t) / t := by
  rw [slopeLog, dslope_of_ne _ ht, slope_def_field]
  simp

theorem slope_cont {t a : ℝ} (h : 0 < 1 + a * t) : ContinuousAt (slopeLog a) t := by
  unfold slopeLog
  by_cases ht : t = 0
  · subst t
    exact continuousAt_dslope_same.mpr
      ((((hasDerivAt_id' (0 : ℝ)).const_mul a).const_add 1).log (by simp)).differentiableAt
  exact (continuousAt_dslope_of_ne ht).mpr
    ((continuousAt_const.add (continuousAt_const.mul continuousAt_id)).log h.ne')

def rho (t : ℝ) := (-slopeLog (-1) t)⁻¹

theorem rho_zero : rho 0 = 1 := by simp [rho, slope_zero]

theorem rho_one : rho 1 = 0 := by simp [rho, slope_eq one_ne_zero]

theorem rho_eq {t : ℝ} (ht : t ≠ 0) : rho t = t / -log (1-t) := by
  rw [rho, slope_eq ht, ← neg_div, inv_div]
  ring_nf

theorem rho_pos {t : ℝ} (ht : t ∈ Ico (0 : ℝ) 1) : 0 < rho t := by
  rcases ht.1.eq_or_lt with he | he
  · rw [← he,rho_zero]
    exact zero_lt_one
  rw [rho_eq he.ne']
  exact div_pos he (neg_pos.mpr (log_neg (by linarith [ht.2]) (by linarith)))

theorem rho_cont : ContinuousOn rho (Icc 0 1) := by
  intro t ht
  rcases ht.2.eq_or_lt with he | he
  · subst t
    have hlim : Tendsto (fun t : ℝ ↦ 1-t) (𝓝[<] 1) (𝓝[>] 0) := by
      apply tendsto_nhdsWithin_iff.mpr
      refine ⟨?_,?_⟩
      · simpa using (tendsto_const_nhds (x := (1:ℝ))).sub
          (tendsto_id.mono_left (nhdsWithin_le_nhds (s := Iio (1:ℝ)) (a := 1)))
      · filter_upwards [self_mem_nhdsWithin] with y hy
        exact sub_pos.mpr hy
    have hg := tendsto_neg_atBot_atTop.comp (tendsto_log_nhdsGT_zero.comp hlim)
    have hr : ContinuousWithinAt rho (Iio 1) 1 := by
      rw [ContinuousWithinAt,rho_one]
      have hu : Tendsto id (𝓝[<] (1:ℝ)) (𝓝 1) := nhdsWithin_le_nhds
      have hh := hu.mul (tendsto_inv_atTop_zero.comp hg)
      rw [mul_zero] at hh
      refine hh.congr' ?_
      filter_upwards [mem_nhdsWithin_of_mem_nhds (lt_mem_nhds zero_lt_one)] with y hy
      rw [rho_eq (ne_of_gt hy), div_eq_mul_inv]
      rfl
    exact hr.insert.mono fun x hx ↦ hx.2.eq_or_lt.imp (fun h ↦ h) (fun h ↦ h)
  · exact (((slope_cont (a := -1) (t := t) (by linarith)).neg).inv₀
      (fun h ↦ (rho_pos ⟨ht.1,he⟩).ne' (by
        change -slopeLog (-1) t = 0 at h
        rw [rho,h,inv_zero]))).continuousWithinAt

abbrev Box := ℝ × ℝ × ℝ

def triple (t s : ℝ) : Box := (t,(1-t)^s,exp (-t*s))

def core := {p : Box | ∃ t ∈ Ioo (0 : ℝ) 1, ∃ s : ℝ, 0 ≤ s ∧ triple t s = p}

def cube : Set Box := Icc 0 1 ×ˢ Icc 0 1 ×ˢ Icc 0 1

theorem core_sub : closure core ⊆ cube := by
  apply closure_minimal _ (isClosed_Icc.prod (isClosed_Icc.prod isClosed_Icc))
  rintro _ ⟨t,ht,s,hs,rfl⟩
  have h₀ : 0 < 1-t := sub_pos.mpr ht.2
  refine ⟨Ioo_subset_Icc_self ht, ⟨(rpow_pos_of_pos h₀ s).le,?_⟩, (exp_pos _).le,?_⟩
  · exact rpow_le_one h₀.le (by linarith [ht.1]) hs
  · exact exp_le_one_iff.mpr (mul_nonpos_of_nonpos_of_nonneg (neg_nonpos.mpr ht.1.le) hs)

theorem compact : IsCompact (closure core) :=
  (isCompact_Icc.prod (isCompact_Icc.prod isCompact_Icc)).of_isClosed_subset
    isClosed_closure core_sub

theorem relation {p : Box} (hp : p ∈ core) : p.2.2 = p.2.1 ^ rho p.1 := by
  rcases hp with ⟨t,ht,s,_,rfl⟩
  change exp (-t*s) = ((1-t)^s) ^ rho t
  have h : 0 < 1 - t := sub_pos.mpr ht.2
  have hn : log (1-t) ≠ 0 := (log_neg h (by linarith [ht.1])).ne
  rw [Real.rpow_def_of_pos (rpow_pos_of_pos h s), Real.log_rpow h, rho_eq ht.1.ne']
  congr 1
  field_simp

theorem core_graph {t w : ℝ} (ht : t ∈ Ioo (0 : ℝ) 1) (hw : w ∈ Ioc (0 : ℝ) 1) :
    (t,w,w ^ rho t) ∈ core := by
  have h : 0 < 1-t := sub_pos.mpr ht.2
  have hn := log_neg h (by linarith [ht.1])
  let s := log w / log (1-t)
  have hs : 0 ≤ s := div_nonneg_of_nonpos (log_nonpos hw.1.le hw.2) hn.le
  have he : (1-t)^s = w := by
    rw [Real.rpow_def_of_pos h, show log (1-t) * s = log w from mul_div_cancel₀ _ hn.ne,
      exp_log hw.1]
  have hh : exp (-t*s) = ((1-t)^s)^rho t := relation (show triple t s ∈ core from
    ⟨t,ht,s,hs,rfl⟩)
  exact ⟨t,ht,s,hs,by simp only [triple,hh,he]⟩

def graph (q : ℝ × ℝ) : Box := (q.1,q.2,q.2 ^ rho q.1)

theorem cont_graph (q : ℝ × ℝ) (hq : q ∈ Icc (0 : ℝ) 1 ×ˢ Icc (0 : ℝ) 1)
    (ha : q.1 < 1 ∨ 0 < q.2) :
    ContinuousWithinAt graph (Icc 0 1 ×ˢ Icc 0 1) q := by
  have hf : ContinuousWithinAt Prod.fst (Icc (0 : ℝ) 1 ×ˢ Icc (0 : ℝ) 1) q :=
    continuous_fst.continuousWithinAt
  have h := (rho_cont q.1 hq.1).comp hf (fun _ hu ↦ hu.1)
  have hc : ContinuousWithinAt Prod.snd (Icc (0 : ℝ) 1 ×ˢ Icc (0 : ℝ) 1) q :=
    continuous_snd.continuousWithinAt
  exact hf.prodMk (hc.prodMk (hc.rpow h
    (ha.elim (fun ht ↦ Or.inr (rho_pos ⟨hq.1.1,ht⟩)) (fun hw ↦ Or.inl hw.ne'))))

theorem graph_mem {t w : ℝ} (ht : t ∈ Icc (0 : ℝ) 1) (hw : w ∈ Icc (0 : ℝ) 1)
    (ha : t < 1 ∨ 0 < w) : (t,w,w ^ rho t) ∈ closure core := by
  have hc := cont_graph (t,w) ⟨ht,hw⟩ ha
  have hs : (t,w) ∈ closure (Ioo (0 : ℝ) 1 ×ˢ Ioo (0 : ℝ) 1) := by
    rw [closure_prod_eq, closure_Ioo zero_lt_one.ne]
    exact ⟨ht,hw⟩
  exact (hc.mono (prod_mono Ioo_subset_Icc_self Ioo_subset_Icc_self)).mem_closure hs
    (fun _ h ↦ core_graph h.1 ⟨h.2.1,h.2.2.le⟩)

theorem edge_mem {u : ℝ} (hu : u ∈ Icc (0 : ℝ) 1) :
    ((1,0,u) : Box) ∈ closure core := by
  have hc : Continuous (fun u : ℝ ↦ ((1,0,u) : Box)) := by fun_prop
  have hs : u ∈ closure (Ioo (0 : ℝ) 1) := by rwa [closure_Ioo zero_lt_one.ne]
  have hi := mem_closure_image hc.continuousAt hs
  exact (closure_minimal (by
    rintro _ ⟨v,hv,rfl⟩
    let s := -log v
    have hp : 0 < s := neg_pos.mpr (log_neg hv.1 hv.2)
    have hd : Continuous (fun t ↦ triple t s) :=
      continuous_id.prodMk (((continuous_const.sub continuous_id).rpow_const
        (fun _ ↦ Or.inr hp.le)).prodMk (by fun_prop))
    have hq : (1 : ℝ) ∈ closure (Ioo (0 : ℝ) 1) := by
      rw [closure_Ioo zero_lt_one.ne]
      exact right_mem_Icc.mpr zero_le_one
    have he : triple 1 s = (1,0,v) := by
      simp only [triple,sub_self,Real.zero_rpow hp.ne',neg_one_mul]
      simp [s,exp_log hv.1]
    change (1,0,v) ∈ closure core
    rw [← he]
    exact hd.continuousWithinAt.mem_closure hq (fun t ht ↦ ⟨t,ht,s,hp.le,rfl⟩))
    (isClosed_closure (s := core))) hi

theorem relation_closure {p : Box} (hp : p ∈ closure core)
    (ha : p.1 < 1 ∨ 0 < p.2.1) : p.2.2 = p.2.1 ^ rho p.1 := by
  have hb := core_sub hp
  have := mem_closure_iff_nhdsWithin_neBot.mp hp
  have hf : ContinuousWithinAt (fun q : Box ↦ (q.1,q.2.1)) core p := by fun_prop
  have hc := (cont_graph (p.1,p.2.1) ⟨hb.1,hb.2.1⟩ ha).comp (f := fun q : Box ↦ (q.1,q.2.1)) hf (by
    intro x hx
    have hb' := core_sub (subset_closure hx)
    exact ⟨hb'.1,hb'.2.1⟩)
  have he : p = graph (p.1,p.2.1) := by
    refine tendsto_nhds_unique (tendsto_id.mono_left nhdsWithin_le_nhds) (hc.tendsto.congr' ?_)
    filter_upwards [self_mem_nhdsWithin] with x hx
    exact Prod.ext rfl (Prod.ext rfl (relation hx).symm)
  exact congrArg (fun x : Box ↦ x.2.2) he

/-- The four limiting families, including duplicate extreme point masses. -/
def faces : Set Box := {p | p ∈ cube ∧
  ((p.1 = 0 ∧ p.2.2 = p.2.1) ∨ (p.1 = 1 ∧ p.2.1 = 0) ∨
   (p.1 = 1 ∧ p.2.2 = 1) ∨ (p.2.1 = 0 ∧ p.2.2 = 0))}

theorem closure_eq : closure core = core ∪ faces := by
  apply Set.Subset.antisymm _ (union_subset subset_closure ?_)
  · rintro ⟨t,w,u⟩ hp
    obtain ⟨ht,hw,hu⟩ : t ∈ Icc (0 : ℝ) 1 ∧ w ∈ Icc (0 : ℝ) 1 ∧ u ∈ Icc (0 : ℝ) 1 :=
      core_sub hp
    rcases ht.2.eq_or_lt with h | h
    · subst t
      right
      refine ⟨core_sub hp,?_⟩
      rcases hw.1.eq_or_lt with hw' | hw'
      · exact Or.inr (Or.inl ⟨rfl,hw'.symm⟩)
      · have he : u = w ^ rho 1 := relation_closure hp (Or.inr hw')
        exact Or.inr (Or.inr (Or.inl ⟨rfl,by simpa [rho_one] using he⟩))
    have he : u = w ^ rho t := relation_closure hp (Or.inl h)
    rcases ht.1.eq_or_lt with ht' | ht'
    · subst t
      exact Or.inr ⟨core_sub hp,Or.inl ⟨rfl,by simpa [rho_zero] using he⟩⟩
    rcases hw.1.eq_or_lt with hw' | hw'
    · subst w
      rw [Real.zero_rpow (rho_pos ⟨ht.1,h⟩).ne'] at he
      exact Or.inr ⟨core_sub hp,Or.inr (Or.inr (Or.inr ⟨rfl,he⟩))⟩
    · rw [he]
      exact Or.inl (core_graph ⟨ht',h⟩ ⟨hw',hw.2⟩)
  · rintro ⟨t,w,u⟩ ⟨hc,h⟩
    obtain ⟨ht,hw,hu⟩ : t ∈ Icc (0 : ℝ) 1 ∧ w ∈ Icc (0 : ℝ) 1 ∧ u ∈ Icc (0 : ℝ) 1 := hc
    change (t = 0 ∧ u = w) ∨ (t = 1 ∧ w = 0) ∨ (t = 1 ∧ u = 1) ∨ (w = 0 ∧ u = 0) at h
    rcases h with ⟨rfl,rfl⟩ | ⟨rfl,rfl⟩ | ⟨rfl,rfl⟩ | ⟨rfl,rfl⟩
    · simpa [rho_zero] using graph_mem ht hw (Or.inl zero_lt_one)
    · exact edge_mem hu
    · rcases hw.1.eq_or_lt with h | h
      · subst w
        exact edge_mem hu
      · simpa [rho_one] using graph_mem ht hw (Or.inr h)
    · rcases ht.2.eq_or_lt with h | h
      · subst t
        exact edge_mem hu
      · simpa [Real.zero_rpow (rho_pos ⟨ht.1,h⟩).ne'] using graph_mem ht hw (Or.inl h)

end
end UnivariateML.ZipfMandelbrot.Compact
end
