module

public import Asymptotics.Families.SgedMeanBeat
public import Asymptotics.Families.SgedMeanFraction
public import Asymptotics.Families.SgedMeanHard
public import Asymptotics.Families.SgedMeanReport
public import Asymptotics.Families.SgedMeanSelector
public import Asymptotics.Families.SgedMeanTight
public import Asymptotics.Families.SgedMeanUnique
public import Asymptotics.Families.SgedMeanWindow

set_option linter.style.header false

/-! # The joint limiting decision for SGED with mean held

Identify the maximizing point on the marked race. Along every convergent
sequence of successful fits, even at zero limiting temperature, recover
the fraction and record the gain over the best centered uniform interval.

## Deviations

This step is pathwise on compact sets. The exact uniform indicator is
distinct from the indicator of zero limiting temperature. We do not
record which half-family, if any, wins exactly at finite sample size.
-/

@[expose] public section
open Set Filter Topology MeasureTheory
namespace Asymptotics.SgedMean
open BhattRace BhattExperiment
open SgedFree (Trial row)

def Identified (w : Path) : Prop :=
  ∀ x ∈ space w, IsMaxOn (criterion w) (space w) x → x = winner w

theorem identified : ∀ᵐ w ∂law, Good w ∧ Identified w := by
  have h := ae_unique measurable_value (fun _ hw ↦ value_isLUB hw (exists_max hw))
  filter_upwards [good_ae,h] with w hw hu
  obtain ⟨hx,hm⟩ := spec hw (exists_max hw)
  exact ⟨hw,fun x ha hb ↦ hu x _ ha hb hx hm⟩

noncomputable def full {n : ℕ} (y : Fin n → ℝ) (x : Trial) :=
  (summary y x, hardReport y, SgedData.ll y x - (hardReport y).2,
    if x.2.2 = 0 then (1 : ℝ) else 0)

noncomputable def target (w : Path) :=
  (result w (winner w), hardResult w, value w - (hardResult w).2, (0 : ℝ))

theorem full_meas (n : ℕ) : Measurable (Function.uncurry (full (n := n))) := by
  have h := summary_meas n
  have hk : Measurable (fun d : (Fin n → ℝ) × Trial ↦ hardReport d.1) :=
    (hardReport_meas n).comp measurable_fst
  exact h.prodMk (hk.prodMk ((h.snd.snd.fst.sub hk.snd).prodMk
    (Measurable.ite (measurableSet_eq_fun measurable_snd.snd.snd measurable_const)
      measurable_const measurable_const)))

theorem full_perm {n : ℕ} (σ : Equiv.Perm (Fin n)) (y : Fin n → ℝ) (x : Trial) :
    full (y ∘ σ) x = full y x := by
  rw [full,full,summary_perm,hardReport_perm,SgedData.ll_perm]

theorem target_meas : Measurable target := by
  have h := measurable_winner
  have hf := measurable_fraction.comp (measurable_id.prodMk h)
  have hr : Measurable (fun w ↦ result w (winner w)) := by
    unfold result
    refine Measurable.prodMk ?_ ((hf.prodMk (h.snd.fst.add h.snd.snd)).prodMk
      (measurable_value.prodMk ?_)) <;> fun_prop
  exact hr.prodMk (hardResult_meas.prodMk
    ((measurable_value.sub hardResult_meas.snd).prodMk measurable_const))

theorem converge {w : Path} (hw : Good w) (hi : Identified w)
    {u : ℕ → ℕ} {z : ℕ → Trial} {x : Trial}
    (hu : Tendsto u atTop atTop) (hz : Tendsto z atTop (𝓝 x))
    (hf : ∀ᶠ j in atTop, fits w (u j) (z j)) :
    Tendsto (fun j ↦ full (row w (u j)) (z j)) atTop (𝓝 (target w)) := by
  have ht : ∀ᶠ j in atTop, 0 < (z j).2.2 := by
    filter_upwards [hf,hu.eventually (eventually_positive hw (base_ne hw))] with j hj h
    exact h _ hj
  have he := fraction_eq hw (base_ne hw) hu hz hf ht
  obtain ⟨hx,hm,h⟩ := report_limit hw hu hz hf he
  rw [hi _ hx hm] at h
  have hk := (hardReport_limit hw).comp hu
  have hd : Tendsto (fun j ↦ if (z j).2.2 = 0 then (1 : ℝ) else 0) atTop (𝓝 0) :=
    tendsto_const_nhds.congr' (ht.mono fun _ hj ↦ (ite_eq_right hj.ne').symm)
  simp only [full,summary_eq,SgedData.ll_eq]
  exact h.prodMk_nhds (hk.prodMk_nhds ((h.snd_nhds.snd_nhds.fst_nhds.sub
    hk.snd_nhds).prodMk_nhds hd))

theorem selection {w : Path} (hw : Good w) (hi : Identified w)
    {K : Set Trial} (hK : IsCompact K) {U : Set _} (hU : U ∈ 𝓝 (target w)) :
    ∀ᶠ n in atTop, ∀ y ∈ K, fits w n y → full (row w n) y ∈ U := by
  by_contra h
  obtain ⟨a,ha,hb⟩ := extraction_of_frequently_atTop (not_eventually.mp h)
  push Not at hb
  choose y hy hf hbad using hb
  obtain ⟨q,_,v,hv,ht⟩ := hK.tendsto_subseq hy
  have hc := converge hw hi (ha.tendsto_atTop.comp hv.tendsto_atTop) ht
    (.of_forall fun j ↦ hf (v j))
  obtain ⟨j,hj⟩ := (hc.eventually hU).exists
  exact hbad (v j) hj

end Asymptotics.SgedMean
