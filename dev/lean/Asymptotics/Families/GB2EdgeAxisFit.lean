module

public import Asymptotics.Families.GB2EdgeAxisScore
public import Asymptotics.Families.GB2EdgeResult

set_option linter.style.header false

/-! # Extracting competing interior fits at a GB2 boundary

A failure of an open-axis decision can only arise from a subsequence
of interior winners. This step records the limits of both widths and
the centered contact in fitted-rate coordinates.

## Deviations

In addition to the comparisons at fixed local trials in CoupledFit,
the fit must maximize over the edge chart at its own rate. This supplies
comparison with moving boundary trials, including data-dependent joins.
-/

@[expose] public section
open Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GB2Edge
noncomputable section

def ExactFit (F : ℕ → Path → Statistic) (x : Path) : Prop :=
  ∃ (ρ : ℕ → ℝ) (p : ℕ → Option Trial),
    FreeFit (marks x) id ρ (hardRate (marks x)) p ∧
    (∀ᶠ n in atTop, Wins (sample (marks x) n (ρ n)) (p n)) ∧
    ∀ᶠ n in atTop, F n x =
      (x 0, report (ρ n) (improvement (marks x) n (ρ n)) (p n), ρ n)

variable {F : ℕ → Path → Statistic} {x : Path}

theorem ExactFit.coupled (hc : ExactFit F x) : CoupledFit F x := by
  obtain ⟨ρ,p,hp,_,he⟩ := hc
  exact ⟨ρ,p,hp,he⟩

/-- Consistency and actual maximization of the joint chart imply both
the fixed comparisons and the moving comparisons. -/
theorem exact_of_global (h : Arrival (marks x)) {ρ : ℕ → ℝ} {p : ℕ → Option Trial}
    (hρ : ∀ n, 0 < ρ n) (tρ : Tendsto ρ atTop (𝓝 1))
    (hs : Tendsto (fun n ↦ width (p n) / (n : ℝ)) atTop (𝓝 0))
    (hw : ∀ᶠ n in atTop, ∀ a > (0 : ℝ), ∀ t,
      logLik (marks x) n a t ≤ logLik (marks x) n (ρ n) (p n))
    (he : ∀ᶠ n in atTop, F n x =
      (x 0, report (ρ n) (improvement (marks x) n (ρ n)) (p n), ρ n)) : ExactFit F x := by
  refine ⟨ρ,p,path_fit h tendsto_id hρ tρ hs
    (fun t ↦ hw.mono fun n hn ↦ hn _ (hardRate_pos h.strict n) t),?_,he⟩
  filter_upwards [hw,eventually_gt_atTop 0] with n hn hn' q
  rw [← same_rate _ hn' (hρ n),← same_rate _ hn' (hρ n)]
  exact sub_le_sub_right (hn _ (hρ n) q) _

structure InteriorSequence (E : Path) (U K D : ℝ) where
  N : ℕ → ℕ
  ρ : ℕ → ℝ
  p : ℕ → Trial
  size : Tendsto N atTop atTop
  large : ∀ i, 0 < N i
  pos : ∀ i, 0 < ρ i
  rate : Tendsto ρ atTop (𝓝 1)
  left : ∀ i, 0 < (p i).w * (p i).u
  right : ∀ i, 0 < (p i).w * (p i).k
  tu : Tendsto (fun i ↦ (p i).w * (p i).u) atTop (𝓝 U)
  tk : Tendsto (fun i ↦ (p i).w * (p i).k) atTop (𝓝 K)
  td : Tendsto (fun i ↦ (p i).w * (p i).b) atTop (𝓝 D)
  win : ∀ i, Wins (sample E (N i) (ρ i)) (some (p i))

theorem ExactFit.converges (hc : ExactFit F x) (h : Arrival (marks x)) (hi : Unique x)
    {q : Option Trial} (hq : Wins (limit (marks x)) q) :
    Tendsto (fun n ↦ (F n x).2.1) atTop (𝓝 (report 1 (limit (marks x)) q)) := by
  obtain ⟨ρ,p,hp,he⟩ := hc.coupled
  apply (hp.selection h (fun _ ht ↦ hi.unique ht hq)).1.congr'
  filter_upwards [he] with n hn
  rw [hn]
  rfl

def inside (w : Report) := w.2.1 ≠ 0 ∧ w.2.2.1 ≠ 0

theorem extract_interior (hc : ExactFit F x) {w : Report}
    (ht : Tendsto (fun n ↦ (F n x).2.1) atTop (𝓝 w))
    (hf : ∃ᶠ n in atTop, inside (F n x).2.1) :
    Nonempty (InteriorSequence (marks x) w.2.1 w.2.2.1 w.1) := by
  obtain ⟨ρ,p,hp,hw,he⟩ := hc
  obtain ⟨φ,hφ,hf⟩ := extraction_of_frequently_atTop
    (hf.and_eventually (hw.and (he.and (eventually_gt_atTop 0))))
  have hn (i) : p (φ i) ≠ none := by
    intro h0
    have hh := (hf i).1.1
    rw [(hf i).2.2.1,h0] at hh
    exact hh rfl
  choose a ha using fun i ↦ Option.ne_none_iff_exists'.mp (hn i)
  have hg (i) : (F (φ i) x).2.1.2.1 = (a i).w * (a i).u / ρ (φ i) ∧
      (F (φ i) x).2.1.2.2.1 = (a i).w * (a i).k / ρ (φ i) ∧
      (F (φ i) x).2.1.1 = (a i).w * (a i).b / ρ (φ i) := by
    rw [(hf i).2.2.1,ha i]
    exact ⟨rfl,rfl,rfl⟩
  have t := ht.comp hφ.tendsto_atTop
  have tr := hp.rate.comp hφ.tendsto_atTop
  refine ⟨⟨φ,ρ ∘ φ,a,hφ.tendsto_atTop,fun i ↦ (hf i).2.2.2,fun i ↦ hp.pos _,tr,
    ?_,?_,?_,?_,?_,?_⟩⟩
  · intro i
    have hh := (hf i).1.1
    rw [(hg i).1] at hh
    exact lt_of_le_of_ne (mul_nonneg (a i).pos.le (a i).left)
      (fun hz ↦ hh (by rw [← hz,zero_div]))
  · intro i
    have hh := (hf i).1.2
    rw [(hg i).2.1] at hh
    exact lt_of_le_of_ne (mul_nonneg (a i).pos.le (a i).right)
      (fun hz ↦ hh (by rw [← hz,zero_div]))
  · have tv := t.snd_nhds.fst_nhds.mul tr
    rw [mul_one] at tv
    exact tv.congr fun i ↦ by
      simp only [Function.comp_apply,(hg i).1,div_mul_cancel₀ _ (hp.pos _).ne']
  · have tv := t.snd_nhds.snd_nhds.fst_nhds.mul tr
    rw [mul_one] at tv
    exact tv.congr fun i ↦ by
      simp only [Function.comp_apply,(hg i).2.1,div_mul_cancel₀ _ (hp.pos _).ne']
  · have tv := t.fst_nhds.mul tr
    rw [mul_one] at tv
    exact tv.congr fun i ↦ by
      simp only [Function.comp_apply,(hg i).2.2,div_mul_cancel₀ _ (hp.pos _).ne']
  · intro i
    rw [← ha]
    exact (hf i).2.1

end
end Asymptotics.GB2Edge
end
