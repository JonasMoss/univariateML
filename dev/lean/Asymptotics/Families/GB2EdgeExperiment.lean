module

public import Asymptotics.Families.GB2EdgeCompact
public import Asymptotics.Families.GB2EdgePhysical
public import Asymptotics.Families.GB2EdgeLimit

set_option linter.style.header false

/-! # Moving-rate GB2 likelihood on centered exponential ranks

The hard trial at the first observation is represented by none. Every
other fit has positive total width and belongs to the same unit segment
of directions. Score comparisons are at the same bulk rate.

## Deviations

This is a pathwise statement on the exponential spacing representation.
Qualitative consistency of the fitted rate and vanishing physical widths
are inputs. No upper or lower rate bounds on the two widths are assumed.
-/

@[expose] public section
open Filter Topology Set
namespace Asymptotics.GB2Edge
noncomputable section

structure Arrival (E : ℕ → ℝ) : Prop where
  strict : StrictMono E
  start : 0 < E 0
  growth : Tendsto (fun n ↦ E n / (n : ℝ)) atTop (𝓝 1)

def sample (E : ℕ → ℝ) (N : ℕ) (ρ : ℝ) : Option Trial → ℝ
  | none => 0
  | some p => gain E N ρ p.w p.u p.k p.b

def limit (E : ℕ → ℝ) : Option Trial → ℝ
  | none => 0
  | some p => score E p.w p.u p.k p.b

def width : Option Trial → ℝ
  | none => 0
  | some p => p.w

def Wins (F : Option Trial → ℝ) (p : Option Trial) := ∀ q, F q ≤ F p

/-- Contact relative to the first observation, both widths, gain over the
hard endpoint at the same rate, and the exact hard indicator. The first
three entries are in units of sample size times the true rate. -/
abbrev Report := ℝ × ℝ × ℝ × ℝ × ℝ

def report (ρ : ℝ) (F : Option Trial → ℝ) : Option Trial → Report
  | none => (0,0,0,F none,1)
  | some p => (p.w*p.b/ρ,p.w*p.u/ρ,p.w*p.k/ρ,F (some p),0)

variable {E : ℕ → ℝ} {N : ℕ → ℕ} {ρ : ℕ → ℝ}

theorem sample_compact (h : Arrival E) (hN : Tendsto N atTop atTop)
    (hρ : ∀ n, 0 < ρ n) (tρ : Tendsto ρ atTop (𝓝 1))
    {p : ℕ → Trial} (hs : Tendsto (fun n ↦ (p n).w / (N n : ℝ)) atTop (𝓝 0))
    (hc : ∀ᶠ n in atTop, 0 ≤ sample E (N n) (ρ n) (some (p n))) :
    ∃ q : Trial, ∃ φ : ℕ → ℕ, StrictMono φ ∧ Approaches (p ∘ φ) q := by
  let Y (n i : ℕ) := ρ n * depth E (N n) i
  have ht : Tendsto (fun n ↦ (N n : ℝ) / (p n).w) atTop atTop := by
    have ht' : Tendsto (fun n ↦ (p n).w / (N n : ℝ)) atTop (𝓝[>] 0) := by
      refine tendsto_nhdsWithin_iff.mpr ⟨hs,?_⟩
      filter_upwards [hN.eventually (eventually_gt_atTop 0)] with n hn
      exact div_pos (p n).pos (Nat.cast_pos.mpr hn)
    simpa only [Function.comp_def, inv_div] using tendsto_inv_nhdsGT_zero.comp ht'
  have hp : RankPath N Y (fun n ↦ (p n).w) := by
    refine ⟨hN,fun n ↦ by simp [Y, depth_zero],?_,?_,ht,?_⟩
    · intro n i hi j hj hij
      exact mul_le_mul_of_nonneg_left (depth_mono h.strict h.start _ hi hj hij) (hρ n).le
    · intro j
      exact ⟨_, tρ.mul ((depth_fixed h.growth j).comp hN)⟩
    · intro φ hφ tw v hv
      have t := hφ.tendsto_atTop
      exact depth_growth_scaled h.strict h.start h.growth (hN.comp t) tw
        (ht.comp t) (tρ.comp t) v hv
  refine compact_competitors hp (fun n ↦ div_nonneg (p n).pos.le (Nat.cast_nonneg _)) hs ?_
  filter_upwards [hc] with n hn
  exact sub_nonneg.mp hn

theorem gain_limit (h : Arrival E) (hN : Tendsto N atTop atTop)
    (tρ : Tendsto ρ atTop (𝓝 1)) {p : ℕ → Trial} {q : Trial} (hp : Approaches p q) :
    Tendsto (fun n ↦ sample E (N n) (ρ n) (some (p n))) atTop (𝓝 (limit E (some q))) := by
  obtain ⟨tw,tu,tk,tb⟩ := hp
  have tr := tw.div_atTop (tendsto_natCast_atTop_atTop.comp hN)
  have td := drift_limit (fun n ↦ div_nonneg (p n).pos.le (Nat.cast_nonneg _))
    (fun n ↦ (p n).left) (fun n ↦ (p n).right) (fun n ↦ (p n).unit) tr tu tk
  have tc := cost_limit h.strict h.start h.growth hN (fun n ↦ (p n).pos)
    (fun n ↦ (p n).left) (fun n ↦ (p n).right) (fun n ↦ (p n).unit) q.pos tw tρ tu tk tb
  simpa only [Function.comp_apply,zero_mul,add_zero,one_mul,sample,gain,limit,score] using
    (tw.mul (tb.add td)).sub (((tr.mul tk).const_add 1).mul tc)

theorem fixed_limit (h : Arrival E) (hN : Tendsto N atTop atTop)
    (tρ : Tendsto ρ atTop (𝓝 1)) (q : Option Trial) :
    Tendsto (fun n ↦ sample E (N n) (ρ n) q) atTop (𝓝 (limit E q)) := by
  cases q with
  | none => exact tendsto_const_nhds
  | some q =>
    exact gain_limit h hN tρ (p := fun _ ↦ q) (q := q)
      ⟨tendsto_const_nhds,tendsto_const_nhds,tendsto_const_nhds,tendsto_const_nhds⟩

theorem report_limit (h : Arrival E) (hN : Tendsto N atTop atTop)
    (tρ : Tendsto ρ atTop (𝓝 1)) {p : ℕ → Trial} {q : Trial} (hp : Approaches p q) :
    Tendsto (fun n ↦ report (ρ n) (sample E (N n) (ρ n)) (some (p n))) atTop
      (𝓝 (report 1 (limit E) (some q))) := by
  have tg := gain_limit h hN tρ hp
  obtain ⟨tw,tu,tk,tb⟩ := hp
  exact ((tw.mul tb).div tρ one_ne_zero).prodMk_nhds
    (((tw.mul tu).div tρ one_ne_zero).prodMk_nhds
      (((tw.mul tk).div tρ one_ne_zero).prodMk_nhds (tg.prodMk_nhds tendsto_const_nhds)))

end
end Asymptotics.GB2Edge
end
