module

public import Asymptotics.Families.FKMLContactClearanceAverage
import all Asymptotics.Families.FKMLRegularScale
import Mathlib.Tactic

set_option linter.style.header false

/-!
# The FKML clearance constant from the minimum spatial score

At a moving fit the smooth spatial scores supply the deterministic
limit one half. The nonminimum singular terms vanish in aggregate.
At the minimum the physical multiplier tends to one in either free
direction, which identifies the normalized pole and the clearance.

## Deviations
This step restricts to slack fits and separated minima. Probability
bounds are applied when removing the restriction.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold Asymptotics.Endpoint
namespace Asymptotics.FKMLContact

namespace Clearance

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {t : ℝ} {f : Free} {Q : ℕ → Ω → Chart}

private theorem distance_eq {q : Chart} {u : ℝ} (ha : 0 < q.2.1) :
    physical q u - edge q = q.1.2*(tail q.2.2 (1-u) + u^q.2.1/q.2.1) := by
  unfold physical edge
  simp only [tail,ite_eq_right ha.ne']
  field_simp
  ring

private theorem inverse_bound {q : Chart} {u : ℝ} (hs : 1/2 ≤ q.1.2)
    (ha : q.2.1 ∈ Ico (1/2:ℝ) 1) (hb : q.2.2 ≤ 1) (hu : u ∈ Ioo (0:ℝ) 1) :
    u ≤ 2*(physical q u - edge q) := by
  have ha₀ : 0 < q.2.1 := by linarith [ha.1]
  have hw := (tail_mvt _ (show 1-u ∈ Ioo (0:ℝ) 1 from
    ⟨sub_pos.mpr hu.2,sub_lt_self _ hu.1⟩) hb).1
  have h₁ := rpow_le_rpow_of_exponent_ge hu.1 hu.2.le ha.2.le
  rw [rpow_one] at h₁
  have h₂ := le_div_self (hu.1.le.trans h₁) ha₀ ha.2.le
  rw [distance_eq ha₀]
  nlinarith [hu.1]

private theorem minimum_ratio {ι : Type*} {F : Filter ι} {N y v : ι → ℝ} {q : ι → Chart}
    (l : Bool) (hn : Tendsto N F atTop) (hq : Tendsto q F (𝓝 (trueParam 1 t)))
    (hy : Tendsto y F (𝓝 0))
    (hi : ∀ᶠ i in F, (q i).2.1 ∈ Ico (1/2:ℝ) 1 ∧ (q i).2.2 ≤ 1 ∧
      v i ∈ Ioo (0:ℝ) 1 ∧ physical (q i) (v i) = y i)
    (hw : Tendsto (fun i ↦ (1-(q i).2.1)*log (N i)) F (𝓝 0))
    (hp : Tendsto (fun i ↦ pole l (q i).2.1 (q i).2.2 (v i) / N i) F (𝓝 (1/2:ℝ))) :
    Tendsto (fun i ↦ N i * (y i - edge (q i)) / (1-(q i).2.1)) F (𝓝 1) := by
  have hμ : Tendsto (fun i ↦ (q i).1.1) F (𝓝 1) := hq.fst_nhds.fst_nhds
  have hs : Tendsto (fun i ↦ (q i).1.2) F (𝓝 1) := hq.fst_nhds.snd_nhds
  have ha : Tendsto (fun i ↦ (q i).2.1) F (𝓝 1) := hq.snd_nhds.fst_nhds
  have hb : Tendsto (fun i ↦ (q i).2.2) F (𝓝 t) := hq.snd_nhds.snd_nhds
  have hv : Tendsto v F (𝓝 0) := by
    have hd := (hy.sub (hμ.sub (hs.div ha one_ne_zero))).const_mul 2
    norm_num only [div_one,sub_self,mul_zero] at hd
    apply squeeze_zero' (hi.mono fun _ h ↦ h.2.2.1.1.le) _ hd
    filter_upwards [hi,hs.eventually (le_mem_nhds (by norm_num : (1:ℝ)/2 < 1))] with i h hs'
    simp only [Pi.div_apply,← h.2.2.2]
    exact inverse_bound hs' h.1 h.2.1 h.2.2.1
  have hm : Tendsto (fun i ↦ multiplier l (q i).2.1 (q i).2.2 (v i)) F (𝓝 1) := by
    cases l
    · have hd := (hμ.sub hy).div hs one_ne_zero
      rw [sub_zero,div_one] at hd
      apply hd.congr'
      filter_upwards [hi,hs.eventually_ne one_ne_zero] with i h hs'
      simp only [Pi.div_apply,← h.2.2.2,physical,multiplier,quantile,Bool.false_eq_true,↓reduceIte]
      field_simp
      ring
    exact tendsto_const_nhds
  have hc : Tendsto (fun i ↦ contribution (q i).2.1 (q i).2.2 (v i) / N i) F (𝓝 (1/2:ℝ)) := by
    have h := hp.div hm one_ne_zero
    rw [div_one] at h
    apply h.congr'
    filter_upwards [hm.eventually_ne one_ne_zero] with i hi
    simp only [Pi.div_apply,pole]
    field_simp
  have h := leading_ratio hn hs ha hb hv
    (hi.mono fun _ h ↦ ⟨h.1,h.2.2.1,h.2.1⟩) hw hc
  apply h.congr'
  filter_upwards [hi] with i h
  rw [← h.2.2.2,distance_eq (by linarith [h.1.1] : 0 < (q i).2.1)]

def Ready (s : IIDSample P unitLaw) (t : ℝ) (f : Free) (Q : ℕ → Ω → Chart)
    (i : ℕ × Ω) (j : ℕ) (v : ℕ → ℝ) : Prop :=
  let q := Q i.1 i.2
  q ∈ holds t f ∧ IsMaxOn (logTotal s t i.1 i.2) (holds t f) q ∧ q.2.1 < 1 ∧
    Separated s i.1 i.2 t j ∧ Inverse s t i q v

theorem conditional_leading (ht : t ∈ Ico (-1:ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t f Q) (hu : f.loc = true ∨ f.scale = true)
    {F : Filter (ℕ × Ω)} (hl : F ≤ highProbability P)
    {j : ℕ × Ω → ℕ} {v : ℕ × Ω → ℕ → ℝ}
    (hi : ∀ᶠ i in F, Ready s t f Q i (j i) (v i))
    (hy : Tendsto (fun i ↦ sampleMin (leftGaps s 1 t) i.1 i.2) F (𝓝 0)) :
    Tendsto (fun i ↦ (i.1:ℝ)*(sampleMin (leftGaps s 1 t) i.1 i.2 - edge (Q i.1 i.2)) /
      (1-(Q i.1 i.2).2.1)) F (𝓝 1) := by
  have hn : Tendsto (fun i ↦ (i.1:ℝ)) F atTop := tendsto_natCast_atTop_atTop.comp (size_top hl)
  have hc := (fit_limit s ht hm h).mono_left hl
  have ha : Tendsto (fun i ↦ (Q i.1 i.2).2.1) F (𝓝 1) := hc.snd_nhds.fst_nhds
  have hr := hc.eventually (Metric.ball_mem_nhds _ (by norm_num : (0:ℝ) < 1/2))
  have hx : Tendsto (fun i ↦ (i.1:ℝ)^(2/5:ℝ)*((Q i.1 i.2).2.1-1)) F (𝓝 0) :=
    ((scaled_fit s ht hm h (a:=2/5) (by norm_num)).mono_left hl).snd_nhds.fst_nhds
  apply minimum_ratio (v:=fun i ↦ v i (j i)) f.loc hn hc hy
  · filter_upwards [hi,hr] with i hq hr'
    obtain ⟨hq,_,ha',hj,hv⟩ := hq
    obtain ⟨hp,he⟩ := hv _ hj.1
    exact ⟨⟨(near_scale hr').2.2,ha'⟩,hq.1.2.2.2,hp,he.trans hj.2.1⟩
  · have hs := hx.neg.mul ((isLittleO_log_rpow_atTop
      (by norm_num : (0:ℝ) < 2/5)).tendsto_div_nhds_zero.comp hn)
    rw [neg_zero,zero_mul] at hs
    apply hs.congr'
    filter_upwards [hn.eventually (eventually_gt_atTop 0)] with i hn'
    have hh := rpow_pos_of_pos hn' (2/5:ℝ)
    simp only [Function.comp_apply]
    field_simp
    ring
  let A := fun i : ℕ × Ω ↦
    (∑ k ∈ Finset.range i.1, smooth f.loc (Q i.1 i.2).2.1 (Q i.1 i.2).2.2 (v i k)) / i.1
  have hA : Tendsto A F (𝓝 (1/2:ℝ)) := by
    rw [Metric.tendsto_nhds]
    intro ε hε
    filter_upwards [hi,(average s ht hm h f.loc (half_pos hε)).filter_mono hl] with i hq havg
    rw [Real.dist_eq]
    exact (havg _ hq.2.2.2.2).trans_lt (half_lt_self hε)
  have hs := (((ha.sub_const 1).add hx).const_mul (-24))
  rw [sub_self,add_zero,mul_zero] at hs
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le'
    (show Tendsto _ F (𝓝 (1/2:ℝ)) by simpa only [sub_zero] using hA.sub hs)
    (show Tendsto _ F (𝓝 (1/2:ℝ)) by simpa only [add_zero] using hA.add hs)
  all_goals
    filter_upwards [hi,hr] with i hq hr'
    obtain ⟨hq,hmax,_,hj,hv⟩ := hq
    obtain ⟨_,hs',ha'⟩ := near_scale hr'
    have hz := abs_le.mp (balance s hq hs' ha' hmax hu hv hj)
    simp only [A]
    linarith only [hz]

end Clearance
end Asymptotics.FKMLContact
