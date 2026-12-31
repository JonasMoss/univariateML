module

public import Asymptotics.Families.FKMLContactPoleGain
public import Asymptotics.Families.FKMLContactFreeTight
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Uniform opposite-endpoint gains at a single FKML contact

A change in the opposite shift leaves the contact, contact shape and
scale fixed. The rate dominates the regular score fluctuations. Only
the compensated singular score contributes at first order.

## Deviations
The opposite shape is critical or fractional. The gain error is relative
to one plus the absolute compensated log-gap objective. All displacements
in the stated windows are allowed up to the open support condition.
-/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.Face
namespace Asymptotics.FKMLContact

private theorem multiplier {t e H a r : ℝ} (ht : t ∈ Ico (1/2:ℝ) 1) (ha : 1/2 ≤ a)
    (hr : 0 < r) :
    |t*r/farShape t e H a r-1| ≤ 2*bothDistance a r e H := by
  have ht' : 0 < t := by linarith [ht.1]
  have ha' : 0 < a := by linarith
  have h : |r/a-1| ≤ 2*(|r-1|+|a-1|) := by
    rw [div_sub_one ha'.ne',abs_div,abs_of_pos ha',div_le_iff₀ ha']
    apply (abs_sub_le r 1 a).trans
    rw [abs_sub_comm 1 a]
    nlinarith [abs_nonneg (r-1),abs_nonneg (a-1)]
  have hh : |t*(e+r/a-1)| ≤ |e|+2*(|r-1|+|a-1|) := by
    rw [abs_mul,abs_of_pos ht',add_sub_assoc]
    exact (mul_le_of_le_one_left (abs_nonneg _) ht.2.le).trans
      ((abs_add_le _ _).trans (by linarith))
  have he : t*r/farShape t e H a r = 1+H-t*(e+r/a-1) := by
    unfold farShape
    rw [div_div_eq_mul_div,mul_div_cancel_left₀ _ (mul_pos ht' hr).ne']
  rw [he,show 1+H-t*(e+r/a-1)-1 = H-t*(e+r/a-1) by ring,bothDistance]
  exact (abs_sub _ _).trans (by linarith [abs_nonneg H,abs_nonneg e])

private theorem divide_error {U Z Z₀ σ k R : ℝ}
    (hσ : 1/2 ≤ σ) (hd : |σ-1| ≤ k) (hk : 0 ≤ k) (hR : 0 ≤ R)
    (hu : |U-Z| ≤ k*(R+|Z-Z₀|)+k*R) :
    |U/σ-Z| ≤ 4*k*(2*R+|Z₀|+|Z-Z₀|) := by
  have hs : 0 < σ := by linarith
  rw [div_sub' hs.ne',abs_div,abs_of_pos hs,div_le_iff₀ hs]
  have he : |Z*(σ-1)| ≤ (|Z-Z₀|+|Z₀|)*k := by
    rw [abs_mul]
    exact mul_le_mul (by simpa [Real.norm_eq_abs] using norm_le_norm_sub_add Z Z₀)
      hd (abs_nonneg _) (by positivity)
  rw [show U-σ*Z = U-Z-Z*(σ-1) by ring]
  apply (abs_sub _ _).trans
  have hh := mul_le_mul_of_nonneg_left hσ (show 0 ≤ 4*k*(2*R+|Z₀|+|Z-Z₀|) by positivity)
  linarith only [hu,he,hh,mul_nonneg hk hR,mul_nonneg hk (abs_nonneg Z₀)]

private theorem sizes {t D B k δ : ℝ} (ht : t ∈ Ico (1/2:ℝ) 1)
    (hk : 0 < k) (hδ : 0 < δ) :
    ∀ᶠ n : ℕ in atTop, 0 < profileRate t n ∧
      B/profileRate t n+B/√(n:ℝ) ≤ min δ (k/2) ∧
      D*n*(B/√(n:ℝ)) ≤ k*profileRate t n := by
  have htop := tendsto_sqrt_atTop.comp (tendsto_natCast_atTop_atTop (R:=ℝ))
  have hs : Tendsto (fun n : ℕ ↦ B/profileRate t n+B/√(n:ℝ)) atTop (𝓝 0) := by
    simpa using (tendsto_const_nhds (x:=B) |>.div_atTop (profileRate_top ht)).add
      (tendsto_const_nhds (x:=B) |>.div_atTop htop)
  have hd := (sqrt_div_profileRate ht).const_mul (D*B)
  rw [mul_zero] at hd
  filter_upwards [profileRate_pos t,hs.eventually (ge_mem_nhds (lt_min hδ (half_pos hk))),
    hd.eventually (ge_mem_nhds hk),eventually_gt_atTop 0] with n hr hn h hn'
  refine ⟨hr,hn,?_⟩
  change D*B*(√(n:ℝ)/profileRate t n) ≤ k at h
  rw [← mul_div_assoc,div_le_iff₀ hr] at h
  refine le_trans (le_of_eq ?_) h
  have hx : 0 < √(n:ℝ) := by positivity
  rw [← mul_div_assoc,div_eq_iff hx.ne',mul_assoc _ (√(n:ℝ)),mul_self_sqrt (by positivity)]
  ring

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {t B ε : ℝ}

theorem pole_window (ht : t ∈ Ico (1/2:ℝ) 1) (hB : 0 < B) (hε : 0 < ε) :
    ∀ᶠ i in highProbability P,
      let n := i.1
      let w := i.2
      ∀ e ∈ Icc 0 (fixedEdge s t n w), ∀ a ∈ Icc (1/2:ℝ) 1, ∀ r H : ℝ,
        |e|+|r-1|+|a-1| ≤ B/√(n:ℝ) → |H| ≤ B/profileRate t n →
        openAt s t n w H →
        |realTotal s t n w (bothChart t e H a r) - realTotal s t n w (bothChart t e 0 a r) -
          poleGain s t n w H| ≤ ε*(1+|poleGain s t n w H|) := by
  apply highProbability_of_bounded (raw_tight s ht)
  intro A hA
  let C := (2+2*A)*B+1
  have hC : 0 < C := by unfold C; positivity
  let k := min 1 (ε/(4*C))
  have hk : k ∈ Ioc (0:ℝ) 1 := ⟨by unfold k; positivity,min_le_left _ _⟩
  have hk' : 4*k*C ≤ ε := by
    rw [mul_comm 4, mul_assoc]
    exact (le_div_iff₀ (by positivity)).mp (min_le_right _ _)
  obtain ⟨D,hD,δ,hδ,hw⟩ := derivative_window s ht hk
  have hp : ∀ᶠ i in highProbability P, ∀ j, s.obs j i.2 ∈ Ioo (0:ℝ) 1 :=
    highProbability_of_ae (Eventually.of_forall fun _ ↦ sample_interior s)
  filter_upwards [hw,hp,highProbability_atTop P (sizes (D:=D) (B:=B) ht hk.1 hδ),
    highProbability_atTop P (eventually_gt_atTop 0)] with i hw hp hd hn hraw
  intro n w e he a ha r H hb hH ho
  let R := profileRate t n
  let Z := rawPole s t n w 0
  have hR : 0 < R := hd.1
  have hZ : |Z| ≤ A*R := by
    change ‖Z/R‖ ≤ A at hraw
    rwa [Real.norm_eq_abs,abs_div,abs_of_pos hR,div_le_iff₀ hR] at hraw
  let F := fun y ↦ realTotal s t n w (bothChart t e y a r)
  apply le_trans (integrate_pole s (F:=F) (A:=2*R+|Z|) (k:=4*k) ht hn hp ho ?_)
  · let G := poleGain s t n w H
    have h₁ : (2*R+|Z|)*|H|+Z*H-G ≤ C*(1+|G|) := by
      have hz : Z*H ≤ |Z| * |H| := by rw [← abs_mul]; exact le_abs_self _
      have hx := mul_le_mul_of_nonneg_right hZ (abs_nonneg H)
      have hh : |H| * R ≤ B := (le_div_iff₀ hR).mp hH
      unfold C
      linarith only [hz,hx,hh,mul_le_mul_of_nonneg_left hh hA.le,(abs_le.mp (le_refl |G|)).1,
        show 0 ≤ (2+2*A)*B*|G| by positivity,zero_le_one (α:=ℝ)]
    exact (mul_le_mul_of_nonneg_left h₁ (mul_nonneg (by norm_num) hk.1.le)).trans
      (by rw [← mul_assoc]; exact mul_le_mul_of_nonneg_right hk' (by positivity))
  intro x hx
  have hs : |x*H| ≤ B/R := by
    rw [abs_mul,abs_of_nonneg hx.1]
    exact (mul_le_of_le_one_left (abs_nonneg _) hx.2).trans hH
  have hh : bothDistance a r e (x*H) ≤ min δ (k/2) := by
    rw [bothDistance,add_assoc,add_assoc]
    exact (add_le_add hs (by rwa [← add_assoc])).trans hd.2.1
  obtain ⟨hr,_,σ,hσ,hσ',U,hU,herr⟩ :=
    hw e he a ha r (x*H) (open_segment s (by linarith [ht.1] : 0 < t) hp ho hx)
      (le_min_iff.mp hh).1
  refine ⟨_,hU,divide_error hσ.1 ?_ hk.1.le hR.le ?_⟩
  · rw [hσ']
    exact (multiplier ht ha.1 hr).trans (by linarith [(le_min_iff.mp hh).2])
  apply herr.trans
  apply add_le_add_right
  rw [abs_of_nonpos (sub_nonpos.mpr ha.2),neg_sub] at hb
  exact (mul_le_mul_of_nonneg_left hb (show 0 ≤ D*n by positivity)).trans hd.2.2

end Asymptotics.FKMLContact
