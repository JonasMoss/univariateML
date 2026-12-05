module

public import Asymptotics.Families.HyperRationalMesh
import Mathlib.Topology.MetricSpace.ProperSpace
import Mathlib.Topology.Order.Compact
import Mathlib.Tactic

set_option linter.style.header false
public section
open Set Filter Topology Metric
namespace Asymptotics.RateupHyperProjection

noncomputable def loss (A B : ℝ) (z h : ℝ×ℝ) :=
  A*(h.1-z.1)^2+B*(h.2-z.2)^2

theorem loss_continuous (A B : ℝ) : Continuous (fun w : (ℝ×ℝ)×(ℝ×ℝ) ↦ loss A B w.1 w.2) := by
  unfold loss
  fun_prop

theorem halfPlane_projection {A B : ℝ} (hA : 0<A) (hB : 0<B) (z : ℝ×ℝ) :
    let b := (z.1,max 0 z.2)
    b ∈ {h : ℝ×ℝ | 0≤h.2} ∧
    ∀ h : ℝ×ℝ, 0≤h.2 → loss A B z b≤loss A B z h ∧
      (loss A B z b=loss A B z h → h=b) := by
  dsimp
  refine ⟨le_max_left _ _,?_⟩
  intro h hh
  have hx : 0≤A*(h.1-z.1)^2 := by positivity
  have hy : B*(max 0 z.2-z.2)^2≤B*(h.2-z.2)^2 := by
    apply mul_le_mul_of_nonneg_left _ hB.le
    rcases le_total 0 z.2 with hp|hn
    · rw [max_eq_right hp,sub_self]; nlinarith [sq_nonneg (h.2-z.2)]
    · rw [max_eq_left hn]
      nlinarith [mul_nonneg hh (show 0≤h.2-2*z.2 by linarith)]
  constructor
  · unfold loss
    simp only [sub_self,zero_pow,OfNat.ofNat_ne_zero,not_false_eq_true,mul_zero,zero_add]
    linarith
  · intro he
    unfold loss at he
    simp only [sub_self,zero_pow,OfNat.ofNat_ne_zero,not_false_eq_true,mul_zero,zero_add] at he
    have hx' : A*(h.1-z.1)^2=0 := by linarith
    have hxx : h.1=z.1 := by
      rcases mul_eq_zero.mp hx' with he0|he0
      · exact False.elim (hA.ne' he0)
      · nlinarith [sq_nonneg (h.1-z.1)]
    have hy' : (max 0 z.2-z.2)^2=(h.2-z.2)^2 := by
      apply (mul_right_inj' hB.ne').mp
      linarith
    have hyy : h.2=max 0 z.2 := by
      rcases le_total 0 z.2 with hp|hn
      · rw [max_eq_right hp] at *
        rw [sub_self,zero_pow (by decide : (2:ℕ)≠0)] at hy'
        nlinarith [sq_nonneg (h.2-z.2)]
      · rw [max_eq_left hn] at *
        by_contra hne
        have hh' : 0<h.2 := lt_of_le_of_ne hh (Ne.symm hne)
        nlinarith [mul_pos hh' (show 0<h.2-2*z.2 by linarith)]
    exact Prod.ext hxx hyy

noncomputable def rayHeight (A B c : ℝ) (z : ℝ×ℝ) :=
  max 0 ((A*c*z.1+B*z.2)/(A*c^2+B))

noncomputable def rayProjection (A B c : ℝ) (z : ℝ×ℝ) :=
  (c*rayHeight A B c z,rayHeight A B c z)

theorem ray_projection {A B : ℝ} (hA : 0<A) (hB : 0<B) (c : ℝ) (z : ℝ×ℝ) :
    0≤rayHeight A B c z ∧
    ∀ t≥0, loss A B z (rayProjection A B c z)≤loss A B z (c*t,t) ∧
      (loss A B z (rayProjection A B c z)=loss A B z (c*t,t)→t=rayHeight A B c z) := by
  let D := A*c^2+B
  let r := (A*c*z.1+B*z.2)/D
  have hD : 0<D := add_pos_of_nonneg_of_pos (by positivity) hB
  have hr : D*r=A*c*z.1+B*z.2 := by dsimp [r]; field_simp
  have he (t : ℝ) : loss A B z (c*t,t)=D*(t-r)^2+(A*z.1^2+B*z.2^2-D*r^2) := by
    unfold loss
    dsimp only
    have h : D*r*t=(A*c*z.1+B*z.2)*t := by rw [hr]
    dsimp [D] at h ⊢
    nlinarith
  have hh : rayHeight A B c z=max 0 r := rfl
  refine ⟨hh ▸ le_max_left _ _,?_⟩
  intro t ht
  have H := (halfPlane_projection (A:=1) (B:=D) (by norm_num) hD (0,r)).2 (0,t) ht
  unfold rayProjection
  rw [hh,he,he]
  unfold loss at H
  simp only [sub_self,zero_pow,OfNat.ofNat_ne_zero,not_false_eq_true,mul_zero,zero_add] at H
  exact ⟨by linarith [H.1],fun he ↦ congrArg Prod.snd (H.2 (by linarith))⟩

/-- Compact separation for a converging grid and a continuous contrast.
The grid need not be convex, nor must the finite-sample minimizer be unique. -/
theorem mesh_argmin {C : Set (ℝ×ℝ)} (hC : IsClosed C)
    (D : ℕ→Set (ℝ×ℝ)) (hD : ∀ n,D n⊆C)
    (hrecover : ∀ y∈C, ∀ ε>0, ∀ᶠ n in atTop, ∃ v∈D n,dist v y<ε)
    (F : (ℝ×ℝ)→(ℝ×ℝ)→ℝ) (hF : Continuous (fun w : (ℝ×ℝ)×(ℝ×ℝ) ↦ F w.1 w.2))
    (z : ℕ→ℝ×ℝ) (z₀ : ℝ×ℝ) (hz : Tendsto z atTop (𝓝 z₀))
    (x : ℕ→ℝ×ℝ) (R : ℝ) (hx : ∀ᶠ n in atTop, x n∈D n ∧ x n∈closedBall 0 R)
    (e : ℕ→ℝ) (he : Tendsto e atTop (𝓝 0))
    (hfit : ∀ᶠ n in atTop, ∀ v∈D n,F (z n) (x n)≤F (z n) v+e n)
    (b : ℝ×ℝ) (hb : b∈C)
    (hu : ∀ y∈C,F z₀ y≤F z₀ b → y=b) :
    Tendsto x atTop (𝓝 b) := by
  rw [Metric.tendsto_nhds]
  intro ε hε
  by_contra! H
  let B := C ∩ closedBall (0:ℝ×ℝ) R ∩ {y | ε≤dist y b}
  have hB : IsCompact B :=
    (isCompact_closedBall (0:ℝ×ℝ) R).of_isClosed_subset
      ((hC.inter isClosed_closedBall).inter (isClosed_le continuous_const (continuous_id.dist continuous_const)))
      (fun _ hy ↦ hy.1.2)
  have hf : ∃ᶠ n in atTop, x n∈B := by
    apply (H.and_eventually hx).mono
    intro n hn
    exact ⟨⟨hD n hn.2.1,hn.2.2⟩,hn.1⟩
  obtain ⟨y,hy,φ,hφ,hxy⟩ := hB.tendsto_subseq' hf
  have hz' := hz.comp hφ.tendsto_atTop
  have he' := he.comp hφ.tendsto_atTop
  have hleft : Tendsto (fun n ↦ F (z (φ n)) (x (φ n))) atTop (𝓝 (F z₀ y)) :=
    (hF.tendsto (z₀,y)).comp (hz'.prodMk_nhds hxy)
  have hle : F z₀ y≤F z₀ b := by
    by_contra! hh
    let t := (F z₀ y+F z₀ b)/2
    have ht : F z₀ b<t := by dsimp [t]; linarith
    have ht' : t<F z₀ y := by dsimp [t]; linarith
    have hcont : ContinuousAt (fun w : ((ℝ×ℝ)×(ℝ×ℝ))×ℝ ↦ F w.1.1 w.1.2+w.2) ((z₀,b),0) :=
      ((hF.comp continuous_fst).add continuous_snd).continuousAt
    have hmem : {w : ((ℝ×ℝ)×(ℝ×ℝ))×ℝ | F w.1.1 w.1.2+w.2<t}∈𝓝 ((z₀,b),0) :=
      hcont (Iio_mem_nhds (by simpa using ht))
    obtain ⟨δ,hδ,hball⟩ := Metric.mem_nhds_iff.mp hmem
    have hrec := hφ.tendsto_atTop.eventually (hrecover b hb δ hδ)
    have hze : ∀ᶠ n in atTop,dist (z (φ n)) z₀<δ := (Metric.tendsto_nhds.mp hz') δ hδ
    have hee : ∀ᶠ n in atTop,dist (e (φ n)) 0<δ := (Metric.tendsto_nhds.mp he') δ hδ
    have hfit' := hφ.tendsto_atTop.eventually hfit
    have hgt := hleft.eventually (Ioi_mem_nhds ht')
    obtain ⟨n,hn,hzn,hen,hfn,hgn⟩ := (hrec.and (hze.and (hee.and (hfit'.and hgt)))).exists
    obtain ⟨v,hv,hvd⟩ := hn
    have hball' : ((z (φ n),v),e (φ n))∈ball ((z₀,b),0) δ := by
      simpa [Metric.mem_ball,Prod.dist_eq,max_lt_iff] using And.intro (And.intro hzn hvd) hen
    have hv' := hball hball'
    change F (z (φ n)) v+e (φ n)<t at hv'
    exact (not_lt_of_ge (hfn v hv)) (lt_trans hv' hgn)
  have hy' := hu y hy.1.1 hle
  have := hy.2
  change ε≤dist y b at this
  rw [hy',dist_self] at this
  linarith

theorem loss_nonneg {A B : ℝ} (hA : 0≤A) (hB : 0≤B) (z h : ℝ×ℝ) :
    0≤loss A B z h := by unfold loss; positivity

/-- A uniform coercivity radius for all minimizers, given a bounded score. -/
theorem loss_bounded {A B R : ℝ} (hA : 0<A) (hB : 0<B) (hR : 0≤R)
    {z h : ℝ×ℝ} (hz : ‖z‖≤R) (hh : loss A B z h≤loss A B z 0) :
    ‖h‖≤R+Real.sqrt ((A+B)*R^2/min A B) := by
  have hz₁ : |z.1|≤R := (show |z.1|≤‖z‖ by rw [Prod.norm_def,Real.norm_eq_abs]; exact le_max_left _ _).trans hz
  have hz₂ : |z.2|≤R := (show |z.2|≤‖z‖ by rw [Prod.norm_def,Real.norm_eq_abs]; exact le_max_right _ _).trans hz
  have hmin : 0<min A B := lt_min hA hB
  have hQ : loss A B z 0≤(A+B)*R^2 := by
    unfold loss
    simp only [Prod.fst_zero,Prod.snd_zero,zero_sub,neg_sq]
    nlinarith only [mul_le_mul_of_nonneg_left (show z.1^2≤R^2 by rw [← sq_abs]; exact pow_le_pow_left₀ (abs_nonneg _) hz₁ 2) hA.le,
      mul_le_mul_of_nonneg_left (show z.2^2≤R^2 by rw [← sq_abs]; exact pow_le_pow_left₀ (abs_nonneg _) hz₂ 2) hB.le]
  have h₁ : (h.1-z.1)^2≤(A+B)*R^2/min A B := by
    apply (le_div_iff₀ hmin).mpr
    have H := mul_le_mul_of_nonneg_right (min_le_left A B) (sq_nonneg (h.1-z.1))
    unfold loss at hh hQ
    nlinarith [mul_nonneg hB.le (sq_nonneg (h.2-z.2))]
  have h₂ : (h.2-z.2)^2≤(A+B)*R^2/min A B := by
    apply (le_div_iff₀ hmin).mpr
    have H := mul_le_mul_of_nonneg_right (min_le_right A B) (sq_nonneg (h.2-z.2))
    unfold loss at hh hQ
    nlinarith [mul_nonneg hA.le (sq_nonneg (h.1-z.1))]
  have h₁' : |h.1-z.1|≤Real.sqrt ((A+B)*R^2/min A B) := by
    rw [← Real.sqrt_sq_eq_abs]
    exact Real.sqrt_le_sqrt h₁
  have h₂' : |h.2-z.2|≤Real.sqrt ((A+B)*R^2/min A B) := by
    rw [← Real.sqrt_sq_eq_abs]
    exact Real.sqrt_le_sqrt h₂
  rw [Prod.norm_def,Real.norm_eq_abs,Real.norm_eq_abs]
  apply max_le
  · calc
      |h.1|=|(h.1-z.1)+z.1| := by congr 1; ring
      _≤_ := (abs_add_le _ _).trans (by linarith)
  · calc
      |h.2|=|(h.2-z.2)+z.2| := by congr 1; ring
      _≤_ := (abs_add_le _ _).trans (by linarith)

theorem exists_projection {C : Set (ℝ×ℝ)} (hC : IsClosed C) (h0 : 0∈C)
    {A B : ℝ} (hA : 0<A) (hB : 0<B) (z : ℝ×ℝ) :
    ∃ x∈C,∀ y∈C,loss A B z x≤loss A B z y := by
  let K := {x∈C | loss A B z x≤loss A B z 0}
  have hK : IsClosed K := hC.inter (isClosed_le ((loss_continuous A B).comp
    (continuous_const.prodMk continuous_id)) continuous_const)
  let R := ‖z‖+Real.sqrt ((A+B)*‖z‖^2/min A B)
  have hsub : K⊆closedBall 0 R := by
    intro h hh
    rw [mem_closedBall,dist_zero_right]
    exact loss_bounded hA hB (norm_nonneg _) le_rfl hh.2
  obtain ⟨x,hx,hmin⟩ := ((isCompact_closedBall (0:ℝ×ℝ) R).of_isClosed_subset hK hsub).exists_isMinOn
    ⟨0,h0,le_rfl⟩ ((loss_continuous A B).comp (continuous_const.prodMk continuous_id)).continuousOn
  refine ⟨x,hx.1,fun y hy ↦ ?_⟩
  by_cases hy' : loss A B z y≤loss A B z 0
  · exact hmin ⟨hy,hy'⟩
  · exact hx.2.trans (le_of_not_ge hy')

end Asymptotics.RateupHyperProjection
end
