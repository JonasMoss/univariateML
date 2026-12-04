module

public import Asymptotics.Families.HuberClosure
public import Asymptotics.Families.C1RemainderCommon
import all UnivariateML.Family.LocScaleHuber
import Mathlib.Analysis.Calculus.FDeriv.WithLp
import Mathlib.Analysis.Calculus.ParametricIntegral

set_option linter.style.header false

/-! # Joint C1 Huber score and moving-join envelopes -/
@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal InnerProductSpace

namespace Asymptotics.HuberRegular

open UnivariateML.Huber (rho clip rho_eq_piecewise)
open UnivariateML.LocScaleHuber (normalizer normalizer_pos normalizer_hasDerivAt)

local notation "pr" => PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 3 ↦ ℝ)

noncomputable def Ppart (x : ℝ) (p : V) : ℝ := max (z x p-p 2) 0
noncomputable def Mpart (x : ℝ) (p : V) : ℝ := max (-z x p-p 2) 0
noncomputable def G (x : ℝ) (p : V) : ℝ := z x p-Ppart x p+Mpart x p
noncomputable def Nscore (c : ℝ) := 2*exp (-(c^2/2))/(c^2*normalizer c)

theorem rho_reduction {c z : ℝ} (hc : 0≤c) :
    rho c z=z^2/2-(max (z-c) 0)^2/2-(max (-z-c) 0)^2/2 := by
  rw [rho_eq_piecewise hc]
  rcases le_or_gt 0 z with hz|hz
  · rw [abs_of_nonneg hz,max_eq_right (by linarith : -z-c≤0),zero_pow (by decide : (2:ℕ)≠0),zero_div,sub_zero]
    by_cases h : z≤c
    · rw [if_pos h,max_eq_right (sub_nonpos.mpr h)]; ring
    · rw [if_neg h,max_eq_left (sub_nonneg.mpr (le_of_not_ge h))]; ring
  · rw [abs_of_neg hz,max_eq_right (by linarith : z-c≤0),zero_pow (by decide : (2:ℕ)≠0),zero_div,sub_zero]
    by_cases h : -z≤c
    · rw [if_pos h,max_eq_right (sub_nonpos.mpr h)]; ring
    · rw [if_neg h,max_eq_left (sub_nonneg.mpr (le_of_not_ge h))]; ring

theorem positivePart_deriv (u : ℝ) :
    HasDerivAt (fun t : ℝ ↦ (max t 0)^2/2) (max u 0) u := by
  have h := UnivariateML.LocScaleHuber.penalty_hasDerivAt 0 (-u)
  have h' := h.comp u ((hasDerivAt_id u).neg)
  convert h' using 1
  · funext t
    simp
  · simp
     
theorem z_deriv (x : ℝ) {p : V} (hp : p∈domain) :
    HasFDerivAt (z x) (-(p 1)⁻¹ • pr 0 - (z x p/p 1) • pr 1) p := by
  have h := ((pr 0).hasFDerivAt (x:=p)).const_sub x
  have hi := (hasDerivAt_inv hp.1.ne').comp_hasFDerivAt p ((pr 1).hasFDerivAt (x:=p))
  convert h.mul hi using 1
  · funext q; simp [z,div_eq_mul_inv]
  · ext v
    simp [z,smul_apply,sub_apply,neg_apply]
    field_simp [hp.1.ne']
    ring

noncomputable def scoreCoord (x : ℝ) (p : V) (i : Fin 3) : ℝ :=
  ![G x p/p 1,(-1+z x p*G x p)/p 1,Nscore (p 2)-Ppart x p-Mpart x p] i

noncomputable def gradient (x : ℝ) (p : V) : V :=
  WithLp.toLp 2 (fun i ↦ scoreCoord x p i)

theorem logDensity_reduction (x : ℝ) {p : V} (hp : p∈domain) :
    logDensity x p=-log (p 1)-log (normalizer (p 2))-(z x p)^2/2+
      (Ppart x p)^2/2+(Mpart x p)^2/2 := by
  unfold logDensity Ppart Mpart
  rw [log_mul hp.1.ne' (normalizer_pos hp.2).ne',rho_reduction hp.2.le]
  ring

theorem log_deriv (x : ℝ) {p : V} (hp : p∈domain) :
    HasFDerivAt (logDensity x) (innerSL ℝ (gradient x p)) p := by
  have hs := hp.1
  have hc := hp.2
  have hz := z_deriv x hp
  have h1 := ((pr 1).hasFDerivAt (x:=p)).log hs.ne' |>.neg
  have h2 := (((normalizer_hasDerivAt hc).log (normalizer_pos hc).ne').comp_hasFDerivAt p
    ((pr 2).hasFDerivAt (x:=p))).neg
  have h3 := ((hz.pow 2).const_mul (1/2:ℝ)).neg
  have hP := (positivePart_deriv (z x p-p 2)).comp_hasFDerivAt p
    (hz.sub ((pr 2).hasFDerivAt (x:=p)))
  have hM := (positivePart_deriv (-z x p-p 2)).comp_hasFDerivAt p
    (hz.neg.sub ((pr 2).hasFDerivAt (x:=p)))
  have h := (((h1.add h2).add h3).add hP).add hM
  apply (h.congr_of_eventuallyEq ?_).congr_fderiv
  · ext v
    simp [gradient,scoreCoord,G,Ppart,Mpart,Nscore,PiLp.inner_apply,Real.inner_apply,Fin.sum_univ_three,
      smul_apply,sub_apply,add_apply,neg_apply]
    field_simp [hs.ne',hc.ne',(normalizer_pos hc).ne']
    ring
  · filter_upwards [domain_open.mem_nhds hp] with q hq
    rw [logDensity_reduction x hq]
    simp only [Pi.add_apply,Pi.sub_apply,Pi.neg_apply,Function.comp_apply,PiLp.proj_apply]
    unfold Ppart Mpart
    ring

theorem Nscore_smooth : ContDiffOn ℝ 1 Nscore (Ioi (0:ℝ)) := by
  have hn : ContDiffOn ℝ 1 normalizer (Ioi (0:ℝ)) := by
    rw [contDiffOn_one_iff_derivWithin (isOpen_Ioi : IsOpen (Ioi (0:ℝ))).uniqueDiffOn]
    refine ⟨fun c hc ↦ (normalizer_hasDerivAt hc).differentiableAt.differentiableWithinAt,?_⟩
    have he (c : ℝ) (hc : c∈Ioi (0:ℝ)) :
        derivWithin normalizer (Ioi 0) c = -(2*exp (-(c^2/2)))/c^2 := by
      rw [derivWithin_of_isOpen isOpen_Ioi hc,(normalizer_hasDerivAt hc).deriv]
    apply (show ContinuousOn (fun c : ℝ ↦ -(2*exp (-(c^2/2)))/c^2) (Ioi 0) from by
      fun_prop (disch := intro c hc; exact pow_ne_zero _ (show 0<c from hc).ne')).congr
    intro c hc
    exact he c hc
  unfold Nscore
  exact (by fun_prop : ContDiff ℝ 1 (fun c : ℝ ↦ 2*exp (-(c^2/2)))).contDiffOn.div
    ((contDiff_id.pow 2).contDiffOn.mul hn) (fun c hc ↦ by positivity [show 0<c from hc,normalizer_pos (show 0<c from hc)])

theorem scoreCoord_continuous (p : V) (i : Fin 3) : Continuous (fun x ↦ scoreCoord x p i) := by
  fin_cases i <;> simp only [scoreCoord,Matrix.cons_val_zero,Matrix.cons_val_one,Matrix.cons_val_two,
    Matrix.head_cons,Matrix.tail_cons] <;> unfold G Ppart Mpart z <;> fun_prop

theorem gradient_continuous (p : V) : Continuous (fun x ↦ gradient x p) :=
  (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).comp (continuous_pi fun i ↦ scoreCoord_continuous p i)

theorem gradient_measurable (p : V) : Measurable (fun x ↦ gradient x p) := (gradient_continuous p).measurable

theorem scoreCoord_differentiableAt (x : ℝ) {p : V} (hp : p∈domain)
    (hP : z x p-p 2≠0) (hM : -z x p-p 2≠0) (i : Fin 3) :
    DifferentiableAt ℝ (fun q ↦ scoreCoord x q i) p := by
  have hc := hp.2
  have hs := hp.1
  have hz := (z_deriv x hp).differentiableAt
  have hc' (i : Fin 3) : DifferentiableAt ℝ (fun q : V ↦ q i) p := (pr i).differentiableAt (x:=p)
  have hP' : DifferentiableAt ℝ (Ppart x) p := by
    have h := hz.sub (hc' 2)
    rcases lt_or_gt_of_ne hP with hn|hn
    · apply (differentiableAt_const (0:ℝ)).congr_of_eventuallyEq
      filter_upwards [h.continuousAt (Iio_mem_nhds hn)] with q hq
      exact max_eq_right hq.le
    · apply h.congr_of_eventuallyEq
      filter_upwards [h.continuousAt (Ioi_mem_nhds hn)] with q hq
      exact max_eq_left hq.le
  have hM' : DifferentiableAt ℝ (Mpart x) p := by
    have h := hz.neg.sub (hc' 2)
    rcases lt_or_gt_of_ne hM with hn|hn
    · apply (differentiableAt_const (0:ℝ)).congr_of_eventuallyEq
      filter_upwards [h.continuousAt (Iio_mem_nhds hn)] with q hq
      exact max_eq_right hq.le
    · apply h.congr_of_eventuallyEq
      filter_upwards [h.continuousAt (Ioi_mem_nhds hn)] with q hq
      exact max_eq_left hq.le
  have hG : DifferentiableAt ℝ (G x) p := (hz.sub hP').add hM'
  have hN0 : DifferentiableAt ℝ Nscore (p 2) := (Nscore_smooth.differentiableOn (by norm_num) (p 2) hc).differentiableAt (Ioi_mem_nhds hc)
  have hN := hN0.comp p (hc' 2)
  fin_cases i
  · change DifferentiableAt ℝ (fun q : V ↦ G x q/q 1) p
    have hh := hG.mul ((hc' 1).inv hs.ne')
    apply hh.congr_of_eventuallyEq
    filter_upwards [] with q
    exact div_eq_mul_inv _ _
  · change DifferentiableAt ℝ (fun q : V ↦ (-1+z x q*G x q)/q 1) p
    have hh := ((hz.mul hG).const_add (-1)).mul ((hc' 1).inv hs.ne')
    apply hh.congr_of_eventuallyEq
    filter_upwards [] with q
    exact div_eq_mul_inv _ _
  · change DifferentiableAt ℝ (fun q : V ↦ Nscore (q 2)-Ppart x q-Mpart x q) p
    exact (hN.sub hP').sub hM'

noncomputable def hessian (x : ℝ) (p : V) : V →L[ℝ] V := fderiv ℝ (gradient x) p

theorem gradient_deriv (x : ℝ) {p : V} (hp : p∈domain)
    (hP : z x p-p 2≠0) (hM : -z x p-p 2≠0) :
    HasFDerivAt (gradient x) (hessian x p) p := by
  have h : DifferentiableAt ℝ (gradient x) p := by
    rw [← differentiableWithinAt_univ,differentiableWithinAt_piLp]
    intro i
    exact (scoreCoord_differentiableAt x hp hP hM i).differentiableWithinAt
  exact h.hasFDerivAt

/-- Pointwise polynomial envelope for a primitive and its parameter
Lipschitz constant on a compact set. Closed under the operations in the
Huber score, including the moving positive-part join. -/
def BL (K : Set V) (f : ℝ→V→ℝ) (k : ℕ) : Prop :=
  ∃ C>0, (∀ x p,p∈K → |f x p| ≤C*(1+|x|)^k) ∧
    (∀ x p q,p∈K → q∈K → |f x p-f x q|≤C*(1+|x|)^k*‖p-q‖)

theorem BL.raise {K : Set V} {f : ℝ→V→ℝ} {k l : ℕ} (h : BL K f k) (hkl : k≤l) :
    BL K f l := by
  obtain ⟨C,hC,hb,hd⟩ := h
  refine ⟨C,hC,fun x p hp ↦ (hb x p hp).trans ?_,fun x p q hp hq ↦ (hd x p q hp hq).trans ?_⟩
  · exact mul_le_mul_of_nonneg_left (pow_le_pow_right₀ (by linarith [abs_nonneg x]) hkl) hC.le
  · exact mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_left
      (pow_le_pow_right₀ (by linarith [abs_nonneg x]) hkl) hC.le) (norm_nonneg _)

theorem BL.add {K : Set V} {f g : ℝ→V→ℝ} {k : ℕ} (hf : BL K f k) (hg : BL K g k) :
    BL K (fun x p ↦ f x p+g x p) k := by
  obtain ⟨A,hA,hfb,hfd⟩ := hf
  obtain ⟨B,hB,hgb,hgd⟩ := hg
  refine ⟨A+B,by positivity,?_ ,?_⟩
  · intro x p hp
    exact (abs_add_le _ _).trans (by nlinarith only [hfb x p hp,hgb x p hp])
  · intro x p q hp hq
    rw [show f x p+g x p-(f x q+g x q)=(f x p-f x q)+(g x p-g x q) by ring]
    exact (abs_add_le _ _).trans (by nlinarith only [hfd x p q hp hq,hgd x p q hp hq])

theorem BL.neg {K : Set V} {f : ℝ→V→ℝ} {k : ℕ} (hf : BL K f k) :
    BL K (fun x p ↦ -f x p) k := by
  obtain ⟨A,hA,hfb,hfd⟩ := hf
  refine ⟨A,hA,fun x p hp ↦ by simpa using hfb x p hp,fun x p q hp hq ↦ ?_⟩
  rw [show -f x p- -f x q=-(f x p-f x q) by ring,abs_neg]
  exact hfd x p q hp hq

theorem BL.sub {K : Set V} {f g : ℝ→V→ℝ} {k : ℕ} (hf : BL K f k) (hg : BL K g k) :
    BL K (fun x p ↦ f x p-g x p) k := by simpa [sub_eq_add_neg] using hf.add hg.neg

theorem BL.mul {K : Set V} {f g : ℝ→V→ℝ} {k l : ℕ} (hf : BL K f k) (hg : BL K g l) :
    BL K (fun x p ↦ f x p*g x p) (k+l) := by
  obtain ⟨A,hA,hfb,hfd⟩ := hf
  obtain ⟨B,hB,hgb,hgd⟩ := hg
  refine ⟨2*A*B,by positivity,?_ ,?_⟩
  · intro x p hp
    rw [abs_mul,pow_add]
    have h := mul_le_mul (hfb x p hp) (hgb x p hp) (abs_nonneg _) (by positivity)
    nlinarith only [h,show 0≤A*B*((1+|x|)^k*(1+|x|)^l) by positivity]
  · intro x p q hp hq
    rw [show f x p*g x p-f x q*g x q=(f x p-f x q)*g x p+f x q*(g x p-g x q) by ring]
    refine (abs_add_le _ _).trans ?_
    rw [abs_mul,abs_mul,pow_add]
    have h1 := mul_le_mul (hfd x p q hp hq) (hgb x p hp) (abs_nonneg _) (by positivity)
    have h2 := mul_le_mul (hfb x q hq) (hgd x p q hp hq) (abs_nonneg _) (by positivity)
    nlinarith only [h1,h2]

theorem BL.maxZero {K : Set V} {f : ℝ→V→ℝ} {k : ℕ} (hf : BL K f k) :
    BL K (fun x p ↦ max (f x p) 0) k := by
  obtain ⟨A,hA,hfb,hfd⟩ := hf
  refine ⟨A,hA,fun x p hp ↦ ?_,fun x p q hp hq ↦
    (abs_max_sub_max_le_abs _ _ _).trans (hfd x p q hp hq)⟩
  rw [abs_of_nonneg (le_max_right _ _)]
  exact max_le ((le_abs_self _).trans (hfb x p hp)) (by positivity)

theorem BL.const (K : Set V) (c : ℝ) : BL K (fun _ _ ↦ c) 0 := by
  refine ⟨|c|+1,by positivity,fun _ _ _ ↦ by simp,fun _ _ _ _ _ ↦ ?_⟩
  simp only [sub_self,abs_zero,pow_zero,mul_one]
  positivity

theorem BL.obs (K : Set V) : BL K (fun x _ ↦ x) 1 := by
  refine ⟨1,one_pos,fun x p hp ↦ by simp,fun x p q hp hq ↦ ?_⟩
  simp only [sub_self,abs_zero,pow_one,one_mul]
  positivity

theorem BL.coord {K : Set V} (hK : IsCompact K) (i : Fin 3) :
    BL K (fun _ p ↦ p i) 0 := by
  obtain ⟨A,hA⟩ := hK.isBounded.exists_norm_le
  refine ⟨|A|+1,by positivity,fun x p hp ↦ ?_,fun x p q hp hq ↦ ?_⟩
  · simp only [pow_zero,mul_one]
    exact ((PiLp.norm_apply_le p i).trans ((hA p hp).trans (le_abs_self _))).trans (by linarith)
  · simp only [pow_zero,mul_one]
    have hh : |p i-q i|≤‖p-q‖ := PiLp.norm_apply_le (p-q) i
    exact hh.trans (le_mul_of_one_le_left (norm_nonneg _) (by linarith [abs_nonneg A]))

theorem BL.scalar {K : Set V} (hK : IsCompact K) (hKD : K⊆domain)
    (i : Fin 3) (hi : ∀ p∈K,0<p i)
    (f : ℝ→ℝ) (hf : ContDiffOn ℝ 1 f (Ioi (0:ℝ))) :
    BL K (fun _ p ↦ f (p i)) 0 := by
  obtain ⟨R,hR⟩ := hK.isBounded.exists_norm_le
  have hd : ∃ d>0,∀ p∈K,d≤p i := by
    by_cases h : K.Nonempty
    · obtain ⟨p,hp,hmin⟩ := hK.exists_isMinOn h (PiLp.continuous_apply 2 _ i).continuousOn
      exact ⟨_,hi p hp,fun q hq ↦ hmin hq⟩
    · exact ⟨1,one_pos,fun p hp ↦ False.elim (h ⟨p,hp⟩)⟩
  obtain ⟨d,hd,hdq⟩ := hd
  let S := Icc d (|R|+1)
  have hS : S⊆Ioi (0:ℝ) := fun s hs ↦ hd.trans_le hs.1
  have hmem (p : V) (hp : p∈K) : p i∈S := ⟨hdq p hp,
    (le_abs_self _).trans ((PiLp.norm_apply_le p i).trans ((hR p hp).trans (by linarith [le_abs_self R])))⟩
  have hc := hf.continuousOn.mono hS
  obtain ⟨A,hA⟩ := (isCompact_Icc.image_of_continuousOn hc).isBounded.exists_norm_le
  have hD := (hf.continuousOn_fderiv_of_isOpen isOpen_Ioi (by norm_num)).mono hS
  obtain ⟨B,hB⟩ := (isCompact_Icc.image_of_continuousOn hD).isBounded.exists_norm_le
  let C := |A|+|B|+1
  refine ⟨C,by positivity,fun x p hp ↦ ?_,fun x p q hp hq ↦ ?_⟩
  · simp only [pow_zero,mul_one]
    exact (hA _ ⟨p i,hmem p hp,rfl⟩).trans (by dsimp [C]; linarith [le_abs_self A,abs_nonneg B])
  · simp only [pow_zero,mul_one]
    have hh := Convex.norm_image_sub_le_of_norm_hasFDerivWithin_le
      (f:=f) (f':=fderiv ℝ f) (C:=C)
      (fun s hs ↦ ((hf.differentiableOn (by norm_num) s (hS hs)).differentiableAt
        (Ioi_mem_nhds (hS hs))).hasFDerivAt.hasFDerivWithinAt)
      (fun s hs ↦ (hB _ ⟨s,hs,rfl⟩).trans (by dsimp [C]; linarith [le_abs_self B,abs_nonneg A]))
      (convex_Icc d (|R|+1)) (hmem q hq) (hmem p hp)
    rw [Real.norm_eq_abs,Real.norm_eq_abs] at hh
    exact hh.trans (mul_le_mul_of_nonneg_left (PiLp.norm_apply_le (p-q) i) (by positivity [show 0≤C by dsimp [C]; positivity]))

theorem norm_le_sum (v : V) : ‖v‖≤∑ i : Fin 3, ‖v i‖ := by
  rw [Fin.sum_univ_three]
  apply (sq_le_sq₀ (norm_nonneg _) (by positivity)).mp
  rw [EuclideanSpace.norm_sq_eq,Fin.sum_univ_three]
  nlinarith only [mul_nonneg (norm_nonneg (v 0)) (norm_nonneg (v 1)),
    mul_nonneg (norm_nonneg (v 0)) (norm_nonneg (v 2)),
    mul_nonneg (norm_nonneg (v 1)) (norm_nonneg (v 2))]

theorem score_envelopes {K : Set V} (hK : IsCompact K) (hKD : K⊆domain) :
    ∃ C>0, (∀ x p,p∈K → ‖gradient x p‖≤C*(1+|x|)^2) ∧
      (∀ x p q,p∈K → q∈K → ‖gradient x p-gradient x q‖≤C*(1+|x|)^2*‖p-q‖) := by
  have hcoord := BL.coord hK
  have hinv : BL K (fun _ p ↦ (p 1)⁻¹) 0 :=
    BL.scalar hK hKD 1 (fun p hp ↦ (hKD hp).1) (fun s ↦ s⁻¹)
      (contDiffOn_id.inv (fun s hs ↦ (show 0<s from hs).ne'))
  have hn : BL K (fun _ p ↦ Nscore (p 2)) 0 :=
    BL.scalar hK hKD 2 (fun p hp ↦ (hKD hp).2) Nscore Nscore_smooth
  have hz : BL K z 1 := by
    exact ((BL.obs K).sub ((hcoord 0).raise (by decide))).mul hinv
  have hP : BL K Ppart 1 := (hz.sub ((hcoord 2).raise (by decide))).maxZero
  have hM : BL K Mpart 1 := (hz.neg.sub ((hcoord 2).raise (by decide))).maxZero
  have hG : BL K G 1 := (hz.sub hP).add hM
  have h0 : BL K (fun x p ↦ scoreCoord x p 0) 2 := (hG.mul hinv).raise (by decide)
  have h1 : BL K (fun x p ↦ scoreCoord x p 1) 2 :=
    (((BL.const K (-1)).raise (by decide : 0≤1+1)).add (hz.mul hG)).mul hinv
  have h2 : BL K (fun x p ↦ scoreCoord x p 2) 2 :=
    ((((hn.raise (by decide : 0≤1)).sub hP).sub hM).raise (by decide))
  obtain ⟨A,hA,hA0,hA1⟩ := h0
  obtain ⟨B,hB,hB0,hB1⟩ := h1
  obtain ⟨D,hD,hD0,hD1⟩ := h2
  let C := A+B+D
  have hc : 0<C := by dsimp [C]; positivity
  refine ⟨C,hc,fun x p hp ↦ ?_,fun x p q hp hq ↦ ?_⟩
  · have h : ‖gradient x p‖≤∑ i : Fin 3, ‖gradient x p i‖ := norm_le_sum _
    rw [Fin.sum_univ_three] at h
    change ‖gradient x p‖≤|scoreCoord x p 0|+|scoreCoord x p 1|+|scoreCoord x p 2| at h
    dsimp [C]
    nlinarith only [h,hA0 x p hp,hB0 x p hp,hD0 x p hp]
  · have h : ‖gradient x p-gradient x q‖≤∑ i : Fin 3, ‖(gradient x p-gradient x q) i‖ := norm_le_sum _
    rw [Fin.sum_univ_three] at h
    change ‖gradient x p-gradient x q‖≤|scoreCoord x p 0-scoreCoord x q 0|+
      |scoreCoord x p 1-scoreCoord x q 1|+|scoreCoord x p 2-scoreCoord x q 2| at h
    dsimp [C]
    nlinarith only [h,hA1 x p q hp hq,hB1 x p q hp hq,hD1 x p q hp hq]

theorem gradient_independent {p v : V} (hp : p∈domain)
    {k : ℝ} (h : ∀ x, ⟪gradient x p,v⟫_ℝ=k) : v=0 := by
  have hs := hp.1
  have hc := hp.2
  have hcore (y : ℝ) (hy : |y|≤p 2) :
      y/p 1*v 0+(-1+y^2)/p 1*v 1+Nscore (p 2)*v 2=k := by
    have hz : z (p 0+p 1*y) p=y := by unfold z; field_simp [hs.ne']; ring
    have hP : Ppart (p 0+p 1*y) p=0 := by unfold Ppart; rw [hz,max_eq_right (by linarith [(abs_le.mp hy).2])]
    have hM : Mpart (p 0+p 1*y) p=0 := by unfold Mpart; rw [hz,max_eq_right (by linarith [(abs_le.mp hy).1])]
    have hG : G (p 0+p 1*y) p=y := by simp [G,hz,hP,hM]
    have hh := h (p 0+p 1*y)
    simp [gradient,scoreCoord,PiLp.inner_apply,Fin.sum_univ_three,hz,hP,hM,hG] at hh
    linarith only [hh,show (-1+y*y)/p 1*v 1=(-1+y^2)/p 1*v 1 by ring]
  let d := p 2/2
  have hd : 0<d := half_pos hc
  have h1 := hcore d (by rw [abs_of_pos hd]; dsimp [d]; linarith)
  have h2 := hcore (-d) (by rw [abs_of_neg (neg_neg_of_pos hd),neg_neg]; dsimp [d]; linarith)
  have h0 := hcore 0 (by simpa using hc.le)
  have hz0 : d/p 1*v 0=0 := by linear_combination (h1-h2)/2
  have hv0 : v 0=0 := (mul_eq_zero.mp hz0).resolve_left (div_pos hd hs).ne'
  have hz1 : d^2/p 1*v 1=0 := by linear_combination (h1+h2)/2-h0
  have hv1 : v 1=0 := (mul_eq_zero.mp hz1).resolve_left (div_pos (sq_pos_of_pos hd) hs).ne'
  let y := p 2+1
  have hz : z (p 0+p 1*y) p=y := by unfold z; field_simp [hs.ne']; ring
  have hP : Ppart (p 0+p 1*y) p=1 := by
    unfold Ppart; rw [hz]; dsimp [y]; rw [show p 2+1-p 2=1 by ring]; norm_num
  have hM : Mpart (p 0+p 1*y) p=0 := by unfold Mpart; rw [hz,max_eq_right (by dsimp [y]; linarith)]
  have hh := h (p 0+p 1*y)
  simp [gradient,scoreCoord,PiLp.inner_apply,Fin.sum_univ_three,hv0,hv1,hP,hM] at hh
  have hv2 : v 2=0 := by rw [hv0,hv1] at h0; ring_nf at h0 hh; linarith
  ext i
  fin_cases i <;> assumption

theorem weight_integrable {p : V} (hp : p∈domain) (k : ℕ) :
    Integrable (fun x : ℝ ↦ (1+|x|)^k) (law p) := by
  obtain ⟨C,a,hC,ha,hD⟩ := density_exp_upper hp
  rw [integrable_law_iff]
  apply ((Asymptotics.Burr.integrable_tail_pow k ha).const_mul C).mono'
    ((density_continuous p).mul ((continuous_const.add continuous_abs).pow k)).aestronglyMeasurable
  filter_upwards [] with x
  change ‖density x p*(1+|x|)^k‖≤C*((1+|x|)^k*exp (-a*|x|))
  rw [Real.norm_of_nonneg (mul_nonneg (density_pos x p).le (by positivity))]
  calc
    _ ≤ (C*exp (-a*|x|))*(1+|x|)^k := mul_le_mul_of_nonneg_right (hD x) (by positivity)
    _ = _ := by ring

theorem local_score_envelopes {p : V} (hp : p∈domain) :
    ∃ r > (0:ℝ), Metric.closedBall p r ⊆ domain ∧
      ∃ B > (0:ℝ), (∀ x q, q∈Metric.closedBall p r →
        ‖gradient x q‖≤B*(1+|x|)^2) ∧
      (∀ x q t, q∈Metric.closedBall p r → t∈Metric.closedBall p r →
        ‖gradient x q-gradient x t‖≤B*(1+|x|)^2*‖q-t‖) := by
  obtain ⟨r,hr,hball⟩ := Metric.mem_nhds_iff.mp (domain_open.mem_nhds hp)
  have hsub : Metric.closedBall p (r/2) ⊆ domain :=
    (Metric.closedBall_subset_ball (by linarith)).trans hball
  obtain ⟨B,hB,hE,hL⟩ := score_envelopes (isCompact_closedBall p (r/2)) hsub
  exact ⟨r/2,half_pos hr,hsub,B,hB,hE,hL⟩

noncomputable def rem (p q : V) (x : ℝ) :=
  C1RemainderCommon.remainder (logDensity x) p (innerSL ℝ (gradient x p)) q

theorem remainder_class {p : V} (hp : p∈domain) :
    ∃ r > (0:ℝ), Metric.closedBall p r ⊆ domain ∧
      (∀ x, Continuous (fun q : Metric.closedBall p r ↦ rem p q x)) ∧
      (∀ q : Metric.closedBall p r, Measurable (rem p q)) ∧
      (∀ q : Metric.closedBall p r, MemLp (rem p q) 4 (law p)) ∧
      ∃ K : ℝ≥0, ∀ q t : Metric.closedBall p r,
        (∫ x,(rem p q x-rem p t x)^4 ∂law p)≤(K:ℝ)^4*dist q t^4 := by
  obtain ⟨r,hr,hsub,B,hB,hE,hL⟩ := local_score_envelopes hp
  let L (x : ℝ) := B*(1+|x|)^2
  have hn (x : ℝ) : 0≤L x := by unfold L; positivity
  have hm : AEStronglyMeasurable L (law p) := by unfold L; fun_prop
  have h4 : Integrable (fun x ↦ (L x)^4) (law p) := by
    convert (weight_integrable hp 8).const_mul (B^4) using 1
    funext x
    unfold L
    ring
  have hLp : MemLp L 4 (law p) := by
    apply (integrable_norm_rpow_iff hm (by norm_num : (4:ℝ≥0∞)≠0) (by norm_num : (4:ℝ≥0∞)≠∞)).mp
    simpa [Real.norm_of_nonneg (hn _),Real.rpow_natCast] using h4
  have h4' : Integrable (fun x ↦ (2*L x)^4) (law p) := by
    convert h4.const_mul (2^4) using 1 <;> funext x <;> ring
  refine ⟨r,hr,hsub,?_⟩
  apply C1RemainderCommon.remainder_class hr logDensity
    (fun x q ↦ innerSL ℝ (gradient x q)) L hn hLp h4'
  · exact fun q _ ↦ (logDensity_continuous q).measurable
  · exact fun v ↦ ((gradient_continuous p).inner continuous_const).measurable
  · exact fun x q hq ↦ log_deriv x (hsub hq)
  · intro x q hq
    rw [← map_sub,innerSL_apply_norm]
    exact hL x q p hq (Metric.mem_closedBall_self hr.le)

theorem chart_continuousOn : ContinuousOn chart domain := by
  have h (i : Fin 3) : Continuous (fun p : V ↦ p i) := PiLp.continuous_apply 2 _ i
  have hw : Continuous (fun p : V ↦ width (p 2)) := continuous_const.min (h 2)
  have hs : ContinuousOn (fun p : V ↦ shape (p 2)) domain :=
    (h 2).continuousOn.div (continuous_const.add (h 2)).continuousOn
      (fun q hq ↦ ne_of_gt (by linarith [hq.2]))
  have hl : ContinuousOn (fun p : V ↦ log (p 1/width (p 2))) domain :=
    ((h 1).continuousOn.div hw.continuousOn (s := domain) (fun q hq ↦ (width_pos hq.2).ne')).log
      (fun q hq ↦ (div_pos hq.1 (width_pos hq.2)).ne')
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).comp_continuousOn
  apply continuousOn_pi.mpr
  intro i
  fin_cases i
  · exact (h 0).continuousOn
  · exact hl
  · exact hs

theorem compact_density_envelope {K : Set V} (hK : IsCompact K) (hKD : K⊆domain) :
    ∃ C a : ℝ,0<C ∧ 0<a ∧ ∀ x q,q∈K → density x q≤C*exp (-a*|x|) := by
  obtain ⟨C,a,hC,ha,hD⟩ := chart_exp_envelope
    (hK.image_of_continuousOn (chart_continuousOn.mono hKD))
    (by rintro _ ⟨q,hq,rfl⟩; exact chart_mem (hKD hq))
  refine ⟨C,a,hC,ha,fun x q hq ↦ ?_⟩
  have hh := hD x (chart q) (mem_image_of_mem _ hq)
  simpa only [chartDensity,chartLog_eq x (hKD hq),density] using hh

local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 3)

theorem gradient_integrable {p : V} (hp : p∈domain) :
    Integrable (fun x ↦ gradient x p) (law p) := by
  obtain ⟨r,hr,hsub,B,hB,hE,hL⟩ := local_score_envelopes hp
  exact ((weight_integrable hp 2).const_mul B).mono' (gradient_continuous p).aestronglyMeasurable
    (ae_of_all _ fun x ↦ hE x p (Metric.mem_closedBall_self hr.le))

theorem scoreCoord_square_integrable {p : V} (hp : p∈domain) (i : Fin 3) :
    Integrable (fun x ↦ (scoreCoord x p i)^2) (law p) := by
  obtain ⟨r,hr,hsub,B,hB,hE,hL⟩ := local_score_envelopes hp
  apply ((weight_integrable hp 4).const_mul (B^2)).mono'
    ((scoreCoord_continuous p i).pow 2).aestronglyMeasurable
  filter_upwards [] with x
  change ‖(scoreCoord x p i)^2‖≤B^2*(1+|x|)^4
  rw [Real.norm_of_nonneg (sq_nonneg _)]
  have hi := PiLp.norm_apply_le (gradient x p) i
  change ‖scoreCoord x p i‖ ≤ ‖gradient x p‖ at hi
  have hh := pow_le_pow_left₀ (norm_nonneg _) (hi.trans (hE x p (Metric.mem_closedBall_self hr.le))) 2
  rw [Real.norm_eq_abs,sq_abs] at hh
  nlinarith only [hh,show (B*(1+|x|)^2)^2=B^2*(1+|x|)^4 by ring]

theorem scoreCoord_memLp {p : V} (hp : p∈domain) (i : Fin 3) :
    MemLp (fun x ↦ scoreCoord x p i) 2 (law p) :=
  (memLp_two_iff_integrable_sq (scoreCoord_continuous p i).aestronglyMeasurable).2
    (scoreCoord_square_integrable hp i)

theorem density_deriv (x : ℝ) {p : V} (hp : p∈domain) :
    HasFDerivAt (density x) (density x p • innerSL ℝ (gradient x p)) p :=
  (log_deriv x hp).exp

private noncomputable def scoreDensity (q : V) (x : ℝ) : V :=
  density x q • gradient x q

private theorem scoreDensity_measurable (q : V) : Measurable (scoreDensity q) :=
  (density_continuous q).measurable.smul (gradient_measurable q)

theorem centered_score {p : V} (hp : p ∈ domain) :
    (∫ x, gradient x p ∂law p) = 0 := by
  obtain ⟨r,hr,hball,B,hB,hE,hL⟩ := local_score_envelopes hp
  obtain ⟨C,a,hC,ha,hD⟩ := compact_density_envelope (isCompact_closedBall p r) hball
  let K := Metric.closedBall p r
  have hK : IsCompact K := isCompact_closedBall _ _
  have hpK : p ∈ K := Metric.mem_closedBall_self hr.le
  let F' (q : V) (x : ℝ) : V →L[ℝ] ℝ := density x q • innerSL ℝ (gradient x q)
  have hfm (q : V) : Measurable (fun x ↦ density x q) := (density_continuous q).measurable
  have hfmi : AEStronglyMeasurable (F' p) volume :=
    (((density_continuous p).measurable).smul ((innerSL ℝ).continuous.measurable.comp
      (gradient_measurable p))).aestronglyMeasurable
  let E (x : ℝ) := C*B*((1+|x|)^2*exp (-a*|x|))
  have hEi : Integrable E := (Asymptotics.Burr.integrable_tail_pow 2 ha).const_mul (C*B)
  have hbound (x : ℝ) (q : V) (hq : q ∈ K) : ‖F' q x‖ ≤ E x := by
    unfold F' E
    rw [norm_smul,Real.norm_of_nonneg (density_pos x q).le,innerSL_apply_norm]
    calc
      _ ≤ (C*exp (-a*|x|))*(B*(1+|x|)^2) :=
        mul_le_mul (hD x q hq) (hE x q hq) (norm_nonneg _) (by positivity)
      _ = _ := by ring
  have hF'i : Integrable (F' p) := hEi.mono' hfmi (ae_of_all _ fun x ↦ hbound x p hpK)
  have hpD : p ∈ domain := hp
  have hder := hasFDerivAt_integral_of_dominated_of_fderiv_le
    (F := fun q x ↦ density x q) (F' := F') (μ := volume) (x₀ := p) (s := K)
    (Metric.closedBall_mem_nhds p hr)
    (Eventually.of_forall fun q ↦ (hfm q).aestronglyMeasurable) (density_integrable hpD)
    hfmi (ae_of_all _ hbound) hEi
    (ae_of_all _ fun x q hq ↦ density_deriv x (hball hq))
  have heq : (fun q ↦ ∫ x, density x q) =ᶠ[𝓝 p] fun _ ↦ (1:ℝ) := by
    filter_upwards [Metric.closedBall_mem_nhds p hr] with q hq
    exact density_integral (hball hq)
  have hz := (hder.congr_of_eventuallyEq heq.symm).unique (hasFDerivAt_const 1 p)
  have hweighted : Integrable (scoreDensity p) := by
    apply hEi.mono' (scoreDensity_measurable p).aestronglyMeasurable
    filter_upwards [] with x
    have hh := hbound x p hpK
    change ‖density x p • gradient x p‖ ≤ E x
    rw [norm_smul]
    simpa only [F',norm_smul,innerSL_apply_norm] using hh
  rw [law,integral_withDensity_eq_integral_toReal_smul ((density_continuous p).measurable).ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  have hE' (x : ℝ) : (ENNReal.ofReal (density x p)).toReal = density x p :=
    ENNReal.toReal_ofReal (density_pos _ p).le
  simp only [hE']
  have hh := (innerSL ℝ).integral_comp_comm hweighted
  simp only [scoreDensity,map_smul] at hh
  change (∫ x,F' p x) = innerSL ℝ (∫ x,density x p • gradient x p) at hh
  rw [hz] at hh
  have hn := congrArg norm hh.symm
  rw [innerSL_apply_norm,norm_zero] at hn
  exact norm_eq_zero.mp hn

noncomputable def information (p : V) : Matrix (Fin 3) (Fin 3) ℝ :=
  fun i j ↦ covariance (fun x ↦ scoreCoord x p i) (fun x ↦ scoreCoord x p j) (law p)

theorem score_projection_memLp {p : V} (hp : p ∈ domain) (v : V) :
    MemLp (fun x ↦ ⟪gradient x p,v⟫_ℝ) 2 (law p) := by
  simp only [PiLp.inner_apply, Real.inner_apply]
  exact memLp_finsetSum _ fun i _ ↦ (scoreCoord_memLp hp i).mul_const (v i)

theorem score_projection_mean {p : V} (hp : p ∈ domain) (v : V) :
    (∫ x, ⟪gradient x p,v⟫_ℝ ∂law p) = 0 := by
  have h := (innerSL ℝ v).integral_comp_comm (gradient_integrable hp)
  rw [centered_score hp,map_zero] at h
  change (∫ x, ⟪v,gradient x p⟫_ℝ ∂law p) = 0 at h
  simpa only [real_inner_comm v] using h

theorem scoreCoord_mean {p : V} (hp : p ∈ domain) (i : Fin 3) :
    (∫ x, scoreCoord x p i ∂law p) = 0 := by
  have h := (PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 3 ↦ ℝ) i).integral_comp_comm (gradient_integrable hp)
  rw [centered_score hp,map_zero] at h
  simpa [gradient] using h

theorem score_variance {p : V} (hp : p ∈ domain) (v : V) :
    Var[fun x ↦ ⟪gradient x p,v⟫_ℝ; law p] = ⟪op (information p) v,v⟫_ℝ := by
  let := probability hp
  have h := scoreCoord_memLp hp
  rw [← covariance_self (score_projection_memLp hp v).aemeasurable,
    real_inner_comm v (op (information p) v), Matrix.inner_toEuclideanCLM]
  simp only [PiLp.inner_apply, Real.inner_apply,gradient]
  rw [covariance_fun_sum_fun_sum (fun i ↦ (h i).mul_const (v i))
    (fun i ↦ (h i).mul_const (v i))]
  simp only [covariance_mul_const_left, covariance_mul_const_right, Matrix.mulVec, dotProduct,
    Finset.mul_sum, information]
  exact Finset.sum_congr rfl fun i _ ↦ Finset.sum_congr rfl fun j _ ↦ by ring


theorem information_posDef {p : V} (hp : p ∈ domain) :
    (information p).PosDef := by
  let := probability hp
  refine Matrix.posDef_iff_dotProduct_mulVec.mpr ⟨?_,?_⟩
  · ext i j
    simp [Matrix.conjTranspose_apply, information, covariance_comm]
  intro x hx
  let v : V := WithLp.toLp 2 x
  suffices hv : 0 < Var[fun y ↦ ⟪gradient y p,v⟫_ℝ; law p] by
    rw [score_variance hp, real_inner_comm, Matrix.inner_toEuclideanCLM] at hv
    simpa [v] using hv
  apply lt_of_le_of_ne' (variance_nonneg _ _)
  intro hzero
  have hae := ae_eq_integral_of_variance_eq_zero (score_projection_memLp hp v) hzero
  have hac : (volume : Measure ℝ) ≪ law p := fun A hA ↦ (law_null_iff p A).mp hA
  have hc : Continuous (fun x ↦ gradient x p) :=
    (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).comp
      (continuous_pi fun i ↦ scoreCoord_continuous p i)
  have he := Measure.eq_of_ae_eq (hac.ae_eq hae)
    (hc.inner continuous_const) continuous_const
  exact hx (congrArg WithLp.ofLp (gradient_independent hp (congrFun he)))

theorem scoreMoments {p : V} (hp : p ∈ domain) :
    ScoreMoments (law p) (fun x ↦ gradient x p) (information p) :=
  ⟨information_posDef hp,gradient_measurable p,score_projection_memLp hp,
    score_projection_mean hp,score_variance hp⟩

theorem information_entry {p : V} (hp : p ∈ domain) (i j : Fin 3) :
    information p i j = ∫ x, scoreCoord x p i*scoreCoord x p j ∂law p := by
  let := probability hp
  unfold information
  rw [covariance_eq_sub (scoreCoord_memLp hp i) (scoreCoord_memLp hp j),
    scoreCoord_mean hp i,scoreCoord_mean hp j,zero_mul,sub_zero]
  rfl


end Asymptotics.HuberRegular
