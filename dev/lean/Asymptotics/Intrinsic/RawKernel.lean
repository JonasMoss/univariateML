module

public import Asymptotics.Intrinsic.RawOscillation
import all Asymptotics.Intrinsic.Envelope
import all Asymptotics.Intrinsic.Drift

set_option linter.style.header false

/-!
# Raw square-root kernels modulo a fixed finite-dimensional space

## Deviations

The multiplier is locally bounded. The baseline, linear terms and tangent
versions use a common finite-dimensional space with square-integrable
evaluation norm. Small normal chords are required, as supplied by flat
secants. No regularity of the multiplier or projection coefficients is used.
-/

@[expose] public section
open MeasureTheory Filter ProbabilityTheory RealInnerProductSpace
namespace Asymptotics.Intrinsic

variable {X ι V : Type*} [MeasurableSpace X] {μ ν : Measure X}
    [NormedAddCommGroup V]

private structure Budget (μ : Measure X) (f : X → ℝ) (b : ℝ) : Prop where
  mem : MemLp f 2 μ
  bound : ‖mem.toLp f‖ ≤ b

variable {f g : X → ℝ} {b d : ℝ}

private theorem budget_sq (hf : MemLp f 2 μ) :
    ‖hf.toLp f‖ ^ 2 = ∫ x, f x ^ 2 ∂μ := by
  rw [norm_sq_integral]
  exact integral_congr_ae (hf.coeFn_toLp.mono fun _ hx ↦ congrArg (· ^ 2) hx)

private theorem Budget.sq (h : Budget μ f b) :
    (∫ x, f x ^ 2 ∂μ) ≤ b ^ 2 := by
  rw [← budget_sq h.mem]
  exact pow_le_pow_left₀ (norm_nonneg _) h.bound 2

private theorem Budget.of_sq (hf : MemLp f 2 μ) (hb : 0 ≤ b)
    (h : (∫ x, f x ^ 2 ∂μ) ≤ b ^ 2) : Budget μ f b :=
  ⟨hf,le_of_sq_le_sq ((budget_sq hf).trans_le h) hb⟩

private theorem Budget.add (h : Budget μ f b) (k : Budget μ g d) :
    Budget μ (fun x ↦ f x + g x) (b + d) := by
  refine ⟨h.mem.add k.mem,?_⟩
  change ‖(h.mem.add k.mem).toLp (f + g)‖ ≤ _
  rw [MemLp.toLp_add h.mem k.mem]
  exact (norm_add_le _ _).trans (add_le_add h.bound k.bound)

private theorem Budget.mul (h : Budget μ f b) {c : ℝ} (hc : 0 ≤ c) :
    Budget μ (fun x ↦ c * f x) (c * b) := by
  refine ⟨h.mem.const_smul c,?_⟩
  change ‖(h.mem.const_smul c).toLp (c • f)‖ ≤ _
  rw [MemLp.toLp_const_smul c h.mem,norm_smul,Real.norm_of_nonneg hc]
  exact mul_le_mul_of_nonneg_left h.bound hc

variable {D : Submodule ℝ (Lp ℝ 2 μ)} {e : X → D →L[ℝ] ℝ}

/-- Lift a raw class by a bounded scalar and a small finite-rank correction.
The scalar coordinate is scaled by the current radius. -/
theorem Oscillation.lift_kernel {F G : ι → X → ℝ} {z : ι → V}
    {r M L t : ℝ} (hr : 0 < r) (hM : 1 ≤ M) (hL : 0 ≤ L)
    (ht : 0 < t) (ht' : (1 + M) * t ≤ 1)
    (h : Oscillation μ F z (M * r) L (t * r))
    (hv : ∀ u : D, ⇑(u : Lp ℝ 2 μ) =ᵐ[μ] fun x ↦ e x u)
    (he : MemLp (fun x ↦ ‖e x‖) 2 μ)
    {c : ι → ℝ} {u : ι → D} (hc : ∀ i, |c i| ≤ M)
    (hu : ∀ i, ‖u i‖ ≤ (1 + M) * t * r)
    (hg : ∀ i x, G i x = c i * F i x + e x (u i)) :
    Oscillation μ G (fun i ↦ (z i,r * c i,u i)) (M * r)
      (2 * M * L + 1 + ‖he.toLp _‖) ((M + (1 + M) * ‖he.toLp _‖) * t * r) := by
  have hM' : 0 < M := by linarith
  have ht1 : t ≤ 1 := by nlinarith
  have hev (v : D) : MemLp (fun x ↦ e x v) 2 μ := (Lp.memLp _).ae_eq (hv v)
  have hE : Budget μ (fun x ↦ ‖e x‖) ‖he.toLp _‖ := ⟨he,le_rfl⟩
  obtain ⟨B,hB,hb,hd⟩ := h.globalBound
  have hB' := Budget.of_sq hB (by positivity : 0 ≤ t * r) hb
  refine ⟨?_,?_,?_,?_⟩
  · intro i
    simp only [Prod.norm_def,max_le_iff,Real.norm_eq_abs,abs_mul,abs_of_pos hr]
    exact ⟨h.radius i,(mul_le_mul_of_nonneg_left (hc i) hr.le).trans_eq (mul_comm _ _),
      (hu i).trans (mul_le_mul_of_nonneg_right (ht'.trans hM) hr.le)⟩
  · intro i
    rw [show G i = _ from funext (hg i)]
    exact ((h.square i).const_mul _).add (hev _)
  · have H := (hB'.mul hM'.le).add (hE.mul (by positivity : 0 ≤ (1 + M) * t * r))
    refine ⟨_,H.mem,H.sq.trans_eq (by ring),?_⟩
    filter_upwards [hd] with x hx
    intro i
    rw [hg]
    refine (abs_add_le _ _).trans (add_le_add ?_ ?_)
    · rw [abs_mul]
      exact mul_le_mul (hc i) (hx i) (abs_nonneg _) hM'.le
    · rw [mul_comm]
      exact ((e x).le_opNorm _).trans (mul_le_mul_of_nonneg_left (hu i) (norm_nonneg _))
  intro y w hw hwr
  obtain ⟨a,W,ha,hW,hw',hd'⟩ := h.cell y.1 w hw hwr
  have hW' := Budget.of_sq hW (by positivity : 0 ≤ L * w) hw'
  by_cases hy : |y.2.1 / r| ≤ 2 * M
  · let k := y.2.1 / r
    have H := (((hW'.mul (by positivity : 0 ≤ 2 * M))).add
      (hB'.mul (by positivity : 0 ≤ w / r))).add (hE.mul hw.le)
    refine ⟨_,_,(ha.const_mul k).add (hev y.2.2),H.mem,H.sq.trans ?_,?_⟩
    · apply pow_le_pow_left₀ (by positivity)
      rw [show w / r * (t * r) = t * w by field_simp]
      nlinarith only [mul_le_mul_of_nonneg_right ht1 hw.le]
    filter_upwards [hd,hd'] with x hx hx'
    intro i hi
    simp only [Prod.norm_def,Prod.fst_sub,Prod.snd_sub,max_le_iff,Real.norm_eq_abs] at hi
    have hk : |c i - k| ≤ w / r := by
      rw [show c i - k = (r * c i - y.2.1) / r by unfold k; field_simp,
        abs_div,abs_of_pos hr]
      exact div_le_div_of_nonneg_right hi.2.1 hr.le
    simp only [hg,Pi.add_apply]
    rw [show c i * F i x + e x (u i) - (k * a x + e x y.2.2) =
      k * (F i x - a x) + (c i - k) * F i x + e x (u i - y.2.2) by rw [map_sub]; ring]
    refine (abs_add_le _ _).trans (add_le_add ((abs_add_le _ _).trans (add_le_add ?_ ?_)) ?_)
    · rw [abs_mul]
      exact mul_le_mul hy (hx' i hi.1) (abs_nonneg _) (by positivity)
    · rw [abs_mul]
      exact mul_le_mul hk (hx i) (abs_nonneg _) (by positivity)
    · rw [mul_comm]
      exact ((e x).le_opNorm _).trans (mul_le_mul_of_nonneg_left hi.2.2 (norm_nonneg _))
  refine ⟨0,0,MemLp.zero,MemLp.zero,by simp [sq_nonneg],ae_of_all _ fun x i hi ↦ ?_⟩
  simp only [Prod.norm_def,Prod.fst_sub,Prod.snd_sub,max_le_iff,Real.norm_eq_abs] at hi
  exfalso
  apply hy
  rw [abs_div,abs_of_pos hr,div_le_iff₀ hr]
  have hh := abs_sub_abs_le_abs_sub y.2.1 (r * c i)
  rw [abs_sub_comm,abs_mul,abs_of_pos hr] at hh
  nlinarith [hi.2.1,mul_le_mul_of_nonneg_left (hc i) hr.le]

variable {m n : ℕ} {M ρ : ℝ} {p : X → ℝ} {Q : Set (X → ℝ)}
    {T : Submodule ℝ (Lp ℝ 2 μ)} [T.HasOrthogonalProjection]
    {s : X → EuclideanSpace ℝ (Fin n)} {a : (X → ℝ) → EuclideanSpace ℝ (Fin n)}
    {F : EuclideanSpace ℝ (Fin m) → X → ℝ}
    {R : EuclideanSpace ℝ (Fin m) → Lp ℝ 2 μ}
local notation "Y" => EuclideanSpace ℝ (Fin m)

/-- The raw kernel is its remainder plus an element of D. In applications
D spans the baseline, the raw derivative range and the tangent frame.
Only the fitted laws in the local ball need representations. -/
structure RawKernelCover (p : X → ℝ) (Q : Set (X → ℝ)) (v : (X → ℝ) → X → ℝ)
    (F : Y → X → ℝ) (e : X → D →L[ℝ] ℝ) (M ρ : ℝ) : Prop where
  scale : 1 ≤ M
  radius : 0 < ρ
  versions : ∀ u : D, ⇑(u : Lp ℝ 2 μ) =ᵐ[μ] fun x ↦ e x u
  moment : MemLp (fun x ↦ ‖e x‖) 2 μ
  truth : ∃ u : D, ∀ x, Real.sqrt (p x) = e x u
  tangent : ∀ q ∈ Q, ∃ u : D, ∀ x, v q x = e x u
  kernel : ∀ r : ℝ, 0 < r → r ≤ ρ → ∀ q ∈ Q, hellingerSq μ p q ≤ r ^ 2 →
    ∃ (y : Y) (c : ℝ) (w : D), ‖y‖ ≤ M * r ∧ |2 * c| ≤ M ∧
      ∀ x, Real.sqrt (q x) = c * (F y x + e x w)

variable {v : (X → ℝ) → X → ℝ}

/-- Cancellation is automatic in D. Only the total correction needs to
be small, even when its individual coefficients are large. -/
theorem RawKernelCover.decompose (H : RawKernelCover p Q v F e M ρ)
    (hp : Integrable p μ ∧ ∀ x, 0 ≤ p x)
    {q : X → ℝ} (hq : Integrable q μ ∧ ∀ x, 0 ≤ q x)
    (hv : ⇑(T.starProjection (chord μ p q)) =ᵐ[μ] v q)
    {r t : ℝ} (hr : 0 < r) (hrρ : r ≤ ρ) (hm : q ∈ Q) (hd : hellingerSq μ p q ≤ r ^ 2)
    (hn : ‖normalPart T (chord μ p q)‖ ≤ t * r)
    (hf : ∀ y, ‖y‖ ≤ M * r → ⇑(R y) =ᵐ[μ] F y ∧ ‖R y‖ ≤ t * r) :
    ∃ (y : Y) (c : ℝ) (u : D), ‖y‖ ≤ M * r ∧ |c| ≤ M ∧ ‖u‖ ≤ (1 + M) * t * r ∧
      ∀ x, residual p q (v q) x = c * F y x + e x u := by
  obtain ⟨y,c,w,hy,hc,hw⟩ := H.kernel r hr hrρ q hm hd
  obtain ⟨b,hb⟩ := H.truth
  obtain ⟨j,hj⟩ := H.tangent q hm
  let u := (2 * c) • w - (2 : ℝ) • b - j
  have hu (x : X) : residual p q (v q) x = 2 * c * F y x + e x u := by
    unfold residual u
    rw [hw,hb,hj,map_sub,map_sub,map_smul,map_smul,smul_eq_mul,smul_eq_mul]
    ring
  refine ⟨y,2 * c,u,hy,hc,?_,hu⟩
  have heq : (u : Lp ℝ 2 μ) = normalPart T (chord μ p q) - (2 * c) • R y := by
    apply Lp.ext
    unfold normalPart
    filter_upwards [H.versions u,Lp.coeFn_sub (chord μ p q - T.starProjection (chord μ p q))
      ((2 * c) • R y),Lp.coeFn_sub (chord μ p q) (T.starProjection (chord μ p q)),
      chord_ae hp.1 hp.2 hq.1 hq.2,hv,Lp.coeFn_smul (2 * c) (R y),(hf y hy).1]
      with x hx hs hs' hch hval hsm hfy
    rw [hx,hs,Pi.sub_apply,hs',Pi.sub_apply,hch,hval,hsm,Pi.smul_apply,hfy,smul_eq_mul]
    change e x u = residual p q (v q) x - _
    rw [hu]
    ring
  change ‖(u : Lp ℝ 2 μ)‖ ≤ _
  rw [heq]
  refine (norm_sub_le _ _).trans ?_
  rw [norm_smul,Real.norm_eq_abs]
  have hM := H.scale
  exact (add_le_add hn (mul_le_mul hc (hf y hy).2 (norm_nonneg _) (by linarith))).trans_eq
    (by ring)

/-- A nonzero baseline and raw oscillation suffice to bound the normalizer. -/
theorem RawKernelCover.of_normalize (h : RawOscillation μ F R)
    (hv : ∀ u : D, ⇑(u : Lp ℝ 2 μ) =ᵐ[μ] fun x ↦ e x u)
    (he : MemLp (fun x ↦ ‖e x‖) 2 μ)
    (b : D) (hb : b ≠ 0) (J : Y →L[ℝ] D)
    (hp : ∀ x, Real.sqrt (p x) = e x b / ‖b‖)
    (ht : ∀ q ∈ Q, ∃ u : D, ∀ x, v q x = e x u)
    (hM : 0 < M) (hρ : 0 < ρ)
    (cover : ∀ r : ℝ, 0 < r → r ≤ ρ → ∀ q ∈ Q, hellingerSq μ p q ≤ r ^ 2 →
      ∃ y : Y, ‖y‖ ≤ M * r ∧ ∀ x, Real.sqrt (q x) =
        (F y x + e x (b + J y)) / ‖(b : Lp ℝ 2 μ) + ((J y : Lp ℝ 2 μ) + R y)‖) :
    ∃ C l : ℝ, RawKernelCover p Q v F e C l := by
  have hb' : 0 < ‖b‖ := norm_pos_iff.mpr hb
  obtain ⟨_,_,ho⟩ := h
  obtain ⟨l,hl,hd⟩ := ho 1 one_pos
  let α := ‖b‖ / 2 / (‖J‖ + 1)
  have hα : 0 < α := by unfold α; positivity
  refine ⟨max 1 (max M (4 / ‖b‖)),min ρ (min l α / M),le_max_left _ _,
    lt_min hρ (div_pos (lt_min hl hα) hM),hv,he,⟨‖b‖⁻¹ • b,?_⟩,ht,?_⟩
  · intro x
    rw [hp,map_smul,smul_eq_mul,div_eq_mul_inv,mul_comm]
  intro r hr hr' q hq hq'
  obtain ⟨hrρ,hrl⟩ := le_min_iff.mp hr'
  obtain ⟨y,hy,hy'⟩ := cover r hr hrρ q hq hq'
  obtain ⟨hyl,hya⟩ := le_min_iff.mp (hy.trans
    (by rw [mul_comm]; exact (le_div_iff₀ hM).mp hrl : M * r ≤ min l α))
  obtain ⟨hv',hw'⟩ := hd (min l α) (lt_min hl hα) (min_le_left _ _)
  have hsmall := RawOscillation.bound hv' hw' (by positivity) y (le_min hyl hya)
  let w := (J y : Lp ℝ 2 μ) + R y
  have hw : ‖w‖ ≤ ‖b‖ / 2 := by
    refine (norm_add_le _ _).trans ((add_le_add
      ((J.le_opNorm y).trans (mul_le_mul_of_nonneg_left hya (norm_nonneg _)))
      (hsmall.trans (mul_le_mul_of_nonneg_left (min_le_right _ _) zero_le_one))).trans ?_)
    rw [← add_mul,mul_comm]
    exact (le_div_iff₀ (by positivity)).mp (le_refl α)
  let N := ‖(b : Lp ℝ 2 μ) + w‖
  have hn : ‖b‖ / 2 ≤ N := by
    have hh := norm_sub_le ((b : Lp ℝ 2 μ) + w) w
    rw [add_sub_cancel_right] at hh
    change ‖b‖ ≤ N + ‖w‖ at hh
    linarith
  have hn' : 0 < N := (half_pos hb').trans_le hn
  refine ⟨y,N⁻¹,b + J y,hy.trans (mul_le_mul_of_nonneg_right
    ((le_max_left _ _).trans (le_max_right _ _)) hr.le),?_,?_⟩
  · refine le_trans ?_ ((le_max_right _ _).trans (le_max_right _ _))
    rw [abs_of_pos (by positivity : 0 < 2 * N⁻¹),← div_eq_mul_inv,div_le_div_iff₀ hn' hb']
    linarith
  intro x
  rw [hy',div_eq_mul_inv,mul_comm]


/-- Uniform population control for the projected class in the original
dominating measure, before division by the truth root. -/
theorem RawKernelCover.oscillation (H : RawKernelCover p Q v F e M ρ)
    (h : RawOscillation μ F R) (hp : p ∈ Q)
    (hq : ∀ q ∈ Q, Integrable q μ ∧ ∀ x, 0 ≤ q x)
    (hv : ∀ q ∈ Q, ⇑(T.starProjection (chord μ p q)) =ᵐ[μ] v q)
    (hn : NormalSmall μ p Q T) :
    ∃ L : ℝ, 0 ≤ L ∧ ∀ ε : ℝ, 0 < ε → ∃ b : ℝ, 0 < b ∧ ∀ r : ℝ, 0 < r → r ≤ b →
      ∃ z : {q ∈ Q | hellingerSq μ p q ≤ r ^ 2} → Y × ℝ × D,
        Oscillation μ (fun i ↦ residual p i.val (v i.val)) z (M * r) L (ε * r) := by
  have hM : 0 < M := lt_of_lt_of_le zero_lt_one H.scale
  obtain ⟨L,hL,ho⟩ := h
  refine ⟨2 * M * L + 1 + ‖H.moment.toLp _‖,by positivity,?_⟩
  intro ε hε
  let C := M + (1 + M) * ‖H.moment.toLp _‖
  have hC : 0 < C := by unfold C; positivity
  let t := min (ε / C) (1 / (1 + M))
  have ht : 0 < t := by unfold t; positivity
  have ht' : (1 + M) * t ≤ 1 := by
    rw [mul_comm]
    exact (le_div_iff₀ (by positivity)).mp (min_le_right _ _)
  have htε : C * t ≤ ε := by
    rw [mul_comm]
    exact (le_div_iff₀ hC).mp (min_le_left _ _)
  obtain ⟨b,hb,hb'⟩ := hn (t ^ 2) (by positivity)
  obtain ⟨l,hl,hl'⟩ := ho (t / M) (by positivity)
  refine ⟨min (min ρ b) (l / M),lt_min (lt_min H.radius hb) (by positivity),?_⟩
  intro r hr hsmall
  simp only [le_min_iff] at hsmall
  obtain ⟨hver,hraw⟩ := hl' (M * r) (by positivity)
    (by rw [mul_comm]; exact (le_div_iff₀ hM).mp hsmall.2)
  rw [show t / M * (M * r) = t * r by field_simp] at hraw
  have hf (y : Y) (hy : ‖y‖ ≤ M * r) : ⇑(R y) =ᵐ[μ] F y ∧ ‖R y‖ ≤ t * r :=
    ⟨hver y hy,RawOscillation.bound hver hraw (by positivity) y hy⟩
  let I := {q ∈ Q | hellingerSq μ p q ≤ r ^ 2}
  have small (i : ↥I) : ‖normalPart T (chord μ p i.val)‖ ≤ t * r := by
    apply le_of_sq_le_sq _ (by positivity)
    rw [mul_pow]
    exact hb' r hr hsmall.1.2 _ i.property.1 i.property.2
  choose z c u hz hc hu hg using fun i : ↥I ↦ H.decompose (hq p hp) (hq _ i.property.1)
    (hv _ i.property.1) hr hsmall.1.1 i.property.1 i.property.2 (small i) hf
  have ho := hraw.reindex (fun i : ↥I ↦ ⟨z i,hz i⟩)
  have htarg := ho.lift_kernel (G := fun i ↦ residual p i.val (v i.val))
    hr H.scale hL ht ht' H.versions H.moment hc hu hg
  refine ⟨_,htarg.radius,htarg.square,?_,htarg.cell⟩
  obtain ⟨W,hW,hW',hall⟩ := htarg.globalBound
  exact ⟨W,hW,hW'.trans (pow_le_pow_left₀ (by positivity)
    (mul_le_mul_of_nonneg_right htε hr.le) 2),hall⟩

/-- Both statistical controls from raw oscillation. -/
theorem RawKernelCover.controls (H : RawKernelCover p Q (tangentValue p s a) F e M ρ)
    (h : RawOscillation μ F R) (hp : p ∈ Q) (hm : Measurable p)
    (hl : ν = μ.withDensity fun x ↦ ENNReal.ofReal (p x))
    (hq : ∀ q ∈ Q, Integrable q μ ∧ ∀ x, 0 ≤ q x)
    (hv : ∀ q ∈ Q, ⇑(T.starProjection (chord μ p q)) =ᵐ[μ] tangentValue p s a q)
    (hs : FlatSecants (chord μ p '' Q) T) :
    UniformFlat μ p Q (tangentValue p s a) ∧
      LocalOscillationIn (Y × ℝ × D) μ ν p Q s a := by
  obtain ⟨L,hL,ho⟩ := H.oscillation h hp hq hv (hs.normalSmall hp hq)
  constructor
  · intro ε hε
    obtain ⟨b,hb,hb'⟩ := ho (Real.sqrt ε) (by positivity)
    refine ⟨b,hb,fun r hr hrb ↦ ?_⟩
    obtain ⟨z,hz⟩ := hb' r hr hrb
    obtain ⟨B,hi,he,hd⟩ := hz.globalBound
    rw [mul_pow,Real.sq_sqrt hε.le] at he
    exact ⟨B,hi.integrable_sq,he,hd.mono fun _ hx q hq' hd' ↦ hx ⟨q,hq',hd'⟩⟩
  refine ⟨M,L,zero_lt_one.trans_le H.scale,hL,fun t ht ↦ ?_⟩
  obtain ⟨b,hb,hb'⟩ := ho t ht
  refine ⟨b,hb,fun r hr hrb ↦ ?_⟩
  obtain ⟨z,hz⟩ := hb' r hr hrb
  refine ⟨z,hz.observe hm (hq p hp).2 hl ?_⟩
  rw [hl]
  apply (ae_withDensity_iff hm.ennreal_ofReal).mpr
  exact ae_of_all _ fun x hx i ↦ observed_residual p i.val s a
    (ENNReal.ofReal_ne_zero_iff.mp hx) ((hq _ i.property.1).2 x)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
local notation "E" => EuclideanSpace ℝ (Fin n)

/-- The projected Gaussian limit with both uniformity inputs discharged
by raw oscillation. -/
theorem RawKernelCover.gaussian [MeasurableSpace (Lp ℝ 2 μ)] [BorelSpace (Lp ℝ 2 μ)]
    [SecondCountableTopology (Lp ℝ 2 μ)] [FiniteDimensional ℝ D]
    (H : RawKernelCover p Q (tangentValue p s a) F e M ρ)
    (h : RawOscillation μ F R)
    (hl : ν = μ.withDensity fun x ↦ ENNReal.ofReal (p x))
    (hq : ∀ q ∈ Q, Measurable q ∧ Integrable q μ ∧ (∀ x, 0 ≤ q x) ∧ (∫ x, q x ∂μ) = 1)
    (hscore : Measurable s) (hmom : MemLp s 2 ν)
    (hiso : (∫ x, gram s x ∂ν) = ContinuousLinearMap.id ℝ E)
    (hv : ∀ q ∈ Q, ⇑(T.starProjection (chord μ p q)) =ᵐ[μ] tangentValue p s a q)
    (S : IIDSample P ν) (hp : p ∈ Q) (J : E →ₗᵢ[ℝ] Lp ℝ 2 μ)
    (hc : ∀ u : E, (∫ x, ⟪s x, u⟫ ∂ν) = 0)
    (hj : ∀ u, J u ∈ T)
    (hs : FlatSecants (chord μ p '' Q) T) (hfill : FillsTangent (chord μ p '' Q) T)
    (ha : ∀ q ∈ Q, J (a q) = T.starProjection (chord μ p q))
    {fit : ℕ → Ω → X → ℝ}
    (hcons : ∀ ρ η : ℝ, 0 < ρ → 0 < η → ∀ᶠ n : ℕ in atTop,
      P.real {ω | ρ ^ 2 < hellingerSq μ p (fit n ω)} < η)
    (hf : ∀ δ η : ℝ, 0 < δ → 0 < η → ∀ᶠ n : ℕ in atTop,
      P.real {ω | ¬ Compares S p Q n ω (fit n ω) δ} < η)
    (hm : ∀ n, AEMeasurable (fun ω ↦ scaled μ p n (fit n ω)) P) :
    TendstoInDistribution (fun n ω ↦ scaled μ p n (fit n ω)) atTop J (fun _ ↦ P)
      (multivariateGaussian (0 : E) 1) := by
  obtain ⟨hu,ho⟩ := H.controls h hp (hq p hp).1 hl
    (fun q hq' ↦ ⟨(hq q hq').2.1,(hq q hq').2.2.1⟩) hv hs
  have model : FlatModel μ ν p Q s a T :=
    ⟨hl,hq p hp,hq,hscore,hmom,hiso,hv,fun q hq' ↦ by rw [← ha q hq',J.norm_map],hu⟩
  exact model.gaussian_of_graph S hp J hc hj hs hfill
    (model.empirical_of_oscillationIn S J hj hc ha ho) hcons hf hm

end Asymptotics.Intrinsic
end
