module

public import UnivariateML.Family.GB4Gamma
public import UnivariateML.Family.GB4LargePower
public import UnivariateML.Family.GB4Normal
public import UnivariateML.Family.GB2CModal
public import Mathlib.Topology.Instances.EReal.Lemmas

set_option linter.style.header false

/-! Joint superlevel exhaustion of the all-free GB2 log chart. -/

@[expose] public section

open Real Filter Set Topology MeasureTheory

namespace UnivariateML.GB4Failure

open GB4Modal GB4Gamma GB4LargePower

noncomputable section

/-- The finite coordinates are log scale, power, lower and upper shape. -/
abbrev Param := ℝ × ℝ × ℝ × ℝ

def Domain : Set Param := univ ×ˢ (Ioi 0 ×ˢ (Ioi 0 ×ˢ Ioi 0))

def logDensity (z : Param) : ℝ → ℝ := GBTGB2.logDensity z.1 z.2.1 z.2.2.1 z.2.2.2

def objective {n : ℕ} (y : Fin n → ℝ) (z : Param) : ℝ :=
  (∑ i, logDensity z (y i)) / n

/-- The location coordinate on each face is the mode. Gamma reflections
are indicated by the sign of the offset. Exponential rates are reciprocal,
so zero is the one-sided limit. -/
inductive Face where
  | normal (m C : ℝ)
  | gamma (m a p : ℝ)
  | inverseGamma (m a q : ℝ)
  | exponential (m u w : ℝ)

def Face.valid : Face → Prop
  | .normal _ C => 0 < C
  | .gamma _ a p => 0 < a ∧ 0 < p
  | .inverseGamma _ a q => 0 < a ∧ 0 < q
  | .exponential _ u w => 0 ≤ u ∧ 0 ≤ w ∧ 0 < u + w

def Face.trace (f : Face) (θ y : ℝ) : ℝ :=
  match f with
  | .normal m C => exp (-(C / 2) * (y - m) ^ 2) / sqrt (π / (C / 2))
  | .gamma m a p => exp (-gammaLoss a p (y - m)) / gammaIntegral a p
  | .inverseGamma m a q => exp (-gammaLoss a q (-(y - m))) / gammaIntegral a q
  | .exponential m u w => (if y = m then θ else kernel u w (y - m)) / (u + w)

def Face.height {n : ℕ} (f : Face) (y : Fin n → ℝ) : ℝ :=
  (∑ i, log (f.trace 1 (y i))) / n

def Face.supported {n : ℕ} (f : Face) (y : Fin n → ℝ) : Prop :=
  f.valid ∧ ∀ i, 0 < f.trace 1 (y i)

/-- Only one-sided cutoffs can incur a contact penalty. -/
def Face.contactFactor (f : Face) (θ : ℝ) : Prop :=
  θ ∈ Icc (0 : ℝ) 1 ∧
    match f with
    | .exponential _ u w => 0 < u → 0 < w → θ = 1
    | _ => θ = 1

private theorem trace_le_full (f : Face) (hf : f.valid) {θ : ℝ} (hθ : θ ≤ 1) (y : ℝ) :
    f.trace θ y ≤ f.trace 1 y := by
  cases f with
  | exponential m u w =>
    change 0 ≤ u ∧ 0 ≤ w ∧ 0 < u + w at hf
    change (if y = m then θ else kernel u w (y - m)) / (u + w) ≤
      (if y = m then 1 else kernel u w (y - m)) / (u + w)
    split_ifs
    · exact div_le_div_of_nonneg_right hθ hf.2.2.le
    · rfl
  | _ => rfl

private theorem curvature_identity {a p q : ℝ} (ha : 0 < a) (hp : 0 < p) (hq : 0 < q) :
    a = curvature a p q * ((a * p)⁻¹ + (a * q)⁻¹) := by
  unfold curvature
  field_simp [ha.ne', hp.ne', hq.ne', (add_pos hp hq).ne']
  ring

private theorem shape_inv {ι : Type*} {l : Filter ι} {a p : ι → ℝ} {b u : ℝ}
    (ha : Tendsto a l (𝓝 b)) (hu : Tendsto (fun j ↦ (a j * p j)⁻¹) l (𝓝 u))
    (hap : ∀ᶠ j in l, 0 < a j) :
    Tendsto (fun j ↦ (p j)⁻¹) l (𝓝 (b * u)) := by
  apply (ha.mul hu).congr'
  filter_upwards [hap] with j hj
  rw [mul_inv_rev, mul_comm (p j)⁻¹, ← mul_assoc, mul_inv_cancel₀ hj.ne', one_mul]

private theorem shape_atTop {ι : Type*} {l : Filter ι} {p : ι → ℝ}
    (hp : Tendsto (fun j ↦ (p j)⁻¹) l (𝓝 0)) (hpos : ∀ᶠ j in l, 0 < p j) :
    Tendsto p l atTop := by
  have he : Tendsto (fun j ↦ (p j)⁻¹) l (𝓝[>] 0) :=
    tendsto_nhdsWithin_iff.mpr ⟨hp, hpos.mono fun _ h ↦ inv_pos.mpr h⟩
  exact (tendsto_inv_nhdsGT_zero.comp he).congr (fun j ↦ inv_inv (p j))

private theorem mode_coordinates {ι : Type*} {l : Filter ι} {v a p q : ι → ℝ}
    {m b P Q : ℝ} (hb : 0 < b) (hP : 0 < P) (hQ : 0 < Q)
    (ha : Tendsto a l (𝓝 b)) (hp : Tendsto p l (𝓝 P)) (hq : Tendsto q l (𝓝 Q))
    (hm : Tendsto (fun j ↦ mode (v j) (a j) (p j) (q j)) l (𝓝 m)) :
    Tendsto (fun j ↦ (v j, a j, p j, q j)) l
      (𝓝 (m - log (P / Q) / b, b, P, Q)) := by
  have hr := (hp.div hq hQ.ne').log (div_pos hP hQ).ne'
  have hv : Tendsto v l (𝓝 (m - log (P / Q) / b)) := by
    apply (hm.sub (hr.div ha hb.ne')).congr
    intro j
    change mode (v j) (a j) (p j) (q j) - log (p j / q j) / a j = v j
    simp [mode]
  exact hv.prodMk_nhds (ha.prodMk_nhds (hp.prodMk_nhds hq))

/-- A sequence has a finite admissible subsequential limit, or every
observation converges along a subsequence to a positive trace of a
supported face. At an exponential contact the same factor multiplies
the full density at each tie. -/
theorem superlevel_exhaustion {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    (hne : ∃ i j, y i ≠ y j) (c : ℝ) (z : ℕ → Param)
    (hz : ∀ j, z j ∈ Domain) (hh : ∀ j, c ≤ objective y (z j)) :
    ∃ φ : ℕ → ℕ, StrictMono φ ∧
      ((∃ b ∈ Domain, Tendsto (z ∘ φ) atTop (𝓝 b)) ∨
       (∃ f : Face, f.supported y ∧ ∃ θ, f.contactFactor θ ∧
          ∀ i, 0 < f.trace θ (y i) ∧
            Tendsto (fun j ↦ exp (logDensity (z (φ j)) (y i))) atTop
              (𝓝 (f.trace θ (y i))))) := by
  let a (j : ℕ) := (z j).2.1
  let p (j : ℕ) := (z j).2.2.1
  let q (j : ℕ) := (z j).2.2.2
  let v (j : ℕ) := (z j).1
  let m (j : ℕ) := mode (v j) (a j) (p j) (q j)
  let A (j : ℕ) := (a j * p j)⁻¹
  let D (j : ℕ) := (a j * q j)⁻¹
  let C (j : ℕ) := curvature (a j) (p j) (q j)
  have ha (j : ℕ) : 0 < a j := (hz j).2.1
  have hp (j : ℕ) : 0 < p j := (hz j).2.2.1
  have hq (j : ℕ) : 0 < q j := (hz j).2.2.2
  obtain ⟨_, M, hM⟩ := GBTGB2.log_sample_superlevel hn y hne c
  obtain ⟨l, hl, hlow⟩ := sample_density_lower_bound hn y hne c
  have hface (f : Face) (hf : f.valid) (φ : ℕ → ℕ) {θ : ℝ} (hθ : θ ∈ Icc (0 : ℝ) 1)
      (ht : ∀ i, Tendsto (fun j ↦ exp (logDensity (z (φ j)) (y i))) atTop
        (𝓝 (f.trace θ (y i)))) :
      f.supported y ∧ ∀ i, 0 < f.trace θ (y i) ∧
        Tendsto (fun j ↦ exp (logDensity (z (φ j)) (y i))) atTop
          (𝓝 (f.trace θ (y i))) := by
    have hpos (i : Fin n) : 0 < f.trace θ (y i) :=
      hl.trans_le (ge_of_tendsto (ht i) (.of_forall fun j ↦
        hlow (v (φ j)) (ha (φ j)) (hp (φ j)) (hq (φ j)) (hh (φ j)) i))
    exact ⟨⟨hf, fun i ↦ (hpos i).trans_le (trace_le_full f hf hθ.2 _)⟩,
      fun i ↦ ⟨hpos i, ht i⟩⟩
  have hbox (j : ℕ) : (m j, A j, D j) ∈
      Icc (-M) M ×ˢ (Icc 0 (exp (-c)) ×ˢ Icc 0 (exp (-c))) := by
    have hrl := GBTGB2.superlevel_tail_rates hn y (ha j) (hp j) (hq j) (hh j)
    have hm := (hM (v j) (ha j) (hp j) (hq j) (hh j)).2.2
    refine ⟨abs_le.mp hm, ⟨(inv_pos.mpr (mul_pos (ha j) (hp j))).le, ?_⟩,
      ⟨(inv_pos.mpr (mul_pos (ha j) (hq j))).le, ?_⟩⟩
    · rw [exp_neg]; exact (inv_le_inv₀ (mul_pos (ha j) (hp j)) (exp_pos _)).mpr hrl.1
    · rw [exp_neg]; exact (inv_le_inv₀ (mul_pos (ha j) (hq j)) (exp_pos _)).mpr hrl.2
  obtain ⟨⟨m₀, u, w⟩, hmem, φ, hφ, hlim⟩ :=
    (isCompact_Icc.prod (isCompact_Icc.prod isCompact_Icc)).tendsto_subseq hbox
  have hu : 0 ≤ u := hmem.2.1.1
  have hw : 0 ≤ w := hmem.2.2.1
  obtain ⟨b, ψ, hψ, hb⟩ := CompactSpace.tendsto_subseq (fun j ↦ (a (φ j) : EReal))
  let f := φ ∘ ψ
  have hf : StrictMono f := hφ.comp hψ
  change Tendsto (fun j ↦ (m (φ j), A (φ j), D (φ j))) atTop (𝓝 (m₀, u, w)) at hlim
  have hm : Tendsto (m ∘ f) atTop (𝓝 m₀) :=
    ((continuous_fst.tendsto (m₀, u, w)).comp hlim).comp hψ.tendsto_atTop
  have hA : Tendsto (A ∘ f) atTop (𝓝 u) :=
    ((continuous_snd.fst.tendsto (m₀, u, w)).comp hlim).comp hψ.tendsto_atTop
  have hD : Tendsto (D ∘ f) atTop (𝓝 w) :=
    ((continuous_snd.snd.tendsto (m₀, u, w)).comp hlim).comp hψ.tendsto_atTop
  have hb₀ : (0 : EReal) ≤ b := ge_of_tendsto hb (.of_forall fun j ↦ by
    change (0 : EReal) ≤ (a (f j) : EReal)
    exact_mod_cast (ha (f j)).le)
  cases b using EReal.rec with
  | bot => exact ((by norm_num : ¬ (0 : EReal) ≤ ⊥) hb₀).elim
  | top =>
    have ha' : Tendsto (a ∘ f) atTop atTop := EReal.tendsto_coe_nhds_top_iff.mp hb
    have hp' : ∀ᶠ j in atTop, 0 < p (f j) := .of_forall fun j ↦ hp (f j)
    have hq' : ∀ᶠ j in atTop, 0 < q (f j) := .of_forall fun j ↦ hq (f j)
    have hs : 0 < u + w := by
      by_contra! h
      have hu₀ : u = 0 := by linarith
      have hw₀ : w = 0 := by linarith
      have hA' : Tendsto (fun j ↦ a (f j) * p (f j)) atTop atTop :=
        shape_atTop (hu₀ ▸ hA) (.of_forall fun j ↦ mul_pos (ha (f j)) (hp (f j)))
      have hD' : Tendsto (fun j ↦ a (f j) * q (f j)) atTop atTop :=
        shape_atTop (hw₀ ▸ hD) (.of_forall fun j ↦ mul_pos (ha (f j)) (hq (f j)))
      exact no_two_infinite_rates hn y hne c ha' hp' hq' hA' hD'
        (.of_forall fun j ↦ hh (f j))
    obtain ⟨θ, hθ, hboth, χ, hχ, ht⟩ := large_power_sample_trace y hu hw hs ha' hp' hq' hA hD hm
    obtain ⟨hsup, ht'⟩ := hface (.exponential m₀ u w) ⟨hu, hw, hs⟩ (f ∘ χ) hθ ht
    exact ⟨f ∘ χ, hf.comp hχ, Or.inr ⟨_, hsup, θ, ⟨hθ, hboth⟩, ht'⟩⟩
  | coe b =>
    have hbpos : 0 ≤ b := by exact_mod_cast hb₀
    have ha' : Tendsto (a ∘ f) atTop (𝓝 b) := EReal.tendsto_coe.mp hb
    obtain ⟨L, B, hL, hcurv⟩ := bounded_power_curvature hn y hne c (b + 1)
    have hcb : ∀ᶠ j in atTop, (C ∘ f) j ∈ Icc L B := by
      filter_upwards [ha'.eventually (Iio_mem_nhds (lt_add_one b))] with j hj
      exact hcurv (v (f j)) (ha (f j)) (hp (f j)) (hq (f j)) hj.le (hh (f j))
    obtain ⟨C₀, hC₀, χ, hχ, hC⟩ := isCompact_Icc.tendsto_subseq' hcb.frequently
    let g := f ∘ χ
    have hg : StrictMono g := hf.comp hχ
    have hχ' := hχ.tendsto_atTop
    have hm' : Tendsto (m ∘ g) atTop (𝓝 m₀) := hm.comp hχ'
    have hA' : Tendsto (A ∘ g) atTop (𝓝 u) := hA.comp hχ'
    have hD' : Tendsto (D ∘ g) atTop (𝓝 w) := hD.comp hχ'
    have ha'' : Tendsto (a ∘ g) atTop (𝓝 b) := ha'.comp hχ'
    have hpos : ∀ᶠ j in atTop, 0 < a (g j) ∧ 0 < p (g j) ∧ 0 < q (g j) :=
      .of_forall fun j ↦ ⟨ha (g j), hp (g j), hq (g j)⟩
    have hrel : b = C₀ * (u + w) :=
      tendsto_nhds_unique ha''
        ((hC.mul (hA'.add hD')).congr (fun j ↦ (curvature_identity
          (ha (g j)) (hp (g j)) (hq (g j))).symm))
    have hd (i : Fin n) : Tendsto (fun j ↦ y i - m (g j)) atTop (𝓝 (y i - m₀)) :=
      hm'.const_sub _
    have h1 : (1 : ℝ) ∈ Icc 0 1 := ⟨zero_le_one, le_rfl⟩
    refine ⟨g, hg, ?_⟩
    rcases eq_or_lt_of_le hbpos with rfl | hbpos
    · have hCpos := hL.trans_le hC₀.1
      obtain ⟨hs, ht⟩ := hface (.normal m₀ C₀) hCpos g h1 (fun i ↦ by
        have h := GB4Normal.normal_trace hCpos ha'' (hd i) hpos hC (v := v ∘ g)
        exact h.congr (fun j ↦ by simp [logDensity, m, v, a, p, q]))
      exact Or.inr ⟨_, hs, 1, ⟨h1, rfl⟩, ht⟩
    · have hsum : 0 < u + w := by
        have hcp := hL.trans_le hC₀.1
        by_contra! hh
        have := mul_nonpos_of_nonneg_of_nonpos hcp.le hh
        linarith only [hrel, this, hbpos]
      have hpi := shape_inv ha'' hA' (hpos.mono fun _ hj ↦ hj.1)
      have hqi := shape_inv ha'' hD' (hpos.mono fun _ hj ↦ hj.1)
      rcases eq_or_lt_of_le hu with rfl | hu
      · have hw' : 0 < w := by simpa only [zero_add] using hsum
        have hq₀ : 0 < (b * w)⁻¹ := inv_pos.mpr (mul_pos hbpos hw')
        have hqL : Tendsto (q ∘ g) atTop (𝓝 ((b * w)⁻¹)) :=
          (hqi.inv₀ (mul_pos hbpos hw').ne').congr (fun j ↦ inv_inv (q (g j)))
        have hpL : Tendsto (p ∘ g) atTop atTop :=
          shape_atTop (by simpa only [mul_zero, Function.comp_apply] using hpi)
            (hpos.mono fun _ hj ↦ hj.2.1)
        obtain ⟨hs, ht⟩ := hface (.inverseGamma m₀ b ((b * w)⁻¹)) ⟨hbpos, hq₀⟩ g h1
          (fun i ↦ by
            have h := inverse_gamma_trace hbpos hq₀ ha'' hpL hqL (hd i) (v := v ∘ g)
            exact h.congr (fun j ↦ by simp [logDensity, m, v, a, p, q]))
        exact Or.inr ⟨_, hs, 1, ⟨h1, rfl⟩, ht⟩
      · have hp₀ : 0 < (b * u)⁻¹ := inv_pos.mpr (mul_pos hbpos hu)
        have hpL : Tendsto (p ∘ g) atTop (𝓝 ((b * u)⁻¹)) :=
          (hpi.inv₀ (mul_pos hbpos hu).ne').congr (fun j ↦ inv_inv (p (g j)))
        rcases eq_or_lt_of_le hw with rfl | hw
        · have hqL : Tendsto (q ∘ g) atTop atTop :=
            shape_atTop (by simpa only [mul_zero, Function.comp_apply] using hqi)
              (hpos.mono fun _ hj ↦ hj.2.2)
          obtain ⟨hs, ht⟩ := hface (.gamma m₀ b ((b * u)⁻¹)) ⟨hbpos, hp₀⟩ g h1
            (fun i ↦ by
              have h := gamma_trace hbpos hp₀ ha'' hpL hqL (hd i) (v := v ∘ g)
              exact h.congr (fun j ↦ by simp [logDensity, m, v, a, p, q]))
          exact Or.inr ⟨_, hs, 1, ⟨h1, rfl⟩, ht⟩
        · have hq₀ := inv_pos.mpr (mul_pos hbpos hw)
          have hqL : Tendsto (q ∘ g) atTop (𝓝 ((b * w)⁻¹)) :=
            (hqi.inv₀ (mul_pos hbpos hw).ne').congr (fun j ↦ inv_inv (q (g j)))
          exact Or.inl ⟨(m₀ - log ((b * u)⁻¹ / (b * w)⁻¹) / b, b, (b * u)⁻¹, (b * w)⁻¹),
            ⟨mem_univ _, hbpos, hp₀, hq₀⟩,
            mode_coordinates hbpos hp₀ hq₀ ha'' hpL hqL hm'⟩

/-- Every escaping case is detected by at least one of these coordinates
on a positive sample superlevel. -/
def escapeSize (z : Param) : ℝ :=
  max (max z.2.1 z.2.1⁻¹) (max z.2.2.1 z.2.2.2)

private theorem height_limit {n : ℕ} (y : Fin n → ℝ)
    {z : ℕ → Param} {f : Face} (hf : f.supported y)
    (ht : ∀ i, Tendsto (fun j ↦ exp (logDensity (z j) (y i))) atTop
      (𝓝 (f.trace 1 (y i)))) :
    Tendsto (fun j ↦ objective y (z j)) atTop (𝓝 (f.height y)) := by
  have hs (i : Fin n) : Tendsto (fun j ↦ logDensity (z j) (y i)) atTop
      (𝓝 (log (f.trace 1 (y i)))) := by
    simpa only [log_exp] using (ht i).log (hf.2 i).ne'
  simpa only [objective, Face.height] using
    (tendsto_finsetSum Finset.univ (fun i _ ↦ hs i)).div_const (n : ℝ)

/-- A positive sample trace has a finite log height bounded by the full
face height, with every repeated contact retaining its multiplicity. -/
theorem sample_trace_height {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    {z : ℕ → Param} {f : Face} (hf : f.supported y) {θ : ℝ}
    (hθ : f.contactFactor θ)
    (ht : ∀ i, 0 < f.trace θ (y i) ∧
      Tendsto (fun j ↦ exp (logDensity (z j) (y i))) atTop (𝓝 (f.trace θ (y i)))) :
    ∃ c ≤ f.height y, Tendsto (fun j ↦ objective y (z j)) atTop (𝓝 c) := by
  have hnR : (0 : ℝ) < n := by exact_mod_cast hn
  let c := (∑ i, log (f.trace θ (y i))) / n
  have hs (i : Fin n) : Tendsto (fun j ↦ logDensity (z j) (y i)) atTop
      (𝓝 (log (f.trace θ (y i)))) := by
    simpa only [log_exp] using (ht i).2.log (ht i).1.ne'
  refine ⟨c, ?_, (tendsto_finsetSum Finset.univ (fun i _ ↦ hs i)).div_const (n : ℝ)⟩
  apply div_le_div_of_nonneg_right _ hnR.le
  exact Finset.sum_le_sum (fun i _ ↦ log_le_log (ht i).1 (trace_le_full f hf.1 hθ.1.2 _))

private theorem gamma_path (m a p : ℝ) (ha : 0 < a) (hp : 0 < p)
    (reflection : Bool) {n : ℕ} (y : Fin n → ℝ) :
    ∃ z : ℕ → Param, (∀ j, z j ∈ Domain) ∧ Tendsto (escapeSize ∘ z) atTop atTop ∧
      ∀ i, Tendsto (fun j ↦ exp (logDensity (z j) (y i))) atTop
        (𝓝 ((if reflection then Face.inverseGamma m a p else Face.gamma m a p).trace 1 (y i))) := by
  let q (j : ℕ) : ℝ := j + 1
  have hq (j : ℕ) : 0 < q j := by dsimp [q]; positivity
  have hqL : Tendsto q atTop atTop :=
    tendsto_atTop_add_const_right atTop (1 : ℝ) tendsto_natCast_atTop_atTop
  cases reflection
  · let v (j : ℕ) := m - log (p / q j) / a
    let z (j : ℕ) : Param := (v j, a, p, q j)
    refine ⟨z, fun j ↦ ⟨mem_univ _, ha, hp, hq j⟩, ?_, fun i ↦ ?_⟩
    · exact tendsto_atTop_mono (fun _ ↦ (le_max_right _ _).trans (le_max_right _ _)) hqL
    have hm (j : ℕ) : mode (v j) a p (q j) = m := by simp [mode, v]
    have ht := gamma_trace (v := v) (d := fun _ ↦ y i - m)
      ha hp tendsto_const_nhds tendsto_const_nhds hqL tendsto_const_nhds
    simpa only [Face.trace, Bool.false_eq_true, ite_false, logDensity, z, hm,
      ← add_sub_assoc, add_sub_cancel_left] using ht
  · let v (j : ℕ) := m - log (q j / p) / a
    let z (j : ℕ) : Param := (v j, a, q j, p)
    refine ⟨z, fun j ↦ ⟨mem_univ _, ha, hq j, hp⟩, ?_, fun i ↦ ?_⟩
    · exact tendsto_atTop_mono (fun _ ↦ (le_max_left _ _).trans (le_max_right _ _)) hqL
    have hm (j : ℕ) : mode (v j) a (q j) p = m := by simp [mode, v]
    have ht := inverse_gamma_trace (v := v) (d := fun _ ↦ y i - m)
      ha hp tendsto_const_nhds hqL tendsto_const_nhds tendsto_const_nhds
    simpa only [Face.trace, ite_true, logDensity, z, hm, ← add_sub_assoc, add_sub_cancel_left] using ht

/-- Every supported full face trace, including all tied contacts, is
realized by a sequence escaping the finite parameter domain. -/
theorem full_face_reachable {n : ℕ} (y : Fin n → ℝ) (f : Face)
    (hf : f.supported y) :
    ∃ z : ℕ → Param, (∀ j, z j ∈ Domain) ∧ Tendsto (escapeSize ∘ z) atTop atTop ∧
      (∀ i, Tendsto (fun j ↦ exp (logDensity (z j) (y i))) atTop
        (𝓝 (f.trace 1 (y i)))) ∧
      Tendsto (fun j ↦ objective y (z j)) atTop (𝓝 (f.height y)) := by
  suffices h : ∃ z : ℕ → Param, (∀ j, z j ∈ Domain) ∧ Tendsto (escapeSize ∘ z) atTop atTop ∧
      ∀ i, Tendsto (fun j ↦ exp (logDensity (z j) (y i))) atTop (𝓝 (f.trace 1 (y i))) by
    obtain ⟨z, hz, hesc, ht⟩ := h
    exact ⟨z, hz, hesc, ht, height_limit y hf ht⟩
  cases f with
  | normal m C =>
    obtain ⟨a, p, q, v, hpos, ha, ht⟩ := GB4Normal.normal_path y m hf.1
    have hsmall : Tendsto a atTop (𝓝[>] 0) :=
      tendsto_nhdsWithin_iff.mpr ⟨ha, .of_forall fun j ↦ (hpos j).1⟩
    exact ⟨fun j ↦ (v j, a j, p j, q j),
      fun j ↦ ⟨mem_univ _, (hpos j).1, (hpos j).2⟩,
      tendsto_atTop_mono (fun _ ↦ (le_max_right _ _).trans (le_max_left _ _))
        (tendsto_inv_nhdsGT_zero.comp hsmall), ht⟩
  | gamma m a p =>
    exact gamma_path m a p hf.1.1 hf.1.2 false y
  | inverseGamma m a q =>
    exact gamma_path m a q hf.1.1 hf.1.2 true y
  | exponential m u w =>
    obtain ⟨a, p, q, v, hpos, ha, ht⟩ :=
      large_power_full_contact y m hf.1.1 hf.1.2.1 hf.1.2.2
    refine ⟨fun j ↦ (v j, a j, p j, q j),
      fun j ↦ ⟨mem_univ _, (hpos j).1, (hpos j).2⟩,
      tendsto_atTop_mono (fun _ ↦ (le_max_left _ _).trans (le_max_left _ _)) ha, fun i ↦ ?_⟩
    by_cases hi : y i = m
    · simpa only [hi, sub_self, kernel, lt_irrefl, ite_false, ite_true, Face.trace, logDensity]
        using ht i
    · simpa only [Face.trace, ite_eq_right hi, logDensity] using ht i

/-- Constants have arbitrarily high log likelihood. -/
theorem constant_unbounded {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ) (t : ℝ)
    (hy : ∀ i, y i = t) :
    ∀ c, ∃ z ∈ Domain, c < objective y z := by
  intro c
  have hnR : (0 : ℝ) < n := by exact_mod_cast hn
  have h := GB2CModal.constant_sample_unbounded hn t 1 1
  obtain ⟨a, ha, ht⟩ := ((eventually_gt_atTop (0 : ℝ)).and
    (h.eventually (eventually_gt_atTop (c * n)))).exists
  exact ⟨(t, a, 1, 1), ⟨mem_univ _, ha, zero_lt_one, zero_lt_one⟩,
    (lt_div_iff₀ hnR).mpr (by simpa only [objective, logDensity, hy] using ht)⟩

/-- Vanishing mass in both tails of every fixed neighborhood of a log
observation. -/
def Concentrates (z : ℕ → Param) (t : ℝ) : Prop :=
  ∀ ε > 0,
    Tendsto (fun j ↦ ∫ x in Iic (t - ε), exp (logDensity (z j) x)) atTop (𝓝 0) ∧
    Tendsto (fun j ↦ ∫ x in Ioi (t + ε), exp (logDensity (z j) x)) atTop (𝓝 0)

/-- Any diverging likelihood sequence for a constant sample concentrates
at the common log observation. -/
theorem constant_concentration {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ) (t : ℝ)
    (hy : ∀ i, y i = t) (z : ℕ → Param) (hz : ∀ j, z j ∈ Domain)
    (ht : Tendsto (fun j ↦ objective y (z j)) atTop atTop) :
    Concentrates z t := by
  have hnR : (n : ℝ) ≠ 0 := by exact_mod_cast hn.ne'
  have he (j : ℕ) : objective y (z j) = logDensity (z j) t := by
    simp only [objective, hy, Finset.sum_const, Finset.card_univ, Fintype.card_fin,
      nsmul_eq_mul]
    exact mul_div_cancel_left₀ _ hnR
  intro ε hε
  exact GB2CModal.constant_path_concentration hε
    (.of_forall fun j ↦ (hz j).2.1) (.of_forall fun j ↦ (hz j).2.2.1)
    (.of_forall fun j ↦ (hz j).2.2.2) (ht.congr he)

/-- On a nonempty log sample, constants concentrate unboundedly. On
nonconstant samples all positive escapes have one of the four face
types. Every supported full endpoint is reachable simultaneously at
all of its sample ties. -/
theorem all_free_failure {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ) :
    ((∀ i, y i = y ⟨0, hn⟩) →
      (∀ c, ∃ z ∈ Domain, c < objective y z) ∧
      ∀ z : ℕ → Param, (∀ j, z j ∈ Domain) →
        Tendsto (fun j ↦ objective y (z j)) atTop atTop → Concentrates z (y ⟨0, hn⟩)) ∧
    ((∃ i j, y i ≠ y j) → ∀ c (z : ℕ → Param), (∀ j, z j ∈ Domain) →
      (∀ j, c ≤ objective y (z j)) →
      ∃ φ : ℕ → ℕ, StrictMono φ ∧
        ((∃ b ∈ Domain, Tendsto (z ∘ φ) atTop (𝓝 b)) ∨
         ∃ f : Face, f.supported y ∧ ∃ θ, f.contactFactor θ ∧
            ∀ i, 0 < f.trace θ (y i) ∧
              Tendsto (fun j ↦ exp (logDensity (z (φ j)) (y i))) atTop
                (𝓝 (f.trace θ (y i))))) ∧
    ∀ f : Face, f.supported y →
      ∃ z : ℕ → Param, (∀ j, z j ∈ Domain) ∧ Tendsto (escapeSize ∘ z) atTop atTop ∧
        (∀ i, Tendsto (fun j ↦ exp (logDensity (z j) (y i))) atTop
          (𝓝 (f.trace 1 (y i)))) ∧
        Tendsto (fun j ↦ objective y (z j)) atTop (𝓝 (f.height y)) :=
  ⟨fun h ↦ ⟨constant_unbounded hn y _ h, constant_concentration hn y _ h⟩,
    fun hne c z ↦ superlevel_exhaustion hn y hne c z, full_face_reachable y⟩

end
end UnivariateML.GB4Failure
end
