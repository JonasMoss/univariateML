module

public import UnivariateML.Family.SG3FixedMoments
public import Mathlib.Topology.Sequences

-- Open the body of the public height definition for the local definitional equality.
import all UnivariateML.Family.SG3FixedMoments
import Mathlib.Tactic

@[expose] public section

open Set Filter Topology Real

namespace UnivariateML.J2SGEDFixedMoments

open SG3FixedMoments

private noncomputable def width (v D z : ℝ) : ℝ := sqrt (v + D * z ^ 2)

private theorem gamma_gap {a d : ℝ} (ha : 0 < a) (hd : 0 < d) :
    Gamma (a + d) ^ 2 < Gamma a * Gamma (a + 2 * d) := by
  have h1 := Gamma_pos_of_pos ha
  have h2 := Gamma_pos_of_pos (show 0 < a + d by positivity)
  have h3 := Gamma_pos_of_pos (show 0 < a + 2 * d by positivity)
  obtain ⟨_, hconv⟩ := convexOn_log_Gamma
  have hshift := hconv
    (show a + 1 ∈ Ioi (0 : ℝ) by simpa using add_pos ha one_pos)
    (show a + 2*d + 1 ∈ Ioi (0 : ℝ) by simp; positivity)
    (a := (1/2 : ℝ)) (b := (1/2 : ℝ)) (by norm_num) (by norm_num) (by norm_num)
  simp only [Function.comp_apply, smul_eq_mul] at hshift
  rw [show 1/2 * (a + 1) + 1/2 * (a + 2*d + 1) = a+d+1 by ring,
    Gamma_add_one ha.ne'] at hshift
  obtain ⟨_, hconc⟩ := strictConcaveOn_log_Ioi
  have hlog := hconc
    (show a ∈ Ioi (0 : ℝ) from ha) (show a+2*d ∈ Ioi (0 : ℝ) by simp; positivity)
    (show a ≠ a+2*d by linarith) (a := (1/2 : ℝ)) (b := (1/2 : ℝ))
    (by norm_num) (by norm_num) (by norm_num)
  simp only [smul_eq_mul] at hlog
  rw [show 1/2 * a + 1/2 * (a+2*d) = a+d by ring] at hlog
  rw [Gamma_add_one (show a+d ≠ 0 by positivity),
    Gamma_add_one (show a+2*d ≠ 0 by positivity),
    log_mul (show a+d ≠ 0 by positivity) h2.ne', log_mul ha.ne' h1.ne',
    log_mul (show a+2*d ≠ 0 by positivity) h3.ne'] at hshift
  apply (log_lt_log_iff (by positivity) (mul_pos h1 h3)).mp
  rw [log_pow, log_mul h1.ne' h3.ne']
  push_cast
  linarith

private theorem half_variance_pos {t : ℝ} (ht : 0 < t) :
    (Gamma (2 * t) / Gamma t) ^ 2 < Gamma (3 * t) / Gamma t := by
  have h := gamma_gap ht ht
  rw [show t+t=2*t by ring, show t+2*t=3*t by ring] at h
  have h1 := Gamma_pos_of_pos ht
  rw [div_pow, div_lt_iff₀ (sq_pos_of_pos h1)]
  convert h using 1
  field_simp [h1.ne']

private noncomputable def vOf (p : ℝ) : ℝ := Gamma (3 / p) / Gamma (1 / p)

private noncomputable def dOf (p : ℝ) : ℝ :=
  3 * vOf p - 4 * (TwoPieceSGED.halfMoment p) ^ 2

private theorem moments_pos {p : ℝ} (hp : 0 < p) :
    0 < TwoPieceSGED.halfMoment p ∧ 0 < vOf p ∧ 0 < vOf p + dOf p := by
  have h := half_variance_pos (one_div_pos.mpr hp)
  simp only [mul_one_div] at h
  refine ⟨?_, ?_, ?_⟩
  · unfold TwoPieceSGED.halfMoment
    exact div_pos (Gamma_pos_of_pos (by positivity)) (Gamma_pos_of_pos (by positivity))
  · unfold vOf
    exact div_pos (Gamma_pos_of_pos (by positivity)) (Gamma_pos_of_pos (by positivity))
  · change 0 < vOf p + (3 * vOf p - 4 * (TwoPieceSGED.halfMoment p) ^ 2)
    change (TwoPieceSGED.halfMoment p) ^ 2 < vOf p at h
    linarith

private noncomputable def peak (p σ z : ℝ) : ℝ :=
  width (vOf p) (dOf p) z / (2 * σ * Gamma (1 + 1 / p))

private noncomputable def centeredResidual (σ : ℝ) (x c : ℝ) : ℝ := (x - c) / (2 * σ)

private theorem height_eq {n : ℕ}
    (x : Fin n → ℝ) (p σ : ℝ) (cz : ℝ × ℝ) :
    freeMeanHeight x p σ cz =
  peak p σ cz.2 ^ n *
    ∏ i : Fin n × Bool, SG3HalfTrace.side p
      ((if i.2 then 1 else -1) * centeredResidual σ (x i.1) cz.1 *
        width (vOf p) (dOf p) cz.2)
      ((1 + (if i.2 then 1 else -1) * cz.2) / 2) := rfl

private theorem width_nonneg (p z : ℝ) : 0 ≤ width (vOf p) (dOf p) z := sqrt_nonneg _

private theorem freeMeanHeight_reflect {n : ℕ} (x : Fin n → ℝ) (p σ c z : ℝ) :
    freeMeanHeight (fun i ↦ -x i) p σ (-c, -z) = freeMeanHeight x p σ (c, z) := by
  simp only [height_eq]
  have hW : width (vOf p) (dOf p) (-z) = width (vOf p) (dOf p) z := by simp [width]
  have hP : peak p σ (-z) = peak p σ z := by unfold peak; rw [hW]
  simp only [hP]
  congr 1
  rw [Fintype.prod_prod_type, Fintype.prod_prod_type]
  apply Finset.prod_congr rfl
  intro i _
  rw [Fintype.prod_bool, Fintype.prod_bool]
  simp only [Bool.false_eq_true, reduceIte, one_mul, neg_one_mul, neg_neg, hW]
  have hres : centeredResidual σ (-x i) (-c) = -centeredResidual σ (x i) c := by
    unfold centeredResidual
    ring
  rw [hres, neg_neg, mul_comm]

private theorem freeMean_right_strict {n : ℕ} (x : Fin n → ℝ) {p σ : ℝ}
    (hp : 0 < p) (hσ : 0 < σ) (l : Fin n) (hl : ∀ i, x l ≤ x i)
    (c : ℝ) (hne : c ≠ x l) : freeMeanHeight x p σ (c, 1) < freeMeanHeight x p σ (x l, 1) := by
  have hW : 0 < width (vOf p) (dOf p) 1 := by
    simpa [width] using sqrt_pos.mpr (moments_pos hp).2.2
  have hpeak : 0 < peak p σ 1 := div_pos hW (mul_pos (by positivity)
    (Gamma_pos_of_pos (by positivity)))
  have hfactor (q : ℝ) (hq : q ≤ x l) (i : Fin n × Bool) :
      0 < SG3HalfTrace.side p
        ((if i.2 then 1 else -1) * centeredResidual σ (x i.1) q *
          width (vOf p) (dOf p) 1)
        ((1 + (if i.2 then 1 else -1) * 1) / 2) := by
    rcases i with ⟨i,b⟩
    cases b
    · have hr : 0 ≤ centeredResidual σ (x i) q :=
        div_nonneg (sub_nonneg.mpr (hq.trans (hl i))) (by positivity)
      simp only [Bool.false_eq_true, reduceIte, neg_one_mul, add_neg_cancel, zero_div]
      rw [SG3HalfTrace.side_eq_one hp (mul_nonpos_of_nonpos_of_nonneg (neg_nonpos.mpr hr) hW.le)]
      exact one_pos
    · simp [SG3HalfTrace.side, exp_pos]
  by_cases hc : c ≤ x l
  · rw [height_eq x p σ (c,1), height_eq x p σ (x l,1)]
    apply mul_lt_mul_of_pos_left _ (pow_pos hpeak _)
    apply Finset.prod_lt_prod₀ (fun i _ ↦ hfactor c hc i)
    · rintro ⟨i, b⟩ _
      cases b
      · simp only [Bool.false_eq_true, reduceIte, neg_one_mul, mul_one, add_neg_cancel, zero_div]
        have hnonneg (q : ℝ) (hq : q ≤ x i) :
            0 ≤ centeredResidual σ (x i) q := div_nonneg (sub_nonneg.mpr hq) (by positivity)
        rw [SG3HalfTrace.side_eq_one hp
              (mul_nonpos_of_nonpos_of_nonneg (neg_nonpos.mpr (hnonneg _ (hc.trans (hl i))))
                (width_nonneg p 1)),
            SG3HalfTrace.side_eq_one hp
              (mul_nonpos_of_nonpos_of_nonneg (neg_nonpos.mpr (hnonneg _ (hl i)))
                (width_nonneg p 1))]
      · simp only [ite_true, one_mul]
        apply SG3HalfTrace.side_antitone hp
        apply mul_le_mul_of_nonneg_right _ (width_nonneg p 1)
        exact div_le_div_of_nonneg_right (sub_le_sub_left hc _) (by positivity)
    · refine ⟨(l,true), Finset.mem_univ _, ?_⟩
      simp only [ite_true, one_mul]
      have hr : 0 < centeredResidual σ (x l) c :=
        div_pos (sub_pos.mpr (lt_of_le_of_ne hc hne)) (by positivity)
      rw [SG3HalfTrace.side_eq_one hp (show centeredResidual σ (x l) (x l) *
        width (vOf p) (dOf p) 1 ≤ 0 by simp [centeredResidual])]
      rw [show (1 + 1) / 2 = (1 : ℝ) by norm_num, SG3HalfTrace.side,
        ite_eq_left zero_lt_one, div_one, exp_lt_one_iff, neg_lt_zero]
      exact rpow_pos_of_pos (lt_of_lt_of_le (mul_pos hr hW) (le_max_left _ _)) _
  · have hz : freeMeanHeight x p σ (c, 1) = 0 := by
      simp only [height_eq]
      apply mul_eq_zero_of_right
      apply Finset.prod_eq_zero (Finset.mem_univ (l, false))
      simp only [Bool.false_eq_true, reduceIte, neg_one_mul, mul_one, add_neg_cancel, zero_div]
      have hW : 0 < width (vOf p) (dOf p) 1 := by
        simpa [width] using sqrt_pos.mpr (moments_pos hp).2.2
      have hh : centeredResidual σ (x l) c < 0 :=
        div_neg_of_neg_of_pos (sub_neg.mpr (lt_of_not_ge hc)) (by positivity)
      simp [SG3HalfTrace.side, mul_neg_of_neg_of_pos hh hW]
    rw [hz]
    rw [height_eq]
    exact mul_pos (pow_pos hpeak _) (Finset.prod_pos (fun i _ ↦ hfactor (x l) le_rfl i))

private theorem freeMean_right_trace {n : ℕ} (x : Fin n → ℝ) {p σ : ℝ}
    (hp : 0 < p) (hσ : 0 < σ) {c : ℝ} (hc : ∀ i, c ≤ x i) :
    Tendsto (fun z ↦ freeMeanHeight x p σ (c, z))
      (𝓝[<] (1 : ℝ)) (𝓝 (freeMeanHeight x p σ (c, 1))) := by
  simp only [height_eq]
  have hpcont : Continuous (peak p σ) := by unfold peak width; fun_prop
  apply ((hpcont.continuousAt.tendsto.mono_left nhdsWithin_le_nhds).pow n).mul
  apply tendsto_finsetProd Finset.univ
  rintro ⟨i, b⟩ _
  have hnonneg : 0 ≤ centeredResidual σ (x i) c :=
    div_nonneg (sub_nonneg.mpr (hc i)) (by positivity)
  cases b
  · simp only [Bool.false_eq_true, reduceIte, neg_one_mul]
    have he (z : ℝ) := SG3HalfTrace.side_eq_one (w := (1 + -z) / 2) hp
      (mul_nonpos_of_nonpos_of_nonneg (neg_nonpos.mpr hnonneg) (width_nonneg p z))
    simp_rw [he]
    exact tendsto_const_nhds
  · simp only [ite_true, one_mul]
    let g : ℝ → ℝ := fun z ↦ exp (-((max (centeredResidual σ (x i) c *
      width (vOf p) (dOf p) z) 0 / ((1 + z) / 2)) ^ p))
    have hg : ContinuousAt g 1 := by
      unfold g width
      apply continuous_exp.continuousAt.comp
      apply ContinuousAt.neg
      apply ContinuousAt.rpow_const _ (Or.inr hp.le)
      apply ContinuousAt.div (by fun_prop) (by fun_prop)
      norm_num
    rw [SG3HalfTrace.side, ite_eq_left (by norm_num : (0 : ℝ) < (1 + 1) / 2)]
    apply (hg.tendsto.mono_left nhdsWithin_le_nhds).congr'
    filter_upwards [mem_nhdsWithin_of_mem_nhds (Ioi_mem_nhds (show (-1 : ℝ) < 1 by norm_num))]
      with z hz
    have hz' : 0 < (1 + z) / 2 := by have h : -1 < z := hz; linarith
    simp [g, SG3HalfTrace.side, hz']

private theorem freeMean_left_trace {n : ℕ} (x : Fin n → ℝ) {p σ : ℝ}
    (hp : 0 < p) (hσ : 0 < σ) {c : ℝ} (hc : ∀ i, x i ≤ c) :
    Tendsto (fun z ↦ freeMeanHeight x p σ (c, z))
      (𝓝[>] (-1 : ℝ)) (𝓝 (freeMeanHeight x p σ (c, -1))) := by
  have h := (freeMean_right_trace (fun i ↦ -x i) hp hσ (fun i ↦ neg_le_neg (hc i))).comp
    (tendsto_neg_nhdsGT_neg (a := (1 : ℝ)))
  rw [show freeMeanHeight (fun i ↦ -x i) p σ (-c, 1) = freeMeanHeight x p σ (c, -1) by
    simpa only [neg_neg] using freeMeanHeight_reflect x p σ c (-1)] at h
  exact h.congr fun z ↦ freeMeanHeight_reflect x p σ c z

private theorem interleave {α : Type*} {f : α → ℝ} {D : Set α}
    [TopologicalSpace α] {a b : α} {M : ℝ} {u v : ℕ → α}
    (hu : ∀ᶠ j in atTop, u j ∈ D) (hv : ∀ᶠ j in atTop, v j ∈ D)
    (ha : Tendsto u atTop (𝓝 a)) (hb : Tendsto v atTop (𝓝 b))
    (hfu : Tendsto (f ∘ u) atTop (𝓝 M)) (hfv : Tendsto (f ∘ v) atTop (𝓝 M)) :
    ∃ y : ℕ → α, (∀ᶠ j in atTop, y j ∈ D) ∧ Tendsto (f ∘ y) atTop (𝓝 M) ∧
      Tendsto (fun j ↦ y (2*j)) atTop (𝓝 a) ∧
      Tendsto (fun j ↦ y (2*j+1)) atTop (𝓝 b) := by
  let y (j : ℕ) := if j % 2 = 0 then u (j / 2) else v (j / 2)
  have hdiv : Tendsto (fun j : ℕ ↦ j / 2) atTop atTop := by
    apply tendsto_atTop.mpr
    intro B
    filter_upwards [eventually_ge_atTop (2 * B)] with j hj
    omega
  refine ⟨y, ?_, ?_, ?_, ?_⟩
  · filter_upwards [hdiv.eventually hu, hdiv.eventually hv] with j hj hj'
    simpa only [y] using (show (if j % 2 = 0 then u (j/2) else v (j/2)) ∈ D by
      split_ifs <;> assumption)
  · apply tendsto_def.mpr
    intro s hs
    have hu' : ∀ᶠ j in atTop, f (u j) ∈ s := hfu.eventually hs
    have hv' : ∀ᶠ j in atTop, f (v j) ∈ s := hfv.eventually hs
    filter_upwards [hdiv.eventually hu', hdiv.eventually hv'] with j hj hj'
    change f (y j) ∈ s
    dsimp [y]
    split_ifs <;> assumption
  · apply ha.congr
    intro j
    simp [y, show 2*j % 2 = 0 by omega, show 2*j / 2 = j by omega]
  · apply hb.congr
    intro j
    simp [y, show (2*j+1) % 2 = 1 by omega, show (2*j+1) / 2 = j by omega]

/-- Atlas: sged, nu+sd held, failure. Both optimized half traces are realized
at the sample extremes without a contact loss. Constants fail attainment and
both faces win. Under nonattainment, every maximizing sequence has a convergent
subsequence, and every convergent such subsequence has a winning face as its limit. -/
theorem freeMean_failure_joined {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) {p σ : ℝ}
    (hp : 0 < p) (hσ : 0 < σ) :
    ∃ l h : Fin n, (∀ i, x i ∈ Icc (x l) (x h)) ∧
      let D : Set (ℝ × ℝ) := univ ×ˢ Ioo (-1 : ℝ) 1
      let F := freeMeanHeight x p σ
      let L := F (x h, -1)
      let R := F (x l, 1)
      let M := max L R
      (Tendsto (fun z ↦ F (x h, z)) (𝓝[>] (-1 : ℝ)) (𝓝 L) ∧
       Tendsto (fun z ↦ F (x l, z)) (𝓝[<] (1 : ℝ)) (𝓝 R)) ∧
      ((∀ i, x i = x l) → L = R ∧ ¬ ∃ y ∈ D, IsMaxOn F D y) ∧
      (L = R → ∃ y : ℕ → ℝ × ℝ, (∀ᶠ j in atTop, y j ∈ D) ∧
        Tendsto (F ∘ y) atTop (𝓝 M) ∧
        Tendsto (fun j ↦ y (2*j)) atTop (𝓝 (x h,-1)) ∧
        Tendsto (fun j ↦ y (2*j+1)) atTop (𝓝 (x l,1))) ∧
      ((¬ ∃ y ∈ D, IsMaxOn F D y) →
        sSup (F '' D) = M ∧
        (∀ y : ℕ → ℝ × ℝ, (∀ᶠ j in atTop, y j ∈ D) →
          Tendsto (F ∘ y) atTop (𝓝 M) →
          ∃ b : ℝ × ℝ, ∃ φ : ℕ → ℕ, StrictMono φ ∧ Tendsto (y ∘ φ) atTop (𝓝 b)) ∧
        ∀ (y : ℕ → ℝ × ℝ) (b : ℝ × ℝ), (∀ᶠ j in atTop, y j ∈ D) →
          Tendsto (F ∘ y) atTop (𝓝 M) → Tendsto y atTop (𝓝 b) →
          (b = (x h, -1) ∧ F b = M ∧ L = M) ∨
          (b = (x l, 1) ∧ F b = M ∧ R = M)) := by
  obtain ⟨l, h, hx, hescape⟩ := freeMean_unattained_escape hn x hp hσ
  refine ⟨l,h,hx,?_⟩
  intro D F L R M
  have hleft := freeMean_left_trace x hp hσ (fun j ↦ (hx j).2)
  have hright := freeMean_right_trace x hp hσ (fun j ↦ (hx j).1)
  refine ⟨⟨hleft,hright⟩, ?_, ?_, ?_⟩
  · intro hc
    have he : x = fun _ ↦ x l := funext hc
    have hconst := freeMean_constants (p := p) (σ := σ) hn (x l) hp hσ
    have hLR : L = R := by simpa only [L,R,F,hc h, ← he] using hconst.1
    refine ⟨hLR, ?_⟩
    rintro ⟨y, hy, hm⟩
    have hstrict : F y < R := by simpa only [F,R, ← he] using hconst.2 y.1 y.2 hy.2
    have hlimit := freeMean_right_trace x hp hσ (fun j ↦ (hx j).1)
    apply hstrict.not_ge
    apply le_of_tendsto hlimit
    filter_upwards [Ioo_mem_nhdsLT (show (-1 : ℝ) < 1 by norm_num)] with z hz
    exact hm (show (x l,z) ∈ D from ⟨mem_univ _,hz⟩)
  · intro htie
    have hLM : L = M := (max_eq_left htie.ge).symm
    have hRM : R = M := (max_eq_right htie.le).symm
    obtain ⟨u, hu⟩ := Filter.exists_seq_tendsto (𝓝[>] (-1 : ℝ))
    obtain ⟨v, hv⟩ := Filter.exists_seq_tendsto (𝓝[<] (1 : ℝ))
    have huD : ∀ᶠ j in atTop, (x h,u j) ∈ D :=
      (hu.eventually (Ioo_mem_nhdsGT (show (-1 : ℝ) < 1 by norm_num))).mono
        (fun _ h ↦ ⟨mem_univ _, h⟩)
    have hvD : ∀ᶠ j in atTop, (x l,v j) ∈ D :=
      (hv.eventually (Ioo_mem_nhdsLT (show (-1 : ℝ) < 1 by norm_num))).mono
        (fun _ h ↦ ⟨mem_univ _, h⟩)
    exact interleave huD hvD
      (tendsto_const_nhds.prodMk_nhds (hu.mono_right nhdsWithin_le_nhds))
      (tendsto_const_nhds.prodMk_nhds (hv.mono_right nhdsWithin_le_nhds))
      (hLM ▸ hleft.comp hu) (hRM ▸ hright.comp hv)
  · intro hno
    obtain ⟨hs, hclass⟩ := hescape hno
    refine ⟨hs, ?_, ?_⟩
    · intro y hy hval
      have hheight : 0 < F (0,0) := by
        unfold F
        rw [height_eq]
        have hW : 0 < width (vOf p) (dOf p) 0 := by
          simpa [width] using sqrt_pos.mpr (moments_pos hp).2.1
        have hpeak : 0 < peak p σ 0 := div_pos hW (mul_pos (by positivity)
          (Gamma_pos_of_pos (by positivity)))
        exact mul_pos (pow_pos hpeak _) (Finset.prod_pos fun _ _ ↦ by
          simp [SG3HalfTrace.side, exp_pos])
      have hbdd : BddAbove (F '' D) := by
        obtain ⟨l', h', _, hc⟩ := freeMean_attained_iff hn x hp hσ
        refine ⟨max (F (x h',-1)) (F (x l',1)), ?_⟩
        rintro _ ⟨a, ha, rfl⟩
        by_contra! hv
        exact hno (hc.mpr ⟨a, ha, (le_max_right _ _).trans hv.le,
          (le_max_left _ _).trans hv.le⟩)
      have hle : F (0,0) ≤ sSup (F '' D) := le_csSup hbdd
        (mem_image_of_mem F (show (0,0) ∈ D from ⟨mem_univ _, by norm_num⟩))
      change sSup (F '' D) = M at hs
      have hM : 0 < M := hheight.trans_le (hle.trans_eq hs)
      obtain ⟨C, hC, hbound⟩ := freeMean_join_localized hn x hp hσ (half_pos hM)
      have hK : ∀ᶠ j in atTop, y j ∈ Icc (-C) C ×ˢ Icc (-1 : ℝ) 1 := by
        filter_upwards [hy, hval.eventually (lt_mem_nhds (half_lt_self hM))] with j hj hv
        have hz := Ioo_subset_Icc_self hj.2
        exact ⟨abs_le.mp (hbound _ _ hz hv.le), hz⟩
      obtain ⟨b, _, φ, hφ, hb⟩ := (isCompact_Icc.prod isCompact_Icc).tendsto_subseq' hK.frequently
      exact ⟨b, φ, hφ, hb⟩
    · intro y b hy hv hb
      rcases hclass y b hy hb hv with ⟨hbz, hval, hwin⟩ | ⟨hbz, hval, hwin⟩
      · left
        refine ⟨Prod.ext ?_ hbz, hval, hwin⟩
        by_contra hne
        have href := freeMeanHeight_reflect x p σ b.1 (-1)
        have href' := freeMeanHeight_reflect x p σ (x h) (-1)
        have hlt := freeMean_right_strict (fun j ↦ - x j) hp hσ h
          (fun j ↦ neg_le_neg (hx j).2) (- b.1) (fun he ↦ hne (neg_injective he))
        rw [neg_neg] at href href'
        rw [href, href'] at hlt
        change F (b.1,-1) < L at hlt
        rw [show (b.1,(-1 : ℝ)) = b from Prod.ext rfl hbz.symm] at hlt
        exact hlt.not_ge (hwin.trans hval.symm).le
      · right
        refine ⟨Prod.ext ?_ hbz, hval, hwin⟩
        by_contra hne
        have hlt : F (b.1,1) < R :=
          freeMean_right_strict x hp hσ l (fun j ↦ (hx j).1) _ hne
        rw [show (b.1,(1 : ℝ)) = b from Prod.ext rfl hbz.symm] at hlt
        exact hlt.not_ge (hwin.trans hval.symm).le

end UnivariateML.J2SGEDFixedMoments

end
