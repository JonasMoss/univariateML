module

public import Asymptotics.Families.GenBetaRidgeProfile
public import Asymptotics.Families.GenBetaRidgeLikelihood
import Asymptotics.Families.GenBetaRidgeInformation

set_option linter.style.header false

/-! # Attainment on a compact power window

The local rate and shape chart preserves concavity at each fixed power.
Joint continuity gives attainment on a common compact box. Control of
the quadratic errors then extends this maximum to every feasible point
in the window.

## Deviations

The compact window restricts only power. Uniform approximation on the
box and feasibility of the box are hypotheses.
-/

@[expose] public section
open Real Set
namespace Asymptotics.GenBetaRidge
noncomputable section

def domain (n : ℕ) (a : ℝ) : Set (ℝ × ℝ) :=
  {z | 0 < 1 + z.1 / sqrt n ∧ 0 < 1 + z.2 / sqrt (n * info / a)}

variable {n : ℕ}

theorem local_concave (x : Fin n → ℝ) {a : ℝ} (ha : 0 < a) :
    ConcaveOn ℝ (domain n a) (fun z : ℝ × ℝ ↦ localGain x a z.1 z.2) := by
  let f := fun z : ℝ × ℝ ↦ (1 + z.1 / sqrt n, 1 + z.2 / sqrt (n * info / a))
  have hf (z w : ℝ × ℝ) {b d : ℝ} (hbd : b + d = 1) :
      f (b • z + d • w) = b • f z + d • f w := by
    ext <;> simp only [f, Prod.fst_add, Prod.snd_add, Prod.smul_fst, Prod.smul_snd,
      smul_eq_mul, div_eq_mul_inv] <;> linarith only [hbd]
  have hc := gain_concave x ha
  have hmem (z : ℝ × ℝ) (hz : z ∈ domain n a) :
      f z ∈ Ioi (0 : ℝ) ×ˢ Ioi (0 : ℝ) := hz
  constructor
  · intro z hz w hw b d hb hd hbd
    have h := hc.1 (hmem z hz) (hmem w hw) hb hd hbd
    rw [← hf z w hbd] at h
    exact h
  intro z hz w hw b d hb hd hbd
  have h := hc.2 (hmem z hz) (hmem w hw) hb hd hbd
  rw [← hf z w hbd] at h
  exact h

private theorem kernel_continuousAt {p : ℝ × ℝ × ℝ} (ha : 0 < p.1) (y : ℝ) :
    ContinuousAt (fun u : ℝ × ℝ × ℝ ↦ kernel (u.1 * y)) p := by
  by_cases hy : y = 0
  · simp only [hy, mul_zero]
    exact continuousAt_const
  have he : 1 - exp (-(p.1 * y)) ≠ 0 := by
    intro h
    simpa [ha.ne', hy] using (sub_eq_zero.mp h).symm
  unfold kernel
  have h : ContinuousAt (fun u : ℝ × ℝ × ℝ ↦ 1 - exp (-(u.1 * y))) p := by fun_prop
  exact h.log he

theorem local_continuousAt (x : Fin n → ℝ) {p : ℝ × ℝ × ℝ} (ha : 0 < p.1)
    (hd : p.2 ∈ domain n p.1) :
    ContinuousAt (fun u : ℝ × ℝ × ℝ ↦ localGain x u.1 u.2.1 u.2.2) p := by
  rcases n.eq_zero_or_pos with hn | hn
  · subst n
    simp [localGain, gain, continuousAt_const]
  let l := fun u : ℝ × ℝ × ℝ ↦ 1 + u.2.1 / sqrt n
  let q := fun u : ℝ × ℝ × ℝ ↦ 1 + u.2.2 / sqrt (n * info / u.1)
  have hl : 0 < l p := hd.1
  have hq : 0 < q p := hd.2
  have hi := info_pos
  have cl : ContinuousAt l p := by unfold l; fun_prop
  have cq : ContinuousAt q p := by unfold q; fun_prop (disch := positivity)
  have cp := cl.div continuousAt_fst ha.ne'
  have hp := div_pos hl ha
  have cg {g : ℝ × ℝ × ℝ → ℝ} (hg : ContinuousAt g p) (hg' : 0 < g p) :
      ContinuousAt (fun u ↦ log (Gamma (g u))) p :=
    (((differentiableAt_Gamma (fun m ↦ by linarith [Nat.cast_nonneg (α := ℝ) m])).continuousAt).comp
      hg).log (Gamma_pos_of_pos hg').ne'
  have ct : ContinuousAt (fun u ↦ partition (l u / u.1) (q u)) p :=
    ((cg (cq.add cp) (add_pos hq hp)).sub (cg cq hq)).sub
      (cg (continuousAt_const.add cp) (add_pos zero_lt_one hp))
  change ContinuousAt (fun u ↦ ∑ j, (point u.1 (l u) (q u) (x j) + x j)) p
  refine tendsto_finsetSum _ fun j _ ↦ ?_
  exact ((((cl.log hl.ne').sub (cl.mul continuousAt_const)).add ct).add
    ((cq.sub continuousAt_const).mul (kernel_continuousAt ha (x j)))).add continuousAt_const

theorem local_continuousOn (x : Fin n → ℝ) {K : Set ℝ} {R : ℝ}
    (ha : ∀ a ∈ K, 0 < a) (hd : ∀ a ∈ K, box R ⊆ domain n a) :
    ContinuousOn (fun p : ℝ × ℝ × ℝ ↦ localGain x p.1 p.2.1 p.2.2) (K ×ˢ box R) :=
  fun _ hp ↦ (local_continuousAt x (ha _ hp.1) (hd _ hp.1 hp.2)).continuousWithinAt

theorem profile_exists_max {I : Type*} [TopologicalSpace I] {K : Set I}
    {D : I → Set (ℝ × ℝ)} {F : I → ℝ × ℝ → ℝ}
    {R ε : ℝ} {Z X : I → ℝ} (hk : IsCompact K) (hne : K.Nonempty)
    (hct : ContinuousOn (fun p : I × ℝ × ℝ ↦ F p.1 p.2) (K ×ˢ box R))
    (hc : ∀ a ∈ K, ConcaveOn ℝ (D a) (F a)) (hd : ∀ a ∈ K, box R ⊆ D a)
    (hq : ∀ a ∈ K, ∀ z ∈ box R, |F a z - quad (Z a) (X a) z.1 z.2| ≤ ε)
    (hz : ∀ a ∈ K, |Z a| ≤ R / 2) (hx : ∀ a ∈ K, |X a| ≤ R / 2)
    (hr : 0 < R) (he : 0 ≤ ε) (hs : 16 * ε < R ^ 2) :
    ∃ a ∈ K, ∃ z ∈ box R, ∀ b ∈ K, ∀ u ∈ D b, F b u ≤ F a z := by
  have hb : IsCompact (box R) := isCompact_Icc.prod isCompact_Icc
  have hb' : (box R).Nonempty := ⟨0, mem_box_iff.mpr (by simpa using hr.le)⟩
  obtain ⟨⟨a,z⟩, ha, hm⟩ := (hk.prod hb).exists_isMaxOn (hne.prod hb') hct
  refine ⟨a, ha.1, z, ha.2, ?_⟩
  intro b hbk u hu
  have hopt (v : ℝ × ℝ) (hv : v ∈ box R) : F b v ≤ F a z :=
    hm (show (b,v) ∈ K ×ˢ box R from ⟨hbk,hv⟩)
  rcases le_total (F b (Z b, X b)) (F b u) with h | h
  · have ht := profile_transfer (hc b hbk) (hd b hbk) (hq b hbk) (hz b hbk) (hx b hbk) hr he hs
    exact hopt u (ht.1 u hu h).1
  have hmem : (Z b, X b) ∈ box R := by
    apply mem_box_iff.mpr
    simp only [Prod.norm_def, norm_eq_abs, max_le_iff]
    exact ⟨(hz b hbk).trans (half_le_self hr.le), (hx b hbk).trans (half_le_self hr.le)⟩
  exact h.trans (hopt _ hmem)

theorem local_exists_max (x : Fin n → ℝ) {K : Set ℝ} {R ε Z : ℝ} {X : ℝ → ℝ}
    (hk : IsCompact K) (hne : K.Nonempty) (ha : ∀ a ∈ K, 0 < a)
    (hd : ∀ a ∈ K, box R ⊆ domain n a)
    (hq : ∀ a ∈ K, ∀ z ∈ box R, |localGain x a z.1 z.2 - quad Z (X a) z.1 z.2| ≤ ε)
    (hz : |Z| ≤ R / 2) (hx : ∀ a ∈ K, |X a| ≤ R / 2)
    (hr : 0 < R) (he : 0 ≤ ε) (hs : 16 * ε < R ^ 2) :
    ∃ a ∈ K, ∃ z ∈ box R, ∀ b ∈ K, ∀ u ∈ domain n b,
      localGain x b u.1 u.2 ≤ localGain x a z.1 z.2 :=
  profile_exists_max (F := fun a z ↦ localGain x a z.1 z.2) (Z := fun _ ↦ Z)
    hk hne (local_continuousOn x ha hd) (fun a h ↦ local_concave x (ha a h))
    hd hq (fun _ _ ↦ hz) hx hr he hs

end
end Asymptotics.GenBetaRidge
end
