module

public import UnivariateML.Family.LomaxScale

set_option linter.style.header false

/-! # Smoothness of the Lomax peak equations across the limiting parameter -/

public section

namespace UnivariateML.LomaxScale

open Real Lomax LomaxTwoPoint

variable {E : Type} [NormedAddCommGroup E] [NormedSpace ℝ E] {z : E} {n : ℕ}
    {p : E → Params} {x : E → Fin n → ℝ} {h b r : E → ℝ}

private theorem avg_smooth (hx : ∀ i, ContDiffAt ℝ 1 (fun y ↦ x y i) z) :
    ContDiffAt ℝ 1 (fun y ↦ avg (x y)) z := by
  unfold avg
  apply ContDiffAt.div_const
  exact ContDiffAt.sum fun i _ ↦ hx i

private theorem avg_pos (hn : 0 < n) {v : Fin n → ℝ} (hv : ∀ i, 0 < v i) :
    0 < avg v := by
  let : Nonempty (Fin n) := ⟨⟨0, hn⟩⟩
  exact div_pos (Finset.sum_pos (fun i _ ↦ hv i) Finset.univ_nonempty) (by exact_mod_cast hn)

private theorem c_smooth (hp : ContDiffAt ℝ 1 p z) (hh : ContDiffAt ℝ 1 h z) :
    ContDiffAt ℝ 1 (fun y ↦ c (p y) (h y)) z :=
  (contDiffAt_const.add hp.snd.snd).add (hp.snd.fst.mul hh)

private theorem glue_smooth {g : E → ℝ} (hg : ContDiffAt ℝ 1 g z) :
    ContDiffAt ℝ 1 (fun y ↦ expNegInvGlue (g y)) z :=
  (expNegInvGlue.contDiff (n := 1)).contDiffAt.comp z hg

/-- The new observation extends smoothly by zero. -/
theorem tiny_smooth (hp : ContDiffAt ℝ 1 p z) (hh : ContDiffAt ℝ 1 h z) (hp0 : p z = 0) :
    ContDiffAt ℝ 1 (fun y ↦ tiny (p y) (h y)) z :=
  glue_smooth ((hp.fst.mul hp.snd.fst).div (c_smooth hp hh) (by simp [hp0, c]))

private theorem mean_smooth (hp : ContDiffAt ℝ 1 p z) (hx : ContDiffAt ℝ 1 x z)
    (hh : ContDiffAt ℝ 1 h z) (hp0 : p z = 0) :
    ContDiffAt ℝ 1 (fun y ↦ mean (p y) (x y) (h y)) z :=
  ((contDiffAt_const.sub hp.fst).mul (avg_smooth (contDiffAt_pi.mp hx))).add
    (hp.fst.mul (tiny_smooth hp hh hp0))

/-- Smooth dependence of the gap and score at the newly introduced rate. -/
theorem fresh_smooth (hn : 0 < n) (hp : ContDiffAt ℝ 1 p z)
    (hx : ContDiffAt ℝ 1 x z) (hh : ContDiffAt ℝ 1 h z) (hb : ContDiffAt ℝ 1 b z)
    (hp0 : p z = 0) (hx0 : ∀ i, 0 < x z i) (hb0 : 0 < b z) :
    ContDiffAt ℝ 1 (fun y ↦ fresh (p y) (x y) (h y) (b y)) z := by
  have hc := c_smooth hp hh
  have hc0 : c (p z) (h z) ≠ 0 := by simp [hp0, c]
  have hw : ContDiffAt ℝ 1 (fun y ↦ w (p y) (h y) (b y)) z :=
    (((tiny_smooth hp hh hp0).mul hp.snd.fst).mul hb).div hc hc0
  have hw0 (i : Fin n) : x z i + w (p z) (h z) (b z) ≠ 0 := by
    simpa [w, hp0] using (hx0 i).ne'
  have hg : ContDiffAt ℝ 1 (fun y ↦ G (p y) (x y) (h y) (b y)) z := by
    apply ContDiffAt.add
    · apply (contDiffAt_const.sub hp.fst).mul
      apply avg_smooth
      exact fun i ↦ ((contDiffAt_pi.mp hx i).add hw).log (hw0 i)
    · exact hp.fst.mul ((contDiffAt_const.add ((hp.snd.fst.mul hb).div hc hc0)).log
        (by simp [hp0]))
  have hd : ContDiffAt ℝ 1 (fun y ↦ D (p y) (x y) (h y) (b y)) z :=
    ((contDiffAt_const.sub hp.fst).mul hc).add (hp.fst.mul (hp.snd.snd.add
      (hp.snd.fst.mul (((hc.log hc0).sub (hb.log hb0.ne')).add hg))))
  have hy : ContDiffAt ℝ 1 (fun y ↦ Y (p y) (x y) (h y) (b y)) z := by
    have hgl := glue_smooth ((hp.fst.mul hp.snd.fst).div (hc.sub hp.fst) (by simp [hp0, c]))
    apply ContDiffAt.add
    · apply ((((contDiffAt_const.sub hp.fst).mul hgl).mul hb).div hc hc0).mul
      apply avg_smooth
      exact fun i ↦ ((contDiffAt_pi.mp hx i).add hw).inv (hw0 i)
    · exact hb.div ((hp.snd.fst.mul hb).add hc) (by simp [hp0, c])
  have hm0 : mean (p z) (x z) (h z) ≠ 0 := by
    simpa [mean, hp0] using (avg_pos hn hx0).ne'
  exact (((hh.add ((mean_smooth hp hx hh hp0).log hm0)).sub hg).sub
    (hd.log (by simp [D, hp0, c]))).prodMk
    (((hd.add (hp.fst.mul hp.snd.fst)).mul hy).sub contDiffAt_const)

/-- Smooth dependence of the gap and score at an original positive rate. -/
theorem old_smooth (hn : 0 < n) (hp : ContDiffAt ℝ 1 p z)
    (hx : ContDiffAt ℝ 1 x z) (hh : ContDiffAt ℝ 1 h z) (hr : ContDiffAt ℝ 1 r z)
    (hp0 : p z = 0) (hx0 : ∀ i, 0 < x z i) (hr0 : 0 < r z) :
    ContDiffAt ℝ 1 (fun y ↦ old (p y) (x y) (h y) (r y)) z := by
  have hfac (i : Fin n) : ContDiffAt ℝ 1 (fun y ↦ 1 + r y * x y i) z :=
    contDiffAt_const.add (hr.mul (contDiffAt_pi.mp hx i))
  have hpos (i : Fin n) : 1 < 1 + r z * x z i :=
    lt_add_of_pos_right _ (mul_pos hr0 (hx0 i))
  have hne (i : Fin n) := (zero_lt_one.trans (hpos i)).ne'
  have ha : ContDiffAt ℝ 1 (fun y ↦ Ar (x y) (r y)) z := by
    apply avg_smooth
    exact fun i ↦ (hfac i).log (hne i)
  have hu : ContDiffAt ℝ 1 (fun y ↦ U (x y) (r y)) z := by
    apply avg_smooth
    exact fun i ↦ (hfac i).inv (hne i)
  have ht : ContDiffAt ℝ 1 (fun y ↦ 1 + r y * tiny (p y) (h y)) z :=
    contDiffAt_const.add (hr.mul (tiny_smooth hp hh hp0))
  have ht0 : 1 + r z * tiny (p z) (h z) ≠ 0 := by simp [tiny, hp0]
  have hweight : ContDiffAt ℝ 1 (fun y ↦ 1 - (p y).1) z := contDiffAt_const.sub hp.fst
  have hA := (hweight.mul ha).add (hp.fst.mul (ht.log ht0))
  have hB := (hweight.mul hu).add (hp.fst.mul (ht.inv ht0))
  have ha0 : Ar (x z) (r z) ≠ 0 := (avg_pos hn (fun i ↦ log_pos (hpos i))).ne'
  have hm0 : mean (p z) (x z) (h z) ≠ 0 := by
    simpa [mean, hp0] using (avg_pos hn hx0).ne'
  exact ((((hr.mul (mean_smooth hp hx hh hp0)).log (mul_ne_zero hr0.ne' hm0)).sub
    (hA.log (by simpa [hp0] using ha0))).sub hA).prodMk
    (((hA.add contDiffAt_const).mul hB).sub contDiffAt_const)

end UnivariateML.LomaxScale
