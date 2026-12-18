module

public import Asymptotics.Families.RateupMarkedArgmax

set_option linter.style.header false
public section

/-! Legacy names for the near-maximizer theorems of `Asymptotics.Argmax.Window`. -/

namespace Asymptotics.RateupApproxArgmax

export Argmax (clip clip_continuous clip_max clip_error)

alias compact_approx_argmax_limit := Argmax.compact_argmax
alias marked_compact_approx_argmax_limit := Argmax.marked_compact
alias window_approx_argmax_limit := Argmax.window_argmax
alias marked_window_approx_argmax_limit := Argmax.marked_window_argmax

end Asymptotics.RateupApproxArgmax
end
