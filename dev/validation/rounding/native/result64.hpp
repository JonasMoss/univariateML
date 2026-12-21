#pragma once
#include <cstddef>
#include <array>
#include <optional>

namespace certified64 {
enum class Status { Certified, Unresolved, Invalid, Unbounded, Multiple, Unattained, OutOfRange };

template<std::size_t N>
struct Result {
  Status status = Status::Unresolved;
  std::optional<std::array<double,N>> coefficients = std::nullopt;
  bool in_domain = status == Status::Certified;
};

}  // namespace certified64
