////////////////////////////////////////////////////////////////////////
//
// Copyright (C) 1998-2026 The Octave Project Developers
//
// See the file COPYRIGHT.md in the top-level directory of this
// distribution or <https://octave.org/copyright/>.
//
// This file is part of Octave.
//
// Octave is free software: you can redistribute it and/or modify it
// under the terms of the GNU General Public License as published by
// the Free Software Foundation, either version 3 of the License, or
// (at your option) any later version.
//
// Octave is distributed in the hope that it will be useful, but
// WITHOUT ANY WARRANTY; without even the implied warranty of
// MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
// GNU General Public License for more details.
//
// You should have received a copy of the GNU General Public License
// along with Octave; see the file COPYING.  If not, see
// <https://www.gnu.org/licenses/>.
//
////////////////////////////////////////////////////////////////////////

#if ! defined (octave_ov_base_mat_h)
#define octave_ov_base_mat_h 1

#include "octave-config.h"

#include <cstdint>
#include <cstdlib>
#include <cstring>

#include <algorithm>
#include <bit>
#include <complex>
#include <concepts>
#include <iosfwd>
#include <string>
#include <type_traits>

#include "mx-base.h"
#include "str-vec.h"
#include "MatrixType.h"

#include "error.h"
#include "ovl.h"
#include "ov-base.h"
#include "ov-typeinfo.h"

OCTAVE_BEGIN_NAMESPACE(octave)
OCTAVE_BEGIN_NAMESPACE(detail)

// Element-wise array equality.  NaN handling is only emitted for
// floating-point element types.  Complex arrays are compared as arrays of
// their real and imaginary parts.

template <typename T>
inline constexpr bool OV_ISEQUAL_CAN_MEMCMP_V
  = (std::is_trivially_copyable_v<T>
     && std::has_unique_object_representations_v<T>
     && ! std::floating_point<T>);

template <typename T>
inline std::size_t
ov_isequal_byte_count (std::size_t n)
{
  return n * sizeof (T);
}

template <std::floating_point T> struct ov_isequal_float_bits;

// IEEE-754 NaN encoding:
//   exponent field is all 1 bits, and
//   significand/fraction field is nonzero.
//
// The sign bit is intentionally ignored.  These masks let the NaN scanner
// classify float/double values with integer operations after std::bit_cast,
// avoiding floating-point comparisons in this hot path.
template <>
struct ov_isequal_float_bits<float>
{
  using uint_type = std::uint32_t;

  // binary32 layout: 1 sign bit, 8 exponent bits, 23 significand bits.
  // 0x7f800000 selects the exponent bits; 0x007fffff selects the
  // significand bits.
  static constexpr uint_type EXPONENT_MASK = 0x7f800000U;
  static constexpr uint_type SIGNIFICAND_MASK = 0x007fffffU;
};

template <>
struct ov_isequal_float_bits<double>
{
  using uint_type = std::uint64_t;

  // binary64 layout: 1 sign bit, 11 exponent bits, 52 significand bits.
  // 0x7ff0000000000000 selects the exponent bits; 0x000fffffffffffff
  // selects the significand bits.
  static constexpr uint_type EXPONENT_MASK = 0x7ff0000000000000ULL;
  static constexpr uint_type SIGNIFICAND_MASK = 0x000fffffffffffffULL;
};

template <std::floating_point T>
inline bool
ov_isequal_is_nan (T x)
{
  using traits = ov_isequal_float_bits<T>;
  using uint_type = typename traits::uint_type;

  // std::bit_cast is C++20's alias-safe way to inspect the raw IEEE-754
  // representation without changing the floating-point value.
  uint_type bits = std::bit_cast<uint_type> (x);
  return ((bits & traits::EXPONENT_MASK) == traits::EXPONENT_MASK
          && (bits & traits::SIGNIFICAND_MASK) != 0);
}

//! Test whether a contiguous array contains a NaN value.
//!
//! @param p Pointer to the first element.
//! @param n Number of elements.
//! @return True if at least one element is NaN.

template <std::floating_point T>
inline bool
ov_isequal_array_has_nan (const T *p, std::size_t n)
{
  for (std::size_t i = 0; i < n; i++)
    if (ov_isequal_is_nan (p[i])) [[unlikely]]
      return true;

  return false;
}

//! Compare two contiguous arrays with optional equal-NaN semantics.
//!
//! The implementation selects pointer identity, byte comparison, or an
//! element loop according to the element type and requested NaN semantics.
//!
//! @param p1 Pointer to the first array.
//! @param p2 Pointer to the second array.
//! @param n Number of elements in each array.
//! @param nan_equal Whether corresponding NaN values compare equal.
//! @return True if the arrays are equal.

template <typename T>
inline bool
ov_isequal_array (const T *p1, const T *p2, std::size_t n, bool nan_equal)
{
  if constexpr (std::floating_point<T>)
    {
      // Shared storage implies equality for isequaln.  For isequal, also
      // check that the shared array contains no NaNs.
      if (p1 == p2)
        return nan_equal || ! ov_isequal_array_has_nan (p1, n);

      if (nan_equal)
        {
          if (std::memcmp (p1, p2, ov_isequal_byte_count<T> (n)) == 0)
            return true;

          // Accept positions where both values are NaN.
          auto eq_or_both_nan = [] (const T& a, const T& b)
            {
              return (a == b) || (ov_isequal_is_nan (a)
                                  && ov_isequal_is_nan (b));
            };
          return std::equal (p1, p1 + n, p2, eq_or_both_nan);
        }
    }
  else if (p1 == p2)
    return true;

  if constexpr (OV_ISEQUAL_CAN_MEMCMP_V<T>)
    return std::memcmp (p1, p2, ov_isequal_byte_count<T> (n)) == 0;

  // Ordinary element-wise equality stops at the first mismatch, including
  // NaNs when nan_equal is false.
  for (std::size_t i = 0; i < n; i++)
    if (p1[i] != p2[i]) [[unlikely]]
      return false;
  return true;
}

//! Compare two contiguous complex arrays with optional equal-NaN semantics.
//!
//! The real and imaginary parts are compared separately, as in Matlab, so
//! that a NaN in one part does not hide a difference in the other.

template <typename T>
inline bool
ov_isequal_array (const std::complex<T> *p1, const std::complex<T> *p2,
                  std::size_t n, bool nan_equal)
{
  // The C++ standard guarantees array-oriented access to std::complex<T>
  // through T*.  The number of parts may not fit in octave_idx_type, so the
  // count is a std::size_t.
  const T *r1 = reinterpret_cast<const T *> (p1);
  const T *r2 = reinterpret_cast<const T *> (p2);

  return ov_isequal_array (r1, r2, 2 * n, nan_equal);
}

OCTAVE_END_NAMESPACE(detail)
OCTAVE_END_NAMESPACE(octave)

// Real matrix values.

template <typename MT>
class OCTINTERP_TEMPLATE_API octave_base_matrix : public octave_base_value
{
public:

  typedef MT object_type;

  OCTINTERP_OVERRIDABLE_FUNC_API
  octave_base_matrix ()
    : octave_base_value (), m_matrix (), m_typ (), m_idx_cache () { }

  OCTINTERP_OVERRIDABLE_FUNC_API
  octave_base_matrix (const MT& m, const MatrixType& t = MatrixType ())
    : octave_base_value (), m_matrix (m),
      m_typ (t.is_known () ? new MatrixType (t) : nullptr), m_idx_cache ()
  {
    if (m_matrix.ndims () == 0)
      m_matrix.resize (dim_vector (0, 0));
  }

  OCTINTERP_OVERRIDABLE_FUNC_API
  octave_base_matrix (const octave_base_matrix& m)
    : octave_base_value (), m_matrix (m.m_matrix),
      m_typ (m.m_typ ? new MatrixType (*m.m_typ) : nullptr),
      m_idx_cache (m.m_idx_cache ? new octave::idx_vector (*m.m_idx_cache)
                   : nullptr)
  { }

  OCTINTERP_OVERRIDABLE_FUNC_API
  ~octave_base_matrix () { clear_cached_info (); }

  OCTINTERP_OVERRIDABLE_FUNC_API
  std::size_t byte_size () const { return m_matrix.byte_size (); }

  OCTINTERP_OVERRIDABLE_FUNC_API
  octave_value squeeze () const { return MT (m_matrix.squeeze ()); }

  OCTINTERP_OVERRIDABLE_FUNC_API
  octave_value full_value () const { return m_matrix; }

  OCTINTERP_OVERRIDABLE_FUNC_API
  void maybe_economize () { m_matrix.maybe_economize (); }

  // We don't need to override all three forms of subsref.  The using
  // declaration will avoid warnings about partially-overloaded virtual
  // functions.
  using octave_base_value::subsref;

  OCTINTERP_API octave_value
  subsref (const std::string& type, const std::list<octave_value_list>& idx);

  OCTINTERP_API octave_value_list
  simple_subsref (char type, octave_value_list& idx, int nargout);

  OCTINTERP_OVERRIDABLE_FUNC_API octave_value_list
  subsref (const std::string& type, const std::list<octave_value_list>& idx, int)
  { return subsref (type, idx); }

  OCTINTERP_API octave_value
  subsasgn (const std::string& type, const std::list<octave_value_list>& idx,
            const octave_value& rhs);

  OCTINTERP_API octave_value
  do_index_op (const octave_value_list& idx, bool resize_ok = false);

  // FIXME: should we import the functions from the base class and
  // overload them here, or should we use a different name so we don't
  // have to do this?  Without the using declaration or a name change,
  // the base class functions will be hidden.  That may be OK, but it
  // can also cause some confusion.
  using octave_base_value::assign;

  OCTINTERP_API void assign (const octave_value_list& idx, const MT& rhs);

  OCTINTERP_API void
  assign (const octave_value_list& idx, typename MT::element_type rhs);

  OCTINTERP_API void delete_elements (const octave_value_list& idx);

  OCTINTERP_OVERRIDABLE_FUNC_API dim_vector
  dims () const { return m_matrix.dims (); }

  OCTINTERP_OVERRIDABLE_FUNC_API octave_idx_type
  numel () const { return m_matrix.numel (); }

  OCTINTERP_OVERRIDABLE_FUNC_API int
  ndims () const { return m_matrix.ndims (); }

  OCTINTERP_OVERRIDABLE_FUNC_API octave_idx_type
  nnz () const { return m_matrix.nnz (); }

  OCTINTERP_OVERRIDABLE_FUNC_API octave_value
  reshape (const dim_vector& new_dims) const
  { return MT (m_matrix.reshape (new_dims)); }

  // Numeric arrays do not contain nested values, so compare this array with
  // each other operand separately.
  OCTINTERP_OVERRIDABLE_FUNC_API bool
  isequal (const octave_value_list& others, bool nan_equal,
           int max_recursion_depth) const
  {
    for (octave_idx_type i = 0; i < others.length (); i++)
      if (! isequal_pair (others(i), nan_equal, max_recursion_depth))
        return false;

    return true;
  }

private:

  // Compare arrays with the same matrix template type directly, without
  // allocating temporary masks.  Use the generic equality operators for
  // mixed types, such as double and int32.
  bool
  isequal_pair (const octave_value& other, bool nan_equal,
                int max_recursion_depth) const
  {
    if (m_matrix.dims () != other.dims ())
      return false;

    // Do not instantiate the element loop for octave_value: its operator!=
    // does not return bool.  octave_cell supplies a recursive implementation.
    using element_type = typename MT::element_type;

    if constexpr (! std::is_same_v<element_type, octave_value>)
      {
        const octave_base_matrix<MT> *other_mat
          = dynamic_cast<const octave_base_matrix<MT> *> (&other.get_rep ());
        if (other_mat)
          {
            const MT& m2 = other_mat->m_matrix;
            if (m_matrix.numel () == 0)
              return true;
            return octave::detail::ov_isequal_array (m_matrix.data (),
                                                     m2.data (),
                                                     m_matrix.numel (),
                                                     nan_equal);
          }
      }

    return generic_isequal (other, nan_equal, max_recursion_depth);
  }

public:

  OCTINTERP_OVERRIDABLE_FUNC_API octave_value
  permute (const Array<int>& vec, bool inv = false) const
  { return MT (m_matrix.permute (vec, inv)); }

  OCTINTERP_API octave_value
  resize (const dim_vector& dv, bool fill = false) const;

  OCTINTERP_OVERRIDABLE_FUNC_API MatrixType matrix_type () const
  { return m_typ ? *m_typ : MatrixType (); }
  OCTINTERP_API MatrixType matrix_type (const MatrixType& _typ) const;

  OCTINTERP_OVERRIDABLE_FUNC_API octave_value
  diag (octave_idx_type k = 0) const
  { return octave_value (m_matrix.diag (k)); }

  OCTINTERP_OVERRIDABLE_FUNC_API octave_value
  diag (octave_idx_type m, octave_idx_type n) const
  { return octave_value (m_matrix.diag (m, n)); }

  OCTINTERP_OVERRIDABLE_FUNC_API octave_value
  sort (octave_idx_type dim = 0, sortmode mode = ASCENDING) const
  {
    if constexpr (std::is_same_v<MT, Cell>)
      return octave_value (Cell (static_cast<Array<octave_value>>
                                 (m_matrix.sort (dim, mode))));
    else
      return octave_value (m_matrix.sort (dim, mode));
  }
  OCTINTERP_OVERRIDABLE_FUNC_API octave_value
  sort (Array<octave_idx_type>& sidx, octave_idx_type dim = 0,
        sortmode mode = ASCENDING) const
  {
    if constexpr (std::is_same_v<MT, Cell>)
      return octave_value (Cell (static_cast<Array<octave_value>>
                                 (m_matrix.sort (sidx, dim, mode))));
    else
      return octave_value (m_matrix.sort (sidx, dim, mode));
  }

  OCTINTERP_OVERRIDABLE_FUNC_API sortmode issorted (sortmode mode = UNSORTED) const
  { return m_matrix.issorted (mode); }

  OCTINTERP_OVERRIDABLE_FUNC_API Array<octave_idx_type>
  sort_rows_idx (sortmode mode = ASCENDING) const
  { return m_matrix.sort_rows_idx (mode); }

  OCTINTERP_OVERRIDABLE_FUNC_API sortmode
  is_sorted_rows (sortmode mode = UNSORTED) const
  { return m_matrix.is_sorted_rows (mode); }

  OCTINTERP_OVERRIDABLE_FUNC_API bool
  is_matrix_type () const { return true; }

  OCTINTERP_OVERRIDABLE_FUNC_API bool
  is_full_num_matrix () const { return true; }

  OCTINTERP_OVERRIDABLE_FUNC_API bool isnumeric () const { return true; }

  OCTINTERP_OVERRIDABLE_FUNC_API bool is_defined () const { return true; }

  OCTINTERP_OVERRIDABLE_FUNC_API bool is_constant () const { return true; }

  OCTINTERP_API bool is_true () const;

  OCTINTERP_API bool print_as_scalar () const;

  OCTINTERP_API void print (std::ostream& os, bool pr_as_read_syntax = false);

  OCTINTERP_API void
  print_info (std::ostream& os, const std::string& prefix) const;

  OCTINTERP_API void short_disp (std::ostream& os) const;

  OCTINTERP_API float_display_format get_edit_display_format () const;

  OCTINTERP_API std::string
  edit_display (const float_display_format& fmt,
                octave_idx_type i, octave_idx_type j) const;

  OCTINTERP_OVERRIDABLE_FUNC_API MT& matrix_ref ()
  {
    clear_cached_info ();
    return m_matrix;
  }

  OCTINTERP_OVERRIDABLE_FUNC_API const MT& matrix_ref () const
  {
    return m_matrix;
  }

  OCTINTERP_API octave_value
  fast_elem_extract (octave_idx_type n) const;

  OCTINTERP_API bool
  fast_elem_insert (octave_idx_type n, const octave_value& x);

  // This function exists to support the MEX interface.
  // You should not use it anywhere else.
  OCTINTERP_OVERRIDABLE_FUNC_API const void *
  mex_get_data () const { return m_matrix.data (); }

protected:

  MT m_matrix;

  OCTINTERP_OVERRIDABLE_FUNC_API octave::idx_vector
  set_idx_cache (const octave::idx_vector& idx) const
  {
    delete m_idx_cache;
    m_idx_cache = new octave::idx_vector (idx);
    return idx;
  }

  OCTINTERP_OVERRIDABLE_FUNC_API void clear_cached_info () const
  {
    delete m_typ; m_typ = nullptr;
    delete m_idx_cache; m_idx_cache = nullptr;
  }

  mutable MatrixType *m_typ;
  mutable octave::idx_vector *m_idx_cache;

private:

  // No assignment.

  OCTINTERP_API octave_base_matrix& operator = (const octave_base_matrix&);
};

#endif
