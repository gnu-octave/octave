////////////////////////////////////////////////////////////////////////
//
// Copyright (C) 2004-2026 The Octave Project Developers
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

#if defined (HAVE_CONFIG_H)
#  include "config.h"
#endif

#include <cmath>
#include <cstdint>

#include <algorithm>
#include <concepts>
#include <functional>
#include <limits>
#include <string>
#include <type_traits>
#include <unordered_set>
#include <vector>

#include "quit.h"

#include "defun.h"
#include "error.h"
#include "ov-bool.h"
#include "ov-int16.h"
#include "ov-int32.h"
#include "ov-int64.h"
#include "ov-int8.h"
#include "ov-scalar.h"
#include "ov-uint16.h"
#include "ov-uint32.h"
#include "ov-uint64.h"
#include "ov-uint8.h"
#include "ov.h"
#include "ovl.h"

OCTAVE_BEGIN_NAMESPACE(octave)

// Merge one operand's dimensions into the result shape.  Expanding a
// singleton against a zero-length dimension gives an empty dimension.
static void
broadcast_dims (dim_vector& dims, const dim_vector& other,
                const std::string& fname, const char *operands)
{
  for (int i = 0; i < dims.ndims (); i++)
    {
      if (dims(i) == 1)
        dims(i) = other(i);
      else if (other(i) != 1 && dims(i) != other(i))
        error ("%s: dimensions of %s must be compatible for broadcasting",
               fname.c_str (), operands);
    }
}

// As in do_bsxfun_op, zero strides repeat the same data along singleton
// dimensions.  The first non-singleton result dimension is handled by the
// contiguous inner loop, so its index always stays at zero.
static dim_vector
broadcast_strides (const dim_vector& dims)
{
  dim_vector strides = dims.cumulative ();

  for (int i = 1; i < dims.ndims (); i++)
    if (dims(i) == 1)
      strides(i-1) = 0;

  return strides;
}

template <typename OP, typename T1, typename T2>
static octave_value
broadcast_binary_op (const OP& op, const std::string& fname,
                     const Array<T1>& x, const Array<T2>& y,
                     const char *operands = "A and B")
{
  const T1 *px = x.data ();
  const T2 *py = y.data ();

  if (x.dims () == y.dims ())
    {
      Array<T1> result (x.dims ());
      T1 *out = result.rwdata ();
      const octave_idx_type nel = x.numel ();

      for (octave_idx_type i = 0; i < nel; i++)
        out[i] = op (px[i], py[i]);

      return result;
    }

  int nd = std::max (x.ndims (), y.ndims ());
  const dim_vector dx = x.dims ().redim (nd);
  const dim_vector dy = y.dims ().redim (nd);
  dim_vector dims = dx;
  broadcast_dims (dims, dy, fname, operands);

  Array<T1> result (dims);

  if (result.isempty ())
    return result;

  T1 *out = result.rwdata ();
  const dim_vector sx = broadcast_strides (dx);
  const dim_vector sy = broadcast_strides (dy);
  int dim = dims.first_non_singleton ();
  octave_idx_type len = dims(dim);
  std::vector<octave_idx_type> idx (nd, 0);

  for (octave_idx_type base = 0; base < result.numel (); base += len)
    {
      octave_quit ();

      const T1 *a = px + sx.cum_compute_index (idx.data ());
      const T2 *b = py + sy.cum_compute_index (idx.data ());

      if (dx(dim) == 1)
        for (octave_idx_type i = 0; i < len; i++)
          out[base+i] = op (*a, b[i]);
      else if (dy(dim) == 1)
        for (octave_idx_type i = 0; i < len; i++)
          out[base+i] = op (a[i], *b);
      else
        for (octave_idx_type i = 0; i < len; i++)
          out[base+i] = op (a[i], b[i]);

      dims.increment_index (idx.data () + dim + 1, dim + 1);
    }

  return result;
}

template <typename OP, typename T>
static octave_value
broadcast_ternary_op (const OP& op, const std::string& fname,
                      const Array<T>& x, const Array<double>& y,
                      const Array<double>& z)
{
  const T *px = x.data ();
  const double *py = y.data ();
  const double *pz = z.data ();

  if (x.dims () == y.dims () && y.dims () == z.dims ())
    {
      Array<T> result (x.dims ());
      T *out = result.rwdata ();
      const octave_idx_type nel = x.numel ();

      for (octave_idx_type i = 0; i < nel; i++)
        out[i] = op (px[i], py[i], pz[i]);

      return result;
    }

  int nd = std::max ({x.ndims (), y.ndims (), z.ndims ()});
  const dim_vector dx = x.dims ().redim (nd);
  const dim_vector dy = y.dims ().redim (nd);
  const dim_vector dz = z.dims ().redim (nd);
  dim_vector dims = dx;
  broadcast_dims (dims, dy, fname, "A, N, and VAL");
  broadcast_dims (dims, dz, fname, "A, N, and VAL");

  Array<T> result (dims);

  if (result.isempty ())
    return result;

  T *out = result.rwdata ();
  const dim_vector sx = broadcast_strides (dx);
  const dim_vector sy = broadcast_strides (dy);
  const dim_vector sz = broadcast_strides (dz);
  int dim = dims.first_non_singleton ();
  octave_idx_type len = dims(dim);
  octave_idx_type incx = (dx(dim) != 1);
  octave_idx_type incy = (dy(dim) != 1);
  octave_idx_type incz = (dz(dim) != 1);
  std::vector<octave_idx_type> idx (nd, 0);

  for (octave_idx_type base = 0; base < result.numel (); base += len)
    {
      octave_quit ();

      const T *a = px + sx.cum_compute_index (idx.data ());
      const double *b = py + sy.cum_compute_index (idx.data ());
      const double *c = pz + sz.cum_compute_index (idx.data ());

      for (octave_idx_type i = 0; i < len; i++)
        out[base+i] = op (a[i*incx], b[i*incy], c[i*incz]);

      dims.increment_index (idx.data () + dim + 1, dim + 1);
    }

  return result;
}

template <typename T>
static octave_value
bitopx (const std::string& fname, const Array<T>& x, const Array<T>& y)
{
  if (fname == "bitand")
    return broadcast_binary_op (std::bit_and<> {}, fname, x, y);

  if (fname == "bitor")
    return broadcast_binary_op (std::bit_or<> {}, fname, x, y);

  if (fname == "bitxor")
    return broadcast_binary_op (std::bit_xor<> {}, fname, x, y);

  error ("%s: invalid bit function", fname.c_str ());
}

// Check all arguments before converting counts, positions, and values
// to double or interpreting operands according to ASSUMEDTYPE.
static void
check_bitop_types (const std::string& fname, const octave_value_list& args)
{
  for (int i = 0; i < args.length (); i++)
    if (args(i).is_single_type ())
      error ("%s: single precision is not supported for argument %d",
             fname.c_str (), i + 1);
}

namespace
{
  template <std::integral native_type>
  void
  validate_double_range_for (const std::string& fname, const NDArray& arr,
                             const std::string& target)
  {
    // Converting the largest int64 or uint64 to double rounds up to the next
    // power of two.  Compare against that exclusive upper bound to prevent an
    // out-of-range conversion back to the integer type.
    static const double MAX_BOUND =
      std::ldexp (1.0, std::numeric_limits<native_type>::digits);
    static const double MIN_BOUND =
      std::is_signed_v<native_type> ? -MAX_BOUND : 0.0;

    for (octave_idx_type i = 0; i < arr.numel (); i++)
      {
        double v = arr(i);

        if (! std::isfinite (v)) [[unlikely]]
          error ("%s: double inputs must have finite integer values in the "
                 "range of %s", fname.c_str (), target.c_str ());

        if (std::trunc (v) != v || v < MIN_BOUND || v >= MAX_BOUND) [[unlikely]]
          error ("%s: double inputs must have integer values in the range of %s",
                 fname.c_str (), target.c_str ());
      }
  }

  // Callers validate the input first.  Clamp defensively to keep the
  // conversion in range even if an upper bound rounds up to 2^digits.
  template <std::integral native_type>
  native_type
  safe_double_to_int (double v)
  {
    static const double MAX_BOUND =
      std::ldexp (1.0, std::numeric_limits<native_type>::digits);
    static const double MIN_BOUND =
      std::is_signed_v<native_type> ? -MAX_BOUND : 0.0;

    if (v < MIN_BOUND) [[unlikely]]
      v = MIN_BOUND;
    else if (v >= MAX_BOUND) [[unlikely]]
      v = std::nextafter (MAX_BOUND, 0.0);

    return static_cast<native_type> (v);
  }

  template <typename octave_type, std::integral native_type>
  Array<octave_type>
  safe_convert_array (const NDArray& arr)
  {
    Array<octave_type> result (arr.dims ());
    octave_type *out = result.rwdata ();
    const octave_idx_type nel = arr.numel ();

    for (octave_idx_type i = 0; i < nel; i++)
      out[i] = static_cast<octave_type> (safe_double_to_int<native_type> (arr(i)));

    return result;
  }
}

// Use the same range as an explicit "uint64" assumption.  Doubles above
// flintmax can still represent some integers exactly.
static void
validate_double_bit_range (const std::string& fname, const NDArray& arr)
{
  validate_double_range_for<std::uint64_t> (fname, arr, "uint64");
}

static void
validate_double_range (const std::string& fname,
                       const octave_value& arg,
                       const std::string& assumed_type)
{
  if (! arg.is_double_type ())
    return;

  NDArray arr = arg.array_value ();

  if (assumed_type == "uint8")
    validate_double_range_for<std::uint8_t> (fname, arr, assumed_type);
  else if (assumed_type == "uint16")
    validate_double_range_for<std::uint16_t> (fname, arr, assumed_type);
  else if (assumed_type == "uint32")
    validate_double_range_for<std::uint32_t> (fname, arr, assumed_type);
  else if (assumed_type == "uint64")
    validate_double_range_for<std::uint64_t> (fname, arr, assumed_type);
  else if (assumed_type == "int8")
    validate_double_range_for<std::int8_t> (fname, arr, assumed_type);
  else if (assumed_type == "int16")
    validate_double_range_for<std::int16_t> (fname, arr, assumed_type);
  else if (assumed_type == "int32")
    validate_double_range_for<std::int32_t> (fname, arr, assumed_type);
  else if (assumed_type == "int64")
    validate_double_range_for<std::int64_t> (fname, arr, assumed_type);
}

static void
validate_assumedtype (const std::string& assumed_type, const std::string& fname)
{
  static const std::unordered_set<std::string> integer_types
    {"int8", "uint8", "int16", "uint16", "int32", "uint32", "int64", "uint64"}; 

  if (! integer_types.contains (assumed_type))
    error ("%s: invalid ASSUMEDTYPE '%s'",
           fname.c_str (), assumed_type.c_str ());
}

static octave_value
ensure_assumed_type (const std::string& fname,
                     const octave_value& arg,
                     const std::string& assumed_type)
{
  if (assumed_type.empty ())
    return arg;

  std::string cname = arg.class_name ();

  if (cname == assumed_type)
    return arg;

  if (cname != "double")
    error ("%s: A must be double or of class %s to use ASSUMEDTYPE",
           fname.c_str (), assumed_type.c_str ());

  validate_double_range (fname, arg, assumed_type);
  NDArray arr = arg.array_value ();

  if (assumed_type == "uint64")
    return safe_convert_array<octave_uint64, std::uint64_t> (arr);

  if (assumed_type == "uint32")
    return safe_convert_array<octave_uint32, std::uint32_t> (arr);

  if (assumed_type == "uint16")
    return safe_convert_array<octave_uint16, std::uint16_t> (arr);

  if (assumed_type == "uint8")
    return safe_convert_array<octave_uint8, std::uint8_t> (arr);

  if (assumed_type == "int64")
    return safe_convert_array<octave_int64, std::int64_t> (arr);

  if (assumed_type == "int32")
    return safe_convert_array<octave_int32, std::int32_t> (arr);

  if (assumed_type == "int16")
    return safe_convert_array<octave_int16, std::int16_t> (arr);

  if (assumed_type == "int8")
    return safe_convert_array<octave_int8, std::int8_t> (arr);

  error ("%s: invalid ASSUMEDTYPE '%s'", fname.c_str (), assumed_type.c_str ());
}

// ASSUMEDTYPE determines how to interpret the bits.  Restore the double input
// class after doing the arithmetic as integers.
static octave_value
bitop_result (const octave_value& result, const octave_value& input)
{
  if (result.isinteger () && input.is_double_type ())
    return result.as_double ();

  return result;
}

static octave_value
bitop (const std::string& fname, const octave_value_list& args)
{
  int nargin = args.length ();

  if (nargin < 2 || nargin > 3)
    print_usage ();

  check_bitop_types (fname, args);

  if (args(0).iscomplex () || args(1).iscomplex ())
    error ("%s: inputs must be real", fname.c_str ());

  octave_value retval;

  std::string assumed_type = "";

  if (nargin == 3)
    {
      if (! args(2).is_string ())
        error ("%s: ASSUMEDTYPE must be a string", fname.c_str ());

      assumed_type = args(2).string_value ();
      validate_assumedtype (assumed_type, fname);
    }

  std::string class0 = args(0).class_name ();
  std::string class1 = args(1).class_name ();

  bool arg0_is_bool = (class0 == octave_bool::static_class_name ());
  bool arg1_is_bool = (class1 == octave_bool::static_class_name ());
  bool arg0_is_int = (! arg0_is_bool
                      && class0 != octave_scalar::static_class_name ());
  bool arg1_is_int = (! arg1_is_bool
                      && class1 != octave_scalar::static_class_name ());

  if (! arg0_is_int || ! arg1_is_int)
    {
      if (! assumed_type.empty () && ! (arg0_is_int || arg1_is_int))
        {
          validate_double_range (fname, args(0), assumed_type);
          validate_double_range (fname, args(1), assumed_type);

          // Convert double and logical arguments to the assumed type.
          if (assumed_type == "uint64")
            {
              NDArray arr0 = args(0).array_value ();
              NDArray arr1 = args(1).array_value ();
              uint64NDArray x = safe_convert_array<octave_uint64, std::uint64_t> (arr0);
              uint64NDArray y = safe_convert_array<octave_uint64, std::uint64_t> (arr1);
              retval = bitopx (fname, x, y);
            }
          else if (assumed_type == "uint32")
            {
              NDArray arr0 = args(0).array_value ();
              NDArray arr1 = args(1).array_value ();
              uint32NDArray x = safe_convert_array<octave_uint32, std::uint32_t> (arr0);
              uint32NDArray y = safe_convert_array<octave_uint32, std::uint32_t> (arr1);
              retval = bitopx (fname, x, y);
            }
          else if (assumed_type == "uint16")
            {
              NDArray arr0 = args(0).array_value ();
              NDArray arr1 = args(1).array_value ();
              uint16NDArray x = safe_convert_array<octave_uint16, std::uint16_t> (arr0);
              uint16NDArray y = safe_convert_array<octave_uint16, std::uint16_t> (arr1);
              retval = bitopx (fname, x, y);
            }
          else if (assumed_type == "uint8")
            {
              NDArray arr0 = args(0).array_value ();
              NDArray arr1 = args(1).array_value ();
              uint8NDArray x = safe_convert_array<octave_uint8, std::uint8_t> (arr0);
              uint8NDArray y = safe_convert_array<octave_uint8, std::uint8_t> (arr1);
              retval = bitopx (fname, x, y);
            }
          else if (assumed_type == "int64")
            {
              NDArray arr0 = args(0).array_value ();
              NDArray arr1 = args(1).array_value ();
              int64NDArray x = safe_convert_array<octave_int64, std::int64_t> (arr0);
              int64NDArray y = safe_convert_array<octave_int64, std::int64_t> (arr1);
              retval = bitopx (fname, x, y);
            }
          else if (assumed_type == "int32")
            {
              NDArray arr0 = args(0).array_value ();
              NDArray arr1 = args(1).array_value ();
              int32NDArray x = safe_convert_array<octave_int32, std::int32_t> (arr0);
              int32NDArray y = safe_convert_array<octave_int32, std::int32_t> (arr1);
              retval = bitopx (fname, x, y);
            }
          else if (assumed_type == "int16")
            {
              NDArray arr0 = args(0).array_value ();
              NDArray arr1 = args(1).array_value ();
              int16NDArray x = safe_convert_array<octave_int16, std::int16_t> (arr0);
              int16NDArray y = safe_convert_array<octave_int16, std::int16_t> (arr1);
              retval = bitopx (fname, x, y);
            }
          else if (assumed_type == "int8")
            {
              NDArray arr0 = args(0).array_value ();
              NDArray arr1 = args(1).array_value ();
              int8NDArray x = safe_convert_array<octave_int8, std::int8_t> (arr0);
              int8NDArray y = safe_convert_array<octave_int8, std::int8_t> (arr1);
              retval = bitopx (fname, x, y);
            }

          // Use the same output class as the operation without ASSUMEDTYPE.
          if (arg0_is_bool && arg1_is_bool)
            retval = retval.bool_array_value ();
          else
            retval = retval.as_double ();
        }
      else if (! (arg0_is_int || arg1_is_int))
        {
          if (arg0_is_bool && arg1_is_bool)
            {
              boolNDArray x (args(0).bool_array_value ());
              boolNDArray y (args(1).bool_array_value ());

              retval = bitopx (fname, x, y).bool_array_value ();
            }
          else
            {
              NDArray arr0 = args(0).array_value ();
              NDArray arr1 = args(1).array_value ();
              validate_double_bit_range (fname, arr0);
              validate_double_bit_range (fname, arr1);

              uint64NDArray x = safe_convert_array<octave_uint64, std::uint64_t> (arr0);
              uint64NDArray y = safe_convert_array<octave_uint64, std::uint64_t> (arr1);

              retval = bitopx (fname, x, y).array_value ();
            }
        }
      else
        {
          int p = (arg0_is_int ? 1 : 0);
          int q = (arg0_is_int ? 0 : 1);

          NDArray dx = args(p).array_value ();

          if (args(q).is_uint64_type ())
            {
              if (! assumed_type.empty () && assumed_type != "uint64")
                error ("%s: ASSUMEDTYPE must match integer type", fname.c_str ());

              validate_double_range (fname, args(p), "uint64");

              uint64NDArray x = safe_convert_array<octave_uint64, std::uint64_t> (dx);
              uint64NDArray y = args(q).uint64_array_value ();

              retval = bitopx (fname, x, y);
            }
          else if (args(q).is_uint32_type ())
            {
              if (! assumed_type.empty () && assumed_type != "uint32")
                error ("%s: ASSUMEDTYPE must match integer type", fname.c_str ());

              validate_double_range (fname, args(p), "uint32");

              uint32NDArray x = safe_convert_array<octave_uint32, std::uint32_t> (dx);
              uint32NDArray y = args(q).uint32_array_value ();

              retval = bitopx (fname, x, y);
            }
          else if (args(q).is_uint16_type ())
            {
              if (! assumed_type.empty () && assumed_type != "uint16")
                error ("%s: ASSUMEDTYPE must match integer type", fname.c_str ());

              validate_double_range (fname, args(p), "uint16");

              uint16NDArray x = safe_convert_array<octave_uint16, std::uint16_t> (dx);
              uint16NDArray y = args(q).uint16_array_value ();

              retval = bitopx (fname, x, y);
            }
          else if (args(q).is_uint8_type ())
            {
              if (! assumed_type.empty () && assumed_type != "uint8")
                error ("%s: ASSUMEDTYPE must match integer type", fname.c_str ());

              validate_double_range (fname, args(p), "uint8");

              uint8NDArray x = safe_convert_array<octave_uint8, std::uint8_t> (dx);
              uint8NDArray y = args(q).uint8_array_value ();

              retval = bitopx (fname, x, y);
            }
          else if (args(q).is_int64_type ())
            {
              if (! assumed_type.empty () && assumed_type != "int64")
                error ("%s: ASSUMEDTYPE must match integer type", fname.c_str ());

              validate_double_range (fname, args(p), "int64");

              int64NDArray x = safe_convert_array<octave_int64, std::int64_t> (dx);
              int64NDArray y = args(q).int64_array_value ();

              retval = bitopx (fname, x, y);
            }
          else if (args(q).is_int32_type ())
            {
              if (! assumed_type.empty () && assumed_type != "int32")
                error ("%s: ASSUMEDTYPE must match integer type", fname.c_str ());

              validate_double_range (fname, args(p), "int32");

              int32NDArray x = safe_convert_array<octave_int32, std::int32_t> (dx);
              int32NDArray y = args(q).int32_array_value ();

              retval = bitopx (fname, x, y);
            }
          else if (args(q).is_int16_type ())
            {
              if (! assumed_type.empty () && assumed_type != "int16")
                error ("%s: ASSUMEDTYPE must match integer type", fname.c_str ());

              validate_double_range (fname, args(p), "int16");

              int16NDArray x = safe_convert_array<octave_int16, std::int16_t> (dx);
              int16NDArray y = args(q).int16_array_value ();

              retval = bitopx (fname, x, y);
            }
          else if (args(q).is_int8_type ())
            {
              if (! assumed_type.empty () && assumed_type != "int8")
                error ("%s: ASSUMEDTYPE must match integer type", fname.c_str ());

              validate_double_range (fname, args(p), "int8");

              int8NDArray x = safe_convert_array<octave_int8, std::int8_t> (dx);
              int8NDArray y = args(q).int8_array_value ();

              retval = bitopx (fname, x, y);
            }
          else
            error ("%s: invalid operand type", fname.c_str ());
        }
    }
  else if (args(0).class_name () == args(1).class_name ())
    {
      if (args(0).is_uint64_type ())
        {
          if (! assumed_type.empty () && assumed_type != "uint64")
            error ("%s: ASSUMEDTYPE must match integer type", fname.c_str ());

          uint64NDArray x = args(0).uint64_array_value ();
          uint64NDArray y = args(1).uint64_array_value ();

          retval = bitopx (fname, x, y);
        }
      else if (args(0).is_uint32_type ())
        {
          if (! assumed_type.empty () && assumed_type != "uint32")
            error ("%s: ASSUMEDTYPE must match integer type", fname.c_str ());

          uint32NDArray x = args(0).uint32_array_value ();
          uint32NDArray y = args(1).uint32_array_value ();

          retval = bitopx (fname, x, y);
        }
      else if (args(0).is_uint16_type ())
        {
          if (! assumed_type.empty () && assumed_type != "uint16")
            error ("%s: ASSUMEDTYPE must match integer type", fname.c_str ());

          uint16NDArray x = args(0).uint16_array_value ();
          uint16NDArray y = args(1).uint16_array_value ();

          retval = bitopx (fname, x, y);
        }
      else if (args(0).is_uint8_type ())
        {
          if (! assumed_type.empty () && assumed_type != "uint8")
            error ("%s: ASSUMEDTYPE must match integer type", fname.c_str ());

          uint8NDArray x = args(0).uint8_array_value ();
          uint8NDArray y = args(1).uint8_array_value ();

          retval = bitopx (fname, x, y);
        }
      else if (args(0).is_int64_type ())
        {
          if (! assumed_type.empty () && assumed_type != "int64")
            error ("%s: ASSUMEDTYPE must match integer type", fname.c_str ());

          int64NDArray x = args(0).int64_array_value ();
          int64NDArray y = args(1).int64_array_value ();

          retval = bitopx (fname, x, y);
        }
      else if (args(0).is_int32_type ())
        {
          if (! assumed_type.empty () && assumed_type != "int32")
            error ("%s: ASSUMEDTYPE must match integer type", fname.c_str ());

          int32NDArray x = args(0).int32_array_value ();
          int32NDArray y = args(1).int32_array_value ();

          retval = bitopx (fname, x, y);
        }
      else if (args(0).is_int16_type ())
        {
          if (! assumed_type.empty () && assumed_type != "int16")
            error ("%s: ASSUMEDTYPE must match integer type", fname.c_str ());

          int16NDArray x = args(0).int16_array_value ();
          int16NDArray y = args(1).int16_array_value ();

          retval = bitopx (fname, x, y);
        }
      else if (args(0).is_int8_type ())
        {
          if (! assumed_type.empty () && assumed_type != "int8")
            error ("%s: ASSUMEDTYPE must match integer type", fname.c_str ());

          int8NDArray x = args(0).int8_array_value ();
          int8NDArray y = args(1).int8_array_value ();

          retval = bitopx (fname, x, y);
        }
      else
        error ("%s: invalid operand type", fname.c_str ());
    }
  else
    error ("%s: must have matching operand types", fname.c_str ());

  return retval;
}

DEFUN (bitand, args, ,
       doc: /* -*- texinfo -*-
@deftypefn  {} {@var{C} =} bitand (@var{A}, @var{B})
@deftypefnx {} {@var{C} =} bitand (@var{A}, @var{B}, @var{assumedtype})
Return the bitwise AND of @var{A} and @var{B}.

The operands must be double, integer, or logical arrays with compatible sizes
for broadcasting.  An integer operand determines the result class.  Two integer
operands must have the same class.  Two logical operands give a logical result.
Otherwise the result is double precision.

The optional @var{assumedtype} specifies the integer type used for the
operation.  Valid types are @qcode{"uint8"}, @qcode{"uint16"}, @qcode{"uint32"},
@qcode{"uint64"}, @qcode{"int8"}, @qcode{"int16"}, @qcode{"int32"}, and
@qcode{"int64"}.  It must match any integer operand.

Double inputs must be integers in the range of the specified type or the integer
operand.  With neither, the default type is @qcode{"uint64"}, so double inputs
must be nonnegative integers less than @code{2^64}.  Double results above
@code{flintmax} may lose low bits through rounding.
@seealso{bitor, bitxor, bitset, bitget, bitcmp, bitshift, intmax, flintmax}
@end deftypefn */)
{
  return bitop ("bitand", args);
}

/*
%!# Function bitand is tested as part of bitxor BIST tests
*/

DEFUN (bitor, args, ,
       doc: /* -*- texinfo -*-
@deftypefn  {} {@var{C} =} bitor (@var{A}, @var{B})
@deftypefnx {} {@var{C} =} bitor (@var{A}, @var{B}, @var{assumedtype})
Return the bitwise OR of @var{A} and @var{B}.

The operands must be double, integer, or logical arrays with compatible sizes
for broadcasting.  An integer operand determines the result class.  Two integer
operands must have the same class.  Two logical operands give a logical result.
Otherwise the result is double precision.

The optional @var{assumedtype} specifies the integer type used for the
operation.  Valid types are @qcode{"uint8"}, @qcode{"uint16"}, @qcode{"uint32"},
@qcode{"uint64"}, @qcode{"int8"}, @qcode{"int16"}, @qcode{"int32"}, and
@qcode{"int64"}.  It must match any integer operand.

Double inputs must be integers in the range of the specified type or the integer
operand.  With neither, the default type is @qcode{"uint64"}, so double inputs
must be nonnegative integers less than @code{2^64}.  Double results above
@code{flintmax} may lose low bits through rounding.
@seealso{bitand, bitxor, bitset, bitget, bitcmp, bitshift, intmax, flintmax}
@end deftypefn */)
{
  return bitop ("bitor", args);
}

/*
%!# Function bitor is tested as part of bitxor BIST tests
*/

DEFUN (bitxor, args, ,
       doc: /* -*- texinfo -*-
@deftypefn  {} {@var{C} =} bitxor (@var{A}, @var{B})
@deftypefnx {} {@var{C} =} bitxor (@var{A}, @var{B}, @var{assumedtype})
Return the bitwise XOR of @var{A} and @var{B}.

The operands must be double, integer, or logical arrays with compatible sizes
for broadcasting.  An integer operand determines the result class.  Two integer
operands must have the same class.  Two logical operands give a logical result.
Otherwise the result is double precision.

The optional @var{assumedtype} specifies the integer type used for the
operation.  Valid types are @qcode{"uint8"}, @qcode{"uint16"}, @qcode{"uint32"},
@qcode{"uint64"}, @qcode{"int8"}, @qcode{"int16"}, @qcode{"int32"}, and
@qcode{"int64"}.  It must match any integer operand.

Double inputs must be integers in the range of the specified type or the integer
operand.  With neither, the default type is @qcode{"uint64"}, so double inputs
must be nonnegative integers less than @code{2^64}.  Double results above
@code{flintmax} may lose low bits through rounding.
@seealso{bitand, bitor, bitset, bitget, bitcmp, bitshift, intmax, flintmax}
@end deftypefn */)
{
  return bitop ("bitxor", args);
}

/*
%!assert (bitand (true, false), false)
%!assert (bitor  (true, false), true)
%!assert (bitxor (true, false), true)

%!assert (bitand (true, true), true)
%!assert (bitor  (true, true), true)
%!assert (bitxor (true, true), false)

%!assert (bitand (true, 5), 1)

%!assert (bitand (true, false, "uint8"), false)

## Test MATLAB-style broadcasting
%!assert (bitand (uint8 ([5; 6; 7]), uint8 ([3, 12])), uint8 ([1, 4; 2, 4; 3, 4]))
%!assert (bitand ([0; 0; 0], [0 0 0]), zeros (3, 3))
%!assert (bitor (uint8 ([1; 2]), uint8 ([4, 8])), uint8 ([5, 9; 6, 10]))
%!assert (bitxor (uint8 ([1; 2]), uint8 ([4, 8])), uint8 ([5, 9; 6, 10]))

## Test broadcasting: row x column (opposite of above)
%!assert (bitand ([0, 1, 2, 3], [3; 2; 1]), [0, 1, 2, 3; 0, 0, 2, 2; 0, 1, 0, 1])
%!assert (bitor ([0, 1, 2, 3], [3; 2; 1]), [3, 3, 3, 3; 2, 3, 2, 3; 1, 1, 3, 3])
%!assert (bitxor ([0, 1, 2, 3], [3; 2; 1]), [3, 2, 1, 0; 2, 3, 0, 1; 1, 0, 3, 2])

## Test truly incompatible dimensions (not 1 or matching)
%!error <dimensions of A and B must be compatible> bitand ([0 0 0], [1 0])
%!error <dimensions of A and K> bitshift ([1, 2], [1, 2, 3])
%!error <dimensions of A and N> bitget ([1, 2], [1, 2, 3])
%!error <dimensions of A, N, and VAL> bitset (0, [1, 2], [0, 1, 0])
%!error <dimensions of A and B must be compatible> bitand (ones (3, 4), ones (2, 5))

## Test assumedtype parameter
%!assert (bitand (5, 3, "uint8"), 1)
%!assert (bitand (5, 3, "uint16"), 1)
%!assert (bitand (5, 3, "uint32"), 1)
%!assert (bitand (5, 3, "uint64"), 1)
%!assert (bitand (5, 3, "int8"), 1)
%!assert (bitand (5, 3, "int16"), 1)
%!assert (bitand (5, 3, "int32"), 1)
%!assert (bitand (5, 3, "int64"), 1)

## Test assumedtype with arrays
%!assert (bitand ([5, 7], [3, 6], "uint8"), [1, 6])
%!assert (bitand (5, 3, "uint8") + 300, 301)
%!assert (bitor ([1; 2], [4, 8], "uint8"), [5, 9; 6, 10])
%!assert (bitxor (-1, [0, 1], "int8"), [-1, -2])
%!assert (bitand (uint8 (5), 3, "uint8"), uint8 (1))
%!assert (bitor (5, int16 (2), "int16"), int16 (7))
%!assert (bitxor (int8 (-1), int8 (1), "int8"), int8 (-2))

## Test broadcasting with different dimensions
%!assert (bitand (uint8 (ones (2, 1, 3)), uint8 (ones (1, 2, 3))), ...
%!        uint8 (ones (2, 2, 3)))

## Reject single precision before any implicit conversion.
%!error <single precision.*argument 1> bitand (single (5), 3)
%!error <single precision.*argument 2> bitand (uint8 (1), single (1), "uint8")
%!error <single precision.*argument 1> bitor (single ([1, 2]), 1, "int8")
%!error <single precision.*argument 2> bitor (true, single (1))
%!error <single precision.*argument 1> bitxor (single (5), single (3))
%!error <single precision.*argument 2> bitxor (1, single ([]))

## Test error for mismatched assumedtype
%!error <ASSUMEDTYPE must match integer type> bitand (uint8 (5), uint8 (3), "uint16")
%!error <invalid ASSUMEDTYPE> bitand (5, 3, "invalid")

## Test error for out-of-range double inputs with assumedtype
%!error <double inputs must have integer values> bitand (300, 5, "int8")
%!error <double inputs must have integer values> bitand (5, -200, "int8")
%!error <double inputs must have integer values> bitand (1000, 5, "uint8")
%!error <double inputs must have integer values> bitand (5.5, 3, "int8")
%!error <double inputs must have integer values> bitor (-10, 20, "uint8")
%!error <double inputs must have integer values> bitxor (300, 5, "uint8")

## Test error for out-of-range double inputs without assumedtype
%!error <range of uint64> bitand (-10, 20)
%!error <range of uint64> bitor (-10, 20)
%!error <range of uint64> bitxor (-10, 20)
%!error <range of uint64> bitand (5.5, 3)
%!error <range of uint64> bitor (5.5, 3)
%!error <range of uint64> bitxor (5.5, 3)

## Test error for NaN and Inf
%!error <finite> bitand (NaN, 5)
%!error <finite> bitor (5, Inf)
%!error <finite> bitxor (-Inf, 3)

## Test error for complex inputs
%!error <inputs must be real> bitand (1+1i, 2)
%!error <inputs must be real> bitand (3, 2+2i)
%!error <inputs must be real> bitand (1+1i, 2+2i)
%!error <inputs must be real> bitor (1+1i, 2)
%!error <inputs must be real> bitor (3, 2+2i)
%!error <inputs must be real> bitxor (1+1i, 2)
%!error <inputs must be real> bitxor (3, 2+2i)

## Default double operands use the uint64 range.
%!assert (bitand (2^53 - 1, 2^52), 2^52)
%!assert (bitand (2^60, 2^60), 2^60)
%!assert (bitor (2^60, 2^63), 2^60 + 2^63)
%!assert (bitxor (2^60 + 2^63, 2^63), 2^60)
%!error <range of uint64> bitand (2^64, 1)
%!error <range of uint64> bitor (1, 2^64)
%!error <range of uint64> bitxor (1, [0, 2^64])
%!error <range of uint64> bitand (bitcmp (34), 1)

## With ASSUMEDTYPE the bound is the integer type's range.  static_cast<double>
## (intmax) rounds UP to 2^N for 64-bit types, so 2^64/2^63 once slipped past
## validation and triggered an out-of-range cast (UB); they must error cleanly.
%!error <integer values> bitand (2^64, 1, "uint64")
%!error <integer values> bitand (2^63, 1, "int64")
*/

template <typename T>
static int64_t
max_mantissa_value ()
{
  return (static_cast<int64_t> (1) << std::numeric_limits<T>::digits) - 1;
}

// Return a mask of the low N bits without shifting by the word size.
static constexpr std::uint64_t
low_bits_mask (int n)
{
  return n == 64 ? UINT64_MAX : (static_cast<std::uint64_t> (1) << n) - 1;
}

namespace
{
  template <typename array_type, typename native_type>
  struct bitshift_op
  {
  public:

    explicit bitshift_op (int nbits)
      : m_mask (low_bits_mask (std::min (nbits, WIDTH)))
    { }

    typename array_type::element_type
    operator () (const typename array_type::element_type& a, double k) const
    {
      // Limit the count before converting it to int.  Shifting a signed
      // value right by WIDTH - 1 already leaves only copies of its sign.
      if (k >= WIDTH)
        return 0;

      if (k <= -WIDTH)
        {
          if constexpr (std::signed_integral<native_type>)
            k = 1 - WIDTH;
          else
            return 0;
        }

      int count = static_cast<int> (k);
      native_type val = static_cast<native_type> (a);
      std::uint64_t bits = static_cast<std::uint64_t> (val);

      if (count >= 0)
        bits <<= count;
      else if constexpr (std::signed_integral<native_type>)
        bits = static_cast<std::uint64_t> (val >> -count);
      else
        bits >>= -count;

      return static_cast<native_type> (bits & m_mask);
    }

  private:

    static constexpr int WIDTH
      = sizeof (native_type) * std::numeric_limits<unsigned char>::digits;

    std::uint64_t m_mask;
  };

  template <typename array_type, typename native_type>
  octave_value
  bitshift_impl (const array_type& A, const NDArray& k, int nbits)
  {
    return broadcast_binary_op (bitshift_op<array_type, native_type> (nbits),
                                "bitshift", A, k, "A and K");
  }
}

DEFUN (bitshift, args, ,
       doc: /* -*- texinfo -*-
@deftypefn  {} {@var{B} =} bitshift (@var{A}, @var{k})
@deftypefnx {} {@var{B} =} bitshift (@var{A}, @var{k}, @var{assumedtype})
@deftypefnx {} {@var{B} =} bitshift (@var{A}, @var{k}, @var{n})
Shift the bits of @var{A} by @var{k} places.

Positive counts shift left and negative counts shift right.  Right shifts of
signed integers replicate the sign bit.  Other shifts fill vacated bits with
zeros.  @var{A} and @var{k} must have compatible sizes for broadcasting.

The optional integer class @var{assumedtype} determines how to interpret
@var{A}.  The result has the class of @var{A}.  Without @var{assumedtype},
double inputs must be nonnegative integers less than @code{2^64}.

By default, shifts use 64 bits for double inputs and the full type width for
integers.  For example, @code{bitshift (1, 60)} returns @code{2^60}.  Use
@code{bitshift (1, 60, 53)} to limit the result to the 53 bits used for double
precision in earlier versions of Octave.

The Octave-specific argument @var{n} must be a scalar integer from 1 through 64
and defaults to 64.  After shifting, Octave keeps only the lowest @var{n} bits
of the result.  For example, @code{bitshift (int8 (-1), 0, 4)} returns
@code{int8 (15)}.

@example
@group
bitshift (eye (3), 1)
@xresult{}
@group
   2   0   0
   0   2   0
   0   0   2
@end group

bitshift (10, [-2, -1, 0, 1, 2])
@xresult{} 2    5   10   20   40

bitshift (6, 5:7, "uint8")
@xresult{} 192  128    0
@end group
@end example
@seealso{bitand, bitor, bitxor, bitset, bitget, bitcmp, intmax, flintmax}
@end deftypefn */)
{
  int nargin = args.length ();

  if (nargin < 2 || nargin > 3)
    print_usage ();

  check_bitop_types ("bitshift", args);

  if (args(0).iscomplex ())
    error ("bitshift: A must be real");

  if (args(1).iscomplex ())
    error ("bitshift: K must be real");

  NDArray k = args(1).xarray_value ("bitshift: K must be a scalar or array of integers");

  int nbits = 64;
  std::string assumed_type = "";

  if (nargin == 3)
    {
      if (args(2).is_string ())
        {
          assumed_type = args(2).string_value ();
          validate_assumedtype (assumed_type, "bitshift");
        }
      else
        {
          if (! args(2).isnumeric () || ! args(2).is_scalar_type ()
              || args(2).iscomplex ())
            error ("bitshift: N must be a scalar integer");

          double width = args(2).scalar_value ();
          if (! std::isfinite (width) || width != std::trunc (width)
              || width < 1 || width > 64)
            error ("bitshift: N must be an integer in the range [1,64]");

          nbits = static_cast<int> (width);
        }
    }

  octave_value retval;

  octave_value a_arg = args(0);
  std::string cname = a_arg.class_name ();

  if (! k.all_integers ())
    error ("bitshift: K must be a scalar or array of integers");

  a_arg = ensure_assumed_type ("bitshift", a_arg, assumed_type);

  if (! assumed_type.empty ())
    cname = assumed_type;

  if (cname == "double")
    {
      NDArray A = a_arg.array_value ();
      validate_double_bit_range ("bitshift", A);
      retval = bitshift_impl<NDArray, double> (A, k, nbits);
    }
  else if (cname == "uint8")
    retval = bitshift_impl<uint8NDArray, std::uint8_t> (a_arg.uint8_array_value (), k, nbits);
  else if (cname == "uint16")
    retval = bitshift_impl<uint16NDArray, std::uint16_t> (a_arg.uint16_array_value (), k, nbits);
  else if (cname == "uint32")
    retval = bitshift_impl<uint32NDArray, std::uint32_t> (a_arg.uint32_array_value (), k, nbits);
  else if (cname == "uint64")
    retval = bitshift_impl<uint64NDArray, std::uint64_t> (a_arg.uint64_array_value (), k, nbits);
  else if (cname == "int8")
    retval = bitshift_impl<int8NDArray, std::int8_t> (a_arg.int8_array_value (), k, nbits);
  else if (cname == "int16")
    retval = bitshift_impl<int16NDArray, std::int16_t> (a_arg.int16_array_value (), k, nbits);
  else if (cname == "int32")
    retval = bitshift_impl<int32NDArray, std::int32_t> (a_arg.int32_array_value (), k, nbits);
  else if (cname == "int64")
    retval = bitshift_impl<int64NDArray, std::int64_t> (a_arg.int64_array_value (), k, nbits);
  else
    error ("bitshift: invalid class %s", cname.c_str ());

  return bitop_result (retval, args(0));
}

/*
%!assert (bitshift (uint8  (16), 1),  uint8 ( 32))
%!assert (bitshift (uint16 (16), 2), uint16 ( 64))
%!assert (bitshift (uint32 (16), 3), uint32 (128))
%!assert (bitshift (uint64 (16), 4), uint64 (256))
%!assert (bitshift (uint8 (255), 1), uint8 (254))

%!error <single precision.*argument 1> bitshift (single (1), 1)
%!error <single precision.*argument 1> bitshift (single (1), 1, "uint8")
%!error <single precision.*argument 2> bitshift (1, single ([1, 2]))
%!error <single precision.*argument 3> bitshift (1, 0, single (4))
%!error <K must be a scalar or array of integers> bitshift (16, 1.5)
%!error bitshift (16, {1})
%!error <N must be a scalar integer> bitshift (10, [-2 -1 0 1 2], [1 1 1 1 1])
%!error <N must be a scalar integer> bitshift (1, 1, 8+2i)
%!error <N must be a scalar integer> bitshift (1, 1, [])
%!error <N must be an integer in the range> bitshift (10, 1, -1)
%!error <N must be an integer in the range> bitshift (10, 1, 0)
%!error <N must be an integer in the range> bitshift (10, 1, 1.5)
%!error <N must be an integer in the range> bitshift (10, 1, 65)
%!error <N must be an integer in the range> bitshift (10, 1, 2^40)
%!error <N must be an integer in the range> bitshift (10, 1, Inf)
%!error <N must be an integer in the range> bitshift (10, 1, NaN)
%!error <A must be real> bitshift (1+1i, 2)
%!error <invalid class logical> bitshift (true, 1)
%!error <A must be double or of class uint8> bitshift (true, 1, "uint8")
%!error <A must be double or of class uint8> bitshift (int8 (1), 1, "uint8")

## Test assumedtype parameter (MATLAB syntax)
%!assert (bitshift (6, 5:7, "uint8"), [192, 128, 0])
%!assert (bitshift (6, 5:7, "int8"), [-64, -128, 0])
%!assert (bitshift (int8 (-2), -1, "int8"), int8 (-1))

## Right shifts extend the sign through and beyond the word width.
%!assert (bitshift (int64 (-2), -1), int64 (-1))
%!assert (bitshift (intmin ("int64"), -1), int64 (-2^62))
%!assert (bitshift (-2, [-1, -63, -64, -2^40], "int64"), -ones (1, 4))
%!test <*68061>
%! for w = [8, 16, 32, 64]
%!   t = sprintf ("int%d", w);
%!   k = [-w+1, -w, -w-1, -2^40];
%!   assert (bitshift (intmin (t), k), cast (-ones (1, 4), t));
%!   assert (bitshift (intmax (t), k), zeros (1, 4, t));
%!   assert (bitshift (cast (1, t), w-1), intmin (t));
%!   assert (bitshift (cast (-1, t), [w, w+1, 2^40]), zeros (1, 3, t));
%!   assert (bitshift (cast (-1, t), 0, w-1), intmax (t));
%!   assert (bitshift (cast (-1, t), 0, w), cast (-1, t));
%!   u = ["u", t];
%!   assert (bitshift (intmax (u), k), cast ([1, 0, 0, 0], u));
%! endfor

## Apply the low N bits mask after shifting, including for signed inputs.
%!assert (bitshift (int8 (-1), 0, 4), int8 (15))
%!assert (bitshift (int8 (-1), 0, 7), int8 (127))
%!assert (bitshift (int8 (-128), -1, 4), int8 (0))
%!assert (bitshift (int8 (-1), 0, 1), int8 (1))
%!assert (bitshift (int8 (-3), -1, 4), int8 (14))

## The default shift width includes the high bit of flintmax.
%!assert (bitshift (flintmax, 0), flintmax)
%!assert (bitshift (1, 53), flintmax)
%!assert (bitshift (1, 60), 2^60)
%!assert (bitshift (1, 60, 53), 0)
%!assert (bitshift (flintmax, 0, 53), 0)
%!assert (bitshift (flintmax, 0, 64), flintmax)
%!assert (bitshift (3, 0, 1), 1)

## Test broadcasting
%!assert (bitshift (ones (3, 1), 1:3), [2, 4, 8; 2, 4, 8; 2, 4, 8])
%!assert (bitshift (uint8 (ones (3, 1)), uint8 (1:3)), ...
%!        uint8 ([2, 4, 8; 2, 4, 8; 2, 4, 8]))
%!assert (bitshift ([1; 2; 4], [1, 2, 3]), [2, 4, 8; 4, 8, 16; 8, 16, 32])
## Empty shift counts broadcast like the other bitwise operands.
%!assert (bitshift (1, []), [])
%!assert (bitshift (uint8 (1), []), uint8 ([]))
%!assert (bitshift (1, zeros (0, 3)), zeros (0, 3))
%!assert (bitshift ([1; 2], zeros (1, 0), "uint8"), zeros (2, 0))
%!error <dimensions of A and K> bitshift (ones (2, 1), zeros (0, 1))
%!assert (bitshift (1, 2^40), 0)
%!assert (bitshift (1, -2^40), 0)
%!assert (bitshift (uint8 (1), 2^40), uint8 (0))

%!assert (bitshift (2^60, -60), 1)
%!assert (bitshift (bitshift (1, 60), -60), 1)
%!assert (bitshift (2^64 - 2048, 0), 2^64 - 2048)
%!error <range of uint64> bitshift (-1, 1)
%!error <range of uint64> bitshift (2^64, -1)
%!error <finite> bitshift (NaN, 1)
%!error <finite> bitshift (Inf, 1)

## Shift counts must be real.
%!error <K must be real> bitshift (1, 1+1i)
*/

DEFUN (flintmax, args, ,
       doc: /* -*- texinfo -*-
@deftypefn  {} {@var{Imax} =} flintmax ()
@deftypefnx {} {@var{Imax} =} flintmax ("double")
@deftypefnx {} {@var{Imax} =} flintmax ("single")
@deftypefnx {} {@var{Imax} =} flintmax (@var{var})
Return the largest integer that can be represented consecutively in a
floating point value.

The input is either a string specifying a floating point type, or it is an
existing floating point variable @var{var}.

The default type is @qcode{"double"}, but @qcode{"single"} is a valid option.
On IEEE@tie{}754 compatible systems, @code{flintmax} is @w{@math{2^{53}}}@ for
@qcode{"double"} and @w{@math{2^{24}}}@ for @qcode{"single"}.

Example Code - query an existing variable

@example
@group
x = single (1);
flintmax (x)
  @xresult{} 16777216
@end group
@end example

@seealso{intmax, realmax, realmin}
@end deftypefn */)
{
  int nargin = args.length ();

  if (nargin > 1)
    print_usage ();

  std::string cname = "double";
  if (nargin == 1)
    {
      if (args(0).is_string ())
        cname = args(0).string_value ();
      else if (args(0).isfloat ())
        cname = args(0).class_name ();
      else
        error ("intmin: argument must be a string or floating point variable");
    }

  if (cname == "double")
    return ovl (static_cast<double> (max_mantissa_value<double> () + 1));
  else if (cname == "single")
    return ovl (static_cast<float> (max_mantissa_value<float> () + 1));
  else
    error ("flintmax: not defined for class '%s'", cname.c_str ());
}

/*
%!assert (flintmax (), 2^53)
%!assert (flintmax ("double"), 2^53)
%!assert (flintmax ("single"), single (2^24))

%!test
%! x = single (1);
%! assert (flintmax (x), single (16777216));

%!error flintmax ("double", 0)
%!error <must be a string or floating point variable> flintmax (int8 (1))
%!error <not defined for class 'int8'> flintmax ("int8")
%!error <not defined for class 'char'> flintmax ("char")
*/

DEFUN (intmax, args, ,
       doc: /* -*- texinfo -*-
@deftypefn  {} {@var{Imax} =} intmax ()
@deftypefnx {} {@var{Imax} =} intmax ("@var{type}")
@deftypefnx {} {@var{Imax} =} intmax (@var{var})
Return the largest integer that can be represented by a specific integer type.

The input is either a string @qcode{"@var{type}"} specifying an integer type,
or it is an existing integer variable @var{var}.

Possible values for @var{type} are

@table @asis
@item @qcode{"int8"}
signed 8-bit integer.

@item @qcode{"int16"}
signed 16-bit integer.

@item @qcode{"int32"}
signed 32-bit integer.

@item @qcode{"int64"}
signed 64-bit integer.

@item @qcode{"uint8"}
unsigned 8-bit integer.

@item @qcode{"uint16"}
unsigned 16-bit integer.

@item @qcode{"uint32"}
unsigned 32-bit integer.

@item @qcode{"uint64"}
unsigned 64-bit integer.
@end table

The default for @var{type} is @qcode{"int32"}.

Example Code - query an existing variable

@example
@group
x = int8 (1);
intmax (x)
  @xresult{} 127
@end group
@end example

@seealso{intmin, flintmax}
@end deftypefn */)
{
  int nargin = args.length ();

  if (nargin > 1)
    print_usage ();

  std::string cname = "int32";
  if (nargin == 1)
    {
      if (args(0).is_string ())
        cname = args(0).string_value ();
      else if (args(0).isinteger ())
        cname = args(0).class_name ();
      else
        error ("intmax: argument must be a string or integer variable");
    }

  octave_value retval;

  if (cname == "uint8")
    retval = octave_uint8 (std::numeric_limits<uint8_t>::max ());
  else if (cname == "uint16")
    retval = octave_uint16 (std::numeric_limits<uint16_t>::max ());
  else if (cname == "uint32")
    retval = octave_uint32 (std::numeric_limits<uint32_t>::max ());
  else if (cname == "uint64")
    retval = octave_uint64 (std::numeric_limits<uint64_t>::max ());
  else if (cname == "int8")
    retval = octave_int8 (std::numeric_limits<int8_t>::max ());
  else if (cname == "int16")
    retval = octave_int16 (std::numeric_limits<int16_t>::max ());
  else if (cname == "int32")
    retval = octave_int32 (std::numeric_limits<int32_t>::max ());
  else if (cname == "int64")
    retval = octave_int64 (std::numeric_limits<int64_t>::max ());
  else
    error ("intmax: not defined for '%s' objects", cname.c_str ());

  return retval;
}

/*
%!assert (intmax (),          int32 (2^31 - 1))
%!assert (intmax ("int8"),     int8 (2^7 - 1))
%!assert (intmax ("uint8"),   uint8 (2^8 - 1))
%!assert (intmax ("int16"),   int16 (2^15 - 1))
%!assert (intmax ("uint16"), uint16 (2^16 - 1))
%!assert (intmax ("int32"),   int32 (2^31 - 1))
%!assert (intmax ("uint32"), uint32 (2^32 - 1))
%!assert (intmax ("int64"),   int64 (2^63 - 1))
%!assert (intmax ("uint64"), uint64 (2^64 - 1))

%!test
%! x = int8 (1);
%! assert (intmax (x), int8 (127));

%!error intmax ("int32", 0)
%!error <must be a string or integer variable> intmax (1.0)
%!error <not defined for 'double' objects> intmax ("double")
%!error <not defined for 'char' objects> intmax ("char")
*/

DEFUN (intmin, args, ,
       doc: /* -*- texinfo -*-
@deftypefn  {} {@var{Imin} =} intmin ()
@deftypefnx {} {@var{Imin} =} intmin ("@var{type}")
@deftypefnx {} {@var{Imin} =} intmin (@var{var})
Return the smallest integer that can be represented by a specific integer type.

The input is either a string @qcode{"@var{type}"} specifying an integer type,
or it is an existing integer variable @var{var}.

Possible values for @var{type} are

@table @asis
@item @qcode{"int8"}
signed 8-bit integer.

@item @qcode{"int16"}
signed 16-bit integer.

@item @qcode{"int32"}
signed 32-bit integer.

@item @qcode{"int64"}
signed 64-bit integer.

@item @qcode{"uint8"}
unsigned 8-bit integer.

@item @qcode{"uint16"}
unsigned 16-bit integer.

@item @qcode{"uint32"}
unsigned 32-bit integer.

@item @qcode{"uint64"}
unsigned 64-bit integer.
@end table

The default for @var{type} is @qcode{"int32"}.

Example Code - query an existing variable

@example
@group
x = int8 (1);
intmin (x)
  @xresult{} -128
@end group
@end example

@seealso{intmax, flintmax}
@end deftypefn */)
{
  int nargin = args.length ();

  if (nargin > 1)
    print_usage ();

  std::string cname = "int32";
  if (nargin == 1)
    {
      if (args(0).is_string ())
        cname = args(0).string_value ();
      else if (args(0).isinteger ())
        cname = args(0).class_name ();
      else
        error ("intmin: argument must be a string or integer variable");
    }

  octave_value retval;

  if (cname == "uint8")
    retval = octave_uint8 (std::numeric_limits<uint8_t>::min ());
  else if (cname == "uint16")
    retval = octave_uint16 (std::numeric_limits<uint16_t>::min ());
  else if (cname == "uint32")
    retval = octave_uint32 (std::numeric_limits<uint32_t>::min ());
  else if (cname == "uint64")
    retval = octave_uint64 (std::numeric_limits<uint64_t>::min ());
  else if (cname == "int8")
    retval = octave_int8 (std::numeric_limits<int8_t>::min ());
  else if (cname == "int16")
    retval = octave_int16 (std::numeric_limits<int16_t>::min ());
  else if (cname == "int32")
    retval = octave_int32 (std::numeric_limits<int32_t>::min ());
  else if (cname == "int64")
    retval = octave_int64 (std::numeric_limits<int64_t>::min ());
  else
    error ("intmin: not defined for '%s' objects", cname.c_str ());

  return retval;
}

/*
%!assert (intmin (),          int32 (-2^31))
%!assert (intmin ("int8"),     int8 (-2^7))
%!assert (intmin ("uint8"),   uint8 (-2^8))
%!assert (intmin ("int16"),   int16 (-2^15))
%!assert (intmin ("uint16"), uint16 (-2^16))
%!assert (intmin ("int32"),   int32 (-2^31))
%!assert (intmin ("uint32"), uint32 (-2^32))
%!assert (intmin ("int64"),   int64 (-2^63))
%!assert (intmin ("uint64"), uint64 (-2^64))

%!test
%! x = int8 (1);
%! assert (intmin (x), int8 (-128));

%!error intmin ("int32", 0)
%!error <must be a string or integer variable> intmin (1.0)
%!error <not defined for 'double' objects> intmin ("double")
%!error <not defined for 'char' objects> intmin ("char")
*/

template <typename native_type, typename array_type>
static octave_value
bitcmp_impl (const array_type& a, int k, const std::string& cname)
{
  constexpr int WIDTH
    = sizeof (native_type) * std::numeric_limits<unsigned char>::digits;

  if (k < 0)
    k = WIDTH;

  if (k > WIDTH)
    error ("bitcmp: K must be in the range [1,%d] for %s", WIDTH, cname.c_str ());

  if constexpr (std::is_same_v<native_type, double>)
    validate_double_bit_range ("bitcmp", a);

  const std::uint64_t mask = low_bits_mask (k);
  array_type result (a.dims ());
  typename array_type::element_type *out = result.rwdata ();
  const octave_idx_type nel = a.numel ();

  for (octave_idx_type i = 0; i < nel; i++)
    {
      std::uint64_t bits =
        static_cast<std::uint64_t> (static_cast<native_type> (a(i)));

      out[i] = static_cast<native_type> (~bits & mask);
    }

  return result;
}

DEFUN (bitcmp, args, ,
       doc: /* -*- texinfo -*-
@deftypefn  {} {@var{C} =} bitcmp (@var{A})
@deftypefnx {} {@var{C} =} bitcmp (@var{A}, @var{assumedtype})
@deftypefnx {} {@var{C} =} bitcmp (@var{A}, @var{k})
@deftypefnx {} {@var{C} =} bitcmp (@var{A}, @var{k}, @var{assumedtype})
Return the bitwise complement of the lowest @var{k} bits of @var{A}.

The default width is 64 bits for double inputs and the full type width for
integers.  An optional integer class @var{assumedtype} specifies the type used
for the complement and its default width.  The result has the class of @var{A}.

By default, double inputs must be nonnegative integers less than @code{2^64}.
The result can lose low bits through rounding.  For example, @code{bitcmp (34)}
rounds to @code{2^64}, which is outside the input range.  For an exact 64-bit
result, supply a @code{uint64} input.  Use @code{bitcmp (A, 53)} to complement
only the 53 bits used by earlier versions of Octave for double inputs.

The Octave-specific argument @var{k} must be a positive scalar integer no
greater than the default width.  Bits above @var{k} are cleared, including the
sign bit when @var{k} is less than the width of a signed integer.

@example
@group
bitcmp (7, 4)
  @xresult{} 8
bitcmp (64, "uint8")
  @xresult{} 191
dec2bin (11)
  @xresult{} 1011
dec2bin (bitcmp (11, 6))
  @xresult{} 110100
@end group
@end example

@seealso{bitand, bitor, bitxor, bitset, bitget, bitshift, flintmax}
@end deftypefn */)
{
  int nargin = args.length ();

  if (nargin < 1 || nargin > 3)
    print_usage ();

  check_bitop_types ("bitcmp", args);

  if (args(0).iscomplex ())
    error ("bitcmp: A must be real");

  int k = -1;
  std::string assumed_type = "";

  if (nargin > 1 && args(nargin - 1).is_string ())
    {
      assumed_type = args(nargin - 1).string_value ();
      validate_assumedtype (assumed_type, "bitcmp");
      nargin--;
    }
  else if (nargin == 3)
    error ("bitcmp: ASSUMEDTYPE must be a string");

  if (nargin == 2)
    {
      if (! args(1).is_scalar_type () || args(1).iscomplex ()
          || ! args(1).isnumeric ())
        error ("bitcmp: K must be a scalar integer");

      double width = args(1).scalar_value ();
      if (! std::isfinite (width) || width != std::trunc (width) || width < 1)
        error ("bitcmp: K must be a positive integer");

      // Limit the cast even for inputs far outside the range of int.
      // The per-type check then reports the allowed width.
      k = static_cast<int> (std::min (width, 65.0));
    }

  octave_value a = ensure_assumed_type ("bitcmp", args(0), assumed_type);
  std::string cname = a.class_name ();
  octave_value retval;

  if (cname == "double")
    retval = bitcmp_impl<double> (a.array_value (), k, cname);
  else if (cname == "uint8")
    retval = bitcmp_impl<std::uint8_t> (a.uint8_array_value (), k, cname);
  else if (cname == "uint16")
    retval = bitcmp_impl<std::uint16_t> (a.uint16_array_value (), k, cname);
  else if (cname == "uint32")
    retval = bitcmp_impl<std::uint32_t> (a.uint32_array_value (), k, cname);
  else if (cname == "uint64")
    retval = bitcmp_impl<std::uint64_t> (a.uint64_array_value (), k, cname);
  else if (cname == "int8")
    retval = bitcmp_impl<std::int8_t> (a.int8_array_value (), k, cname);
  else if (cname == "int16")
    retval = bitcmp_impl<std::int16_t> (a.int16_array_value (), k, cname);
  else if (cname == "int32")
    retval = bitcmp_impl<std::int32_t> (a.int32_array_value (), k, cname);
  else if (cname == "int64")
    retval = bitcmp_impl<std::int64_t> (a.int64_array_value (), k, cname);
  else
    error ("bitcmp: invalid class %s", cname.c_str ());

  return bitop_result (retval, args(0));
}

/*
%!assert (bitcmp (uint8 (0)), uint8 (255))
%!assert (bitcmp (uint8 (255)), uint8 (0))
%!assert (bitcmp (uint8 (3), 4), uint8 (12))

## Only the low K bits participate, including for signed input.
%!assert (bitcmp (uint8 (240), 4), uint8 (15))
%!assert (bitcmp ([16, 17, 31], 4), [15, 14, 0])
%!assert (bitcmp (16, 4, "int8"), 15)
%!assert (bitcmp (int8 ([-16, -1, 16]), 4), int8 ([15, 0, 15]))
%!assert (bitcmp (uint64 (0), 64), intmax ("uint64"))
%!assert (bitcmp (intmin ("int64"), 63), intmax ("int64"))
%!test <*68061>
%! for w = [8, 16, 32, 64]
%!   for pfx = {"int", "uint"}
%!     t = sprintf ("%s%d", pfx{1}, w);
%!     x = cast ([0, 16, 31], t);
%!     assert (bitcmp (x, 4), cast ([15, 15, 0], t));
%!     assert (bitcmp (x), bitcmp (x, w));
%!     assert (bitcmp (bitcmp (x)), x);
%!     assert (bitcmp (intmin (t), w), intmax (t));
%!   endfor
%! endfor

%!assert (bitcmp (int8 (127)), int8 (-128))
%!assert (bitcmp (int8 (1)), int8 (-2))
%!assert (bitcmp (int8 (0)), int8 (-1))
%!assert (bitcmp (int8 (8)), int8 (-9))

%!test
%! Amax = 53;
%! Bmax = flintmax - 1;
%! A = bitshift (Bmax, -2);
%! assert (bitcmp (A, Amax), bitor (bitshift (1, Amax-1), bitshift (1, Amax-2)));
%! assert (bitcmp (A, Amax-1), bitshift (1, Amax-2));
%! assert (bitcmp (A, Amax-2), 0);

%!error <Invalid call> bitcmp ()
%!error <single precision.*argument 1> bitcmp (single (34))
%!error <single precision.*argument 1> bitcmp (single (34), "uint64")
%!error <single precision.*argument 2> bitcmp (1, single (4))
%!error <K must be a scalar integer> bitcmp (1, [1 2])
%!error <K must be a positive integer> bitcmp (1, 0)
%!error <K must be in the range> bitcmp (0, 100)
%!error <A must be real> bitcmp (1+1i)
%!error <invalid class logical> bitcmp (true)
%!error <A must be double or of class uint8> bitcmp (true, "uint8")
%!error <A must be double or of class uint8> bitcmp (int8 (1), "uint8")
%!error <A must be real> bitcmp (1+1i, 8)

## Test assumedtype parameter
%!assert (bitcmp (127, 8, "int8"), -128)
%!assert (bitcmp (-29, 8, "int8"), 28)
%!assert (bitcmp (64, "uint8"), 191)
%!assert (bitcmp (uint8 (64), "uint8"), uint8 (191))
%!assert (bitcmp (0), 2^64)
%!assert (bitcmp (34), 2^64)
%!assert (bitcmp (34, 53), flintmax - 35)
%!assert (bitcmp (34, 64), 2^64)
%!assert (bitcmp (uint64 (34)), intmax ("uint64") - uint64 (34))
%!test <*68061>
%! x = [0, 34, 2048, flintmax, 2^60, 2^63, 2^64 - 2048];
%! assert (bitcmp (x), bitcmp (x, "uint64"));
%! assert (bitcmp (x), double (bitcmp (uint64 (x))));
%!error <K must be in the range> bitcmp (1, 65)
%!assert (bitcmp (0, "uint64"), double (intmax ("uint64")))
%!assert (bitcmp (uint64 (0)), intmax ("uint64"))
%!error <K must be in the range> bitcmp (1, 9, "int8")
%!error <K must be a scalar integer> bitcmp (1, 4+1i, "int8")
%!error <K must be a positive integer> bitcmp (1, Inf, "uint8")
%!error <K must be in the range> bitcmp (1, 2^40, "uint64")
%!error <ASSUMEDTYPE must be a string> bitcmp (1, 4, 5)

## The largest double below 2^64 is 2^64 - 2048.
%!assert (bitcmp (2^64 - 2048), 2047)
%!error <range of uint64> bitcmp (2^64)
%!error <range of uint64> bitcmp (bitcmp (34))
%!error <range of uint64> bitcmp (-1)

## K must be finite and in range; huge/Inf K must not overflow the int cast.
%!error <K must be a positive integer> bitcmp (0, Inf)
%!error <K must be a positive integer> bitcmp (0, NaN)
%!error <K must be in the range> bitcmp (0, 2^40)
%!error <K must be in the range> bitcmp (uint8 (0), 2^40)
*/

namespace
{
  // Use the width of the integer type that performs the operation.
  // For double inputs this is uint64_t unless ASSUMEDTYPE overrides it.
  template <std::integral native_type>
  void
  validate_bit_positions (const char *fname, const NDArray& n)
  {
    using unsigned_type = std::make_unsigned_t<native_type>;
    constexpr int WIDTH = std::numeric_limits<unsigned_type>::digits;

    for (octave_idx_type i = 0; i < n.numel (); i++)
      {
        double pos = n(i);
        if (pos != std::trunc (pos) || pos < 1 || pos > WIDTH) [[unlikely]]
          error ("%s: N must be in the range [1,%d]", fname, WIDTH);
      }
  }

  template <typename array_type, typename native_type>
  struct bitget_op
  {
  public:

    using unsigned_type = std::make_unsigned_t<native_type>;

    typename array_type::element_type
    operator () (const typename array_type::element_type& a, double n_val) const
    {
      unsigned_type a_val =
        static_cast<unsigned_type> (static_cast<native_type> (a));

      int bit_pos = static_cast<int> (n_val) - 1;
      unsigned_type mask = static_cast<unsigned_type> (1) << bit_pos;

      bool bit = (a_val & mask) != 0;

      // Return the bit in the class of the input array.
      return bit ? 1 : 0;
    }
  };

  template <typename array_type, typename native_type>
  octave_value
  bitget_impl (const array_type& A, const NDArray& n)
  {
    validate_bit_positions<native_type> ("bitget", n);
    return broadcast_binary_op (bitget_op<array_type, native_type> (),
                                "bitget", A, n, "A and N");
  }
}

DEFUN (bitget, args, ,
       doc: /* -*- texinfo -*-
@deftypefn  {} {@var{B} =} bitget (@var{A}, @var{n})
@deftypefnx {} {@var{B} =} bitget (@var{A}, @var{n}, @var{assumedtype})
Return the value of bit @var{n} of each integer in @var{A}.

Bit positions start at 1 for the least significant bit and extend to the width
of the integer type.  By default, double inputs use the @code{uint64} range and
allow bit positions from 1 through 64.  The optional integer class
@var{assumedtype} specifies the type used to interpret @var{A} and its bit
positions.

@var{A} and @var{n} must have compatible sizes for broadcasting.  The result
contains zeros and ones of the same class as @var{A}.  To use it as a logical
index, convert it with @code{logical}.

@example
@group
bitget (100, 8:-1:1)
@xresult{}  0  1  1  0  0  1  0  0
@end group
@end example
@seealso{bitand, bitor, bitxor, bitset, bitcmp, bitshift, intmax, flintmax}
@end deftypefn */)
{
  int nargin = args.length ();

  if (nargin < 2 || nargin > 3)
    print_usage ();

  check_bitop_types ("bitget", args);

  if (args(0).iscomplex ())
    error ("bitget: A must be real");

  if (args(1).iscomplex ())
    error ("bitget: N must be real");

  octave_value retval;
  octave_value a_arg = args(0);
  octave_value n_arg = args(1);

  std::string assumed_type = "";

  if (nargin == 3)
    {
      if (! args(2).is_string ())
        error ("bitget: ASSUMEDTYPE must be a string");

      assumed_type = args(2).string_value ();
      validate_assumedtype (assumed_type, "bitget");
    }

  std::string cname = a_arg.class_name ();

  a_arg = ensure_assumed_type ("bitget", a_arg, assumed_type);

  if (! assumed_type.empty ())
    cname = assumed_type;

  NDArray n = n_arg.xarray_value ("bitget: N must be a scalar or array");

  if (cname == "double")
    {
      NDArray A = a_arg.array_value ();
      validate_double_bit_range ("bitget", A);
      retval = bitget_impl<NDArray, uint64_t> (A, n);
    }
  else if (cname == "uint8")
    retval = bitget_impl<uint8NDArray, std::uint8_t> (a_arg.uint8_array_value (), n);
  else if (cname == "uint16")
    retval = bitget_impl<uint16NDArray, std::uint16_t> (a_arg.uint16_array_value (), n);
  else if (cname == "uint32")
    retval = bitget_impl<uint32NDArray, std::uint32_t> (a_arg.uint32_array_value (), n);
  else if (cname == "uint64")
    retval = bitget_impl<uint64NDArray, std::uint64_t> (a_arg.uint64_array_value (), n);
  else if (cname == "int8")
    retval = bitget_impl<int8NDArray, std::int8_t> (a_arg.int8_array_value (), n);
  else if (cname == "int16")
    retval = bitget_impl<int16NDArray, std::int16_t> (a_arg.int16_array_value (), n);
  else if (cname == "int32")
    retval = bitget_impl<int32NDArray, std::int32_t> (a_arg.int32_array_value (), n);
  else if (cname == "int64")
    retval = bitget_impl<int64NDArray, std::int64_t> (a_arg.int64_array_value (), n);
  else
    error ("bitget: invalid class %s", cname.c_str ());

  return bitop_result (retval, args(0));
}

/*
%!assert (bitget ([4, 14], [3, 3]), [1, 1])

## Test broadcasting
%!assert (bitget (uint8 ([1, 2, 4]), [1; 2; 3]), uint8 (eye (3)))
%!assert (bitget (uint8 ([1; 2; 4]), [1, 2, 3]), uint8 (eye (3)))
%!assert (bitget ([1, 2, 4], [1; 2; 3]), eye (3))

%!test
%! pfx = {"", "u"};
%! for i = 1:2
%!   for prec = [8, 16, 32, 64]
%!     fcn = str2func (sprintf ("%sint%d", pfx{i}, prec));
%!     assert (bitget (fcn ([4, 14]), [3, 3]), fcn ([1, 1]));
%!   endfor
%! endfor

%!test <*67592>
%! x = intmin ("int8");
%! b = bitget (x, 8:-1:1);
%! assert (b, int8 ([1 0 0 0 0 0 0 0]));

%!error <Invalid call> bitget ()
%!error <Invalid call> bitget (1)
%!error <single precision.*argument 1> bitget (single ([4, 14]), 3)
%!error <single precision.*argument 1> bitget (single (1), 1, "uint8")
%!error <single precision.*argument 2> bitget (1, single (1))
%!error <invalid class> bitget ("char", 1)
%!error <N must be in the range \[1,64\]> bitget (0, 0)
%!error <N must be in the range \[1,64\]> bitget (0, 65)
%!error <N must be in the range \[1,8\]> bitget (0, 9, "int8")
%!error <N must be in the range \[1,8\]> bitget (int8 (0), 9)
%!error <N must be in the range \[1,8\]> bitget (uint8 (0), 9)
%!error <N must be in the range \[1,16\]> bitget (int16 (0), 17)
%!error <N must be in the range \[1,16\]> bitget (uint16 (0), 17)
%!error <N must be in the range \[1,32\]> bitget (int32 (0), 33)
%!error <N must be in the range \[1,32\]> bitget (uint32 (0), 33)
%!error <N must be in the range \[1,64\]> bitget (int64 (0), 65)
%!error <N must be in the range \[1,64\]> bitget (uint64 (0), 65)
%!error <A must be real> bitget (1+1i, 1)
%!error <invalid class logical> bitget (true, 1)
%!error <A must be double or of class uint8> bitget (true, 1, "uint8")
%!error <A must be double or of class uint8> bitget (int8 (1), 1, "uint8")
%!error <A must be real> bitget (1+1i, [1 2 3])

## Test assumedtype parameter
%!assert (bitget (-29, 8:-1:1, "int8"), [1, 1, 1, 0, 0, 0, 1, 1])
%!assert (bitget (100, 8:-1:1, "uint8"), [0, 1, 1, 0, 0, 1, 0, 0])
%!assert (bitget (-5, 8:-1:1, "int8"), [1, 1, 1, 1, 1, 0, 1, 1])
%!assert (bitget (int8 (-1), 8, "int8"), int8 (1))
%!assert (bitget ([1; 2], [1, 2], "uint8"), eye (2))

%!assert (bitget (2^53 - 1, [1, 53]), [1, 1])
%!assert (bitget (flintmax, 54), 1)
%!assert (bitget (2^60, 61), 1)
%!assert (bitget (2^63, 64), 1)
%!assert (bitget (2.^(0:63)', 1:64), eye (64))
%!error <range of uint64> bitget (2^64, 1)
%!error <range of uint64> bitget (-1, 1)

## N (not just A) must be real.
%!error <N must be real> bitget (1, 1+1i)
*/

namespace
{
  template <typename array_type, typename native_type>
  struct bitset_op
  {
  public:

    using unsigned_type = std::make_unsigned_t<native_type>;

    typename array_type::element_type
    operator () (const typename array_type::element_type& a,
                 double n_val, double val) const
    {
      unsigned_type a_val =
        static_cast<unsigned_type> (static_cast<native_type> (a));

      int bit_pos = static_cast<int> (n_val) - 1;
      unsigned_type mask = static_cast<unsigned_type> (1) << bit_pos;

      unsigned_type result_val;
      if (val != 0)
        result_val = a_val | mask;
      else
        result_val = a_val & ~mask;

      return static_cast<native_type> (result_val);
    }
  };

  template <typename array_type, typename native_type>
  octave_value
  bitset_impl (const array_type& A, const NDArray& n, const NDArray& val)
  {
    validate_bit_positions<native_type> ("bitset", n);
    return broadcast_ternary_op (bitset_op<array_type, native_type> (),
                                 "bitset", A, n, val);
  }
}

DEFUN (bitset, args, ,
       doc: /* -*- texinfo -*-
@deftypefn  {} {@var{B} =} bitset (@var{A}, @var{n})
@deftypefnx {} {@var{B} =} bitset (@var{A}, @var{n}, @var{assumedtype})
@deftypefnx {} {@var{B} =} bitset (@var{A}, @var{n}, @var{val})
@deftypefnx {} {@var{B} =} bitset (@var{A}, @var{n}, @var{val}, @var{assumedtype})
Set or clear bit @var{n} of each integer in @var{A}.

Bit positions start at 1 for the least significant bit and extend to the width
of the integer type.  By default, double inputs use the @code{uint64} range and
allow bit positions from 1 through 64.  A zero @var{val} clears the bit and a
nonzero @var{val} sets it.  The default is 1.  @var{val} must be real and may
not contain NaN.  @var{A}, @var{n}, and @var{val} must have compatible sizes for
broadcasting.

The optional integer class @var{assumedtype} specifies the type used to
interpret @var{A} and its bit positions.  The result has the class of @var{A}.
Double results above @code{flintmax} may lose low bits through rounding.  For
example, @code{bitset (flintmax, 1)} returns @code{flintmax}.

Set a different bit in each element of the result.

@example
@group
x = bitset (1, 3:5)
  @xresult{} x = [ 5, 9, 17 ]
@end group

@group
dec2bin (x)
  @xresult{}
     00101
     01001
     10001
@end group
@end example

Clear one bit and set another.

@example
@group
x = bitset ([15 14], 1, [0 1])
  @xresult{} x = [ 14, 15 ]
@end group
@end example
@seealso{bitand, bitor, bitxor, bitget, bitcmp, bitshift, intmax, flintmax}
@end deftypefn */)
{
  int nargin = args.length ();

  if (nargin < 2 || nargin > 4)
    print_usage ();

  check_bitop_types ("bitset", args);

  if (args(0).iscomplex ())
    error ("bitset: A must be real");

  if (args(1).iscomplex ())
    error ("bitset: N must be real");

  octave_value retval;
  octave_value a_arg = args(0);
  octave_value n_arg = args(1);

  octave_value val_arg;
  std::string assumed_type = "";

  if (nargin == 2)
    val_arg = 1.0;
  else if (nargin == 3)
    {
      if (args(2).is_string ())
        {
          val_arg = 1.0;
          assumed_type = args(2).string_value ();
          validate_assumedtype (assumed_type, "bitset");
        }
      else
        val_arg = args(2);
    }
  else
    {
      val_arg = args(2);

      if (! args(3).is_string ())
        error ("bitset: ASSUMEDTYPE must be a string");

      assumed_type = args(3).string_value ();
      validate_assumedtype (assumed_type, "bitset");
    }

  if (val_arg.iscomplex ())
    error ("bitset: VAL must be real");

  std::string cname = a_arg.class_name ();

  a_arg = ensure_assumed_type ("bitset", a_arg, assumed_type);

  if (! assumed_type.empty ())
    cname = assumed_type;

  NDArray n = n_arg.xarray_value ("bitset: N must be a scalar or array");
  NDArray val = val_arg.xarray_value ("bitset: VAL must be a scalar or array");

  if (val.any_element_is_nan ())
    error ("bitset: VAL must not contain NaN");

  if (cname == "double")
    {
      NDArray A = a_arg.array_value ();
      validate_double_bit_range ("bitset", A);
      retval = bitset_impl<NDArray, uint64_t> (A, n, val);
    }
  else if (cname == "uint8")
    retval = bitset_impl<uint8NDArray, std::uint8_t> (a_arg.uint8_array_value (), n, val);
  else if (cname == "uint16")
    retval = bitset_impl<uint16NDArray, std::uint16_t> (a_arg.uint16_array_value (), n, val);
  else if (cname == "uint32")
    retval = bitset_impl<uint32NDArray, std::uint32_t> (a_arg.uint32_array_value (), n, val);
  else if (cname == "uint64")
    retval = bitset_impl<uint64NDArray, std::uint64_t> (a_arg.uint64_array_value (), n, val);
  else if (cname == "int8")
    retval = bitset_impl<int8NDArray, std::int8_t> (a_arg.int8_array_value (), n, val);
  else if (cname == "int16")
    retval = bitset_impl<int16NDArray, std::int16_t> (a_arg.int16_array_value (), n, val);
  else if (cname == "int32")
    retval = bitset_impl<int32NDArray, std::int32_t> (a_arg.int32_array_value (), n, val);
  else if (cname == "int64")
    retval = bitset_impl<int64NDArray, std::int64_t> (a_arg.int64_array_value (), n, val);
  else
    error ("bitset: invalid class %s", cname.c_str ());

  return bitop_result (retval, args(0));
}

/*
%!assert (bitset ([0, 10], [3, 3]), [4, 14])

## Test broadcasting
%!assert (bitset (uint8 ([0, 0, 0]), [1; 2; 3]), ...
%!        uint8 ([1, 1, 1; 2, 2, 2; 4, 4, 4]))
%!assert (bitset (uint8 (0), [1; 2; 3], [1; 0; 1]), uint8 ([1; 0; 4]))

%!test
%! pfx = {"", "u"};
%! for i = 1:2
%!   for prec = [8, 16, 32, 64]
%!     fcn = str2func (sprintf ("%sint%d", pfx{i}, prec));
%!     assert (bitset (fcn ([0, 10]), [3, 3]), fcn ([4, 14]));
%!   endfor
%! endfor

%!assert <*36458> (bitset (uint8 ([1, 2; 3 4]), 1, [0 1; 0 1]),
%!                 uint8 ([0, 3; 2 5]))

%!assert (bitset (1:5, 1), [1, 3, 3, 5, 5])
%!assert (bitset (1:5, 1, [1, 1, 1, 1, 1]), [1, 3, 3, 5, 5])
%!assert <*54110> (bitset (1:5, 1, 1), [1, 3, 3, 5, 5])
%!assert (bitset (1:5, 1, [1, 1, 1, 1, 0]), [1, 3, 3, 5, 4])

%!error <Invalid call> bitset ()
%!error <Invalid call> bitset (1)
%!error <single precision.*argument 1> bitset (single ([0, 10]), 3)
%!error <single precision.*argument 1> bitset (single (1), 1, "uint8")
%!error <single precision.*argument 2> bitset (0, single (1))
%!error <single precision.*argument 3> bitset (0, 1, single (1), "uint8")
%!error <invalid class> bitset ("char", 1)
%!error <N must be in the range> bitset (0, 0)
%!error <N must be in the range> bitset (0, 100)
%!error <A must be real> bitset (1+1i, 1)
%!error <invalid class logical> bitset (true, 1)
%!error <A must be double or of class uint8> bitset (true, 1, "uint8")
%!error <A must be double or of class uint8> bitset (int8 (1), 1, "uint8")
%!error <A must be real> bitset (1+1i, [1 2 3])

## Test assumedtype parameter
%!assert (bitset (0, 4, 1, "int8"), 8)
%!assert (bitset (-29, [1 2], [1 0], "int8"), [-29, -31])
%!assert (bitset (5, 1, 0, "int8"), 4)
%!assert (bitset (4, 3, 1, "int8"), 4)
%!assert (bitset (75, 5, "int8"), 91)
%!assert (bitset (uint8 (0), 8, "uint8"), uint8 (128))
%!assert (bitset (0, [1; 2], [0, 1], "uint8"), [0, 1; 0, 2])
%!assert (bitset ([], 1), [])
%!test
%! ## Each operand expands along a different dimension.
%! a = uint8 ([0; 4]);
%! n = [1, 2, 3];
%! v = reshape ([1, 0], 1, 1, 2);
%! expected = cat (3, [1, 2, 4; 5, 6, 4], [0, 0, 0; 4, 4, 0]);
%! assert (bitset (a, n, v), uint8 (expected));
%! assert (bitget (a, reshape (n, 1, 1, 3)),
%!         reshape (uint8 ([0, 0, 0; 0, 0, 1]), 2, 1, 3));
%!assert (bitset (0, 1, [-1, 0, 2]), [1, 0, 1])
%!error <VAL must not contain NaN> bitset (0, 1, NaN)
%!error <VAL must not contain NaN> bitset (uint8 ([1; 2]), 1, [1, NaN])
%!error <VAL must not contain NaN> bitset (0, 1, NaN, "uint8")

%!assert (bitset (2^53 - 2, 1), 2^53 - 1)
%!assert (bitset (flintmax, 1), flintmax)
%!assert (bitset (0, 64), 2^63)
%!assert (bitset (0, 1:64), 2.^(0:63))
%!assert (bitset (2^63, 64, 0), 0)
%!error <N must be in the range \[1,64\]> bitset (0, 65)
%!error <N must be in the range \[1,8\]> bitset (0, 9, "uint8")
%!error <range of uint64> bitset (2^64, 1)
%!error <range of uint64> bitset (-1, 1)

## N and VAL (not just A) must be real.
%!error <N must be real> bitset (1, 1+1i)
%!error <VAL must be real> bitset (1, 1, 1+1i)
*/

DEFUN (sizemax, args, ,
       doc: /* -*- texinfo -*-
@deftypefn {} {@var{max_numel} =} sizemax ()
Return the largest value allowed for the size of an array.

If Octave is compiled with 64-bit indexing, the result is of class int64,
otherwise it is of class int32.  The maximum array size is slightly smaller
than the maximum value allowable for the relevant class as reported by
@code{intmax}.
@seealso{intmax}
@end deftypefn */)
{
  if (args.length () != 0)
    print_usage ();

  return octave_value (octave_int<octave_idx_type> (dim_vector::dim_max ()));
}

/*
%!assert (sizemax () >= (intmax ("int32") - 1))

%!error sizemax (0)
*/

OCTAVE_END_NAMESPACE(octave)
