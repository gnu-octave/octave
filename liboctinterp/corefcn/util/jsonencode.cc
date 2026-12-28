////////////////////////////////////////////////////////////////////////
//
// Copyright (C) 2020-2026 The Octave Project Developers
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

#include <algorithm>
#include <vector>

#include "builtin-defun-decls.h"
#include "defun.h"
#include "error.h"
#include "errwarn.h"
#include "interpreter-private.h"
#include "interpreter.h"
#include "oct-string.h"
#include "ov-classdef.h"
#include "ovl.h"
#include "symtab.h"
#include "unwind-prot.h"

#if defined (HAVE_RAPIDJSON)
#  include <rapidjson/stringbuffer.h>
#  include <rapidjson/writer.h>
#  if defined (HAVE_RAPIDJSON_PRETTYWRITER)
#    include <rapidjson/prettywriter.h>
#  endif
#endif

#if defined (HAVE_RAPIDJSON)

//! The options of jsonencode.

struct jsonencode_options
{
  //! Convert @c Inf and @c NaN to @c null.
  bool ConvertInfAndNaN = true;

  //! Write indentations and line feeds.
  bool PrettyPrint = false;
};

//! The classdef objects being encoded, outermost first.  All active calls of
//! jsonencode share them, because a method of an object can call it again.

static std::vector<const octave::cdef_object_rep *> active_objects;

template <typename T> void
encode (T& writer, const octave_value& obj, const jsonencode_options& options,
        bool call_method = true);

//! Encodes a scalar Octave value into a numerical JSON value.
//!
//! @param writer RapidJSON's writer that is responsible for generating JSON.
//! @param obj scalar Octave value.
//! @param ConvertInfAndNaN @c bool that converts @c Inf and @c NaN to @c null.
//!
//! @b Example:
//!
//! @code{.cc}
//! octave_value obj (7);
//! encode_numeric (writer, obj, true);
//! @endcode

template <typename T> void
encode_numeric (T& writer, const octave_value& obj,
                const bool& ConvertInfAndNaN)
{
  if (obj.isfloat ())
    {
      double value = obj.scalar_value ();

      // Write floating point numbers which are actually integers without a
      // decimal point, provided that they fit in a 64-bit integer.
      // FIXME: If value > 999999, MATLAB will encode it in scientific
      // notation, but rapidJSON will output all digits.
      constexpr double limit = 9223372036854775808.0;  // 2^63

      if (trunc (value) == value && value >= -limit && value < limit)
        writer.Int64 (static_cast<int64_t> (value));
      // Possibly write NULL for non-finite values (-Inf, Inf, NaN, NA)
      else if (ConvertInfAndNaN && ! octave::math::isfinite (value))
        writer.Null ();
      else
        writer.Double (value);
    }
  else if (obj.isinteger ())
    {
      if (obj.is_uint64_type ())
        {
          uint64_t value = obj.uint64_scalar_value ().value ();
          writer.Uint64 (value);
        }
      else
        {
          // Write all other integers as 64-bit values and let RapidJSON
          // determine number of digits to keep.
          int64_t value = obj.int64_scalar_value ().value ();
          writer.Int64 (value);
        }
    }
  else if (obj.is_bool_scalar ())
    writer.Bool (obj.bool_value ());
  else
    error ("jsonencode: unsupported type");
}

//! Encodes character vectors and arrays into JSON strings.
//!
//! @param writer RapidJSON's writer that is responsible for generating JSON.
//! @param obj character vectors or character arrays.
//! @param original_dims The original dimensions of the array being encoded.
//! @param level The level of recursion for the function.
//!
//! @b Example:
//!
//! @code{.cc}
//! octave_value obj ("foo");
//! encode_string (writer, obj, true);
//! @endcode

template <typename T> void
encode_string (T& writer, const octave_value& obj,
               const dim_vector& original_dims, int level = 0)
{
  charNDArray array = obj.char_array_value ();

  if (array.isempty ())
    writer.String ("");
  else if (array.isvector ())
    {
      // Handle the special case where the input is a vector with more than
      // 2 dimensions (e.g., cat (8, ['a'], ['c'])).  In this case, we don't
      // split the inner vectors of the input; we merge them into one.
      if (level == 0)
        {
          std::string char_vector = "";
          for (octave_idx_type i = 0; i < array.numel (); ++i)
            char_vector += array(i);
          writer.String (char_vector.c_str ());
        }
      else
        for (octave_idx_type i = 0; i < array.numel () / original_dims(1); ++i)
          {
            std::string char_vector = "";
            for (octave_idx_type k = 0; k < original_dims(1); ++k)
              char_vector += array(i * original_dims(1) + k);
            writer.String (char_vector.c_str ());
          }
    }
  else
    {
      octave_idx_type idx;
      octave_idx_type ndims = array.ndims ();
      dim_vector dims = array.dims ();

      // In this case, we already have a vector.  So, we transform it to 2-D
      // vector in order to be detected by "isvector" in the recursive call
      if (dims.num_ones () == ndims - 1)
        {
          // Handle the special case when the input is a vector with more than
          // 2 dimensions (e.g., cat (8, ['a'], ['c'])).  In this case, we
          // don't add dimension brackets and treat it as if it is a vector
          if (level != 0)
            // Place an opening and a closing bracket (represents a dimension)
            // for every dimension that equals 1 until we reach the 2-D vector
            for (int i = level; i < ndims - 1; ++i)
              writer.StartArray ();

          encode_string (writer, array.as_row (), original_dims, level);

          if (level != 0)
            for (int i = level; i < ndims - 1; ++i)
              writer.EndArray ();
        }
      else
        {
          // We place an opening and a closing bracket for each dimension
          // that equals 1 to preserve the number of dimensions when decoding
          // the array after encoding it.
          if (original_dims(level) == 1 && level != 1)
            {
              writer.StartArray ();
              encode_string (writer, array, original_dims, level + 1);
              writer.EndArray ();
            }
          else
            {
              // The second dimension contains the number of the chars in
              // the char vector.  We want to treat them as a one object,
              // so we replace it with 1
              dims(1) = 1;

              for (idx = 0; idx < ndims; ++idx)
                if (dims(idx) != 1)
                  break;
              // Create the dimensions that will be used to call "num2cell"
              // We called "num2cell" to divide the array to smaller sub-arrays
              // in order to encode it recursively.
              // The recursive encoding is necessary to support encoding of
              // higher-dimensional arrays.
              RowVector conversion_dims;
              conversion_dims.resize (ndims - 1);
              for (octave_idx_type i = 0; i < idx; ++i)
                conversion_dims(i) = i + 1;
              for (octave_idx_type i = idx ; i < ndims - 1; ++i)
                conversion_dims(i) = i + 2;

              octave_value_list args (obj);
              args.append (conversion_dims);

              Cell sub_arrays = octave::Fnum2cell (args)(0).cell_value ();

              writer.StartArray ();

              for (octave_idx_type i = 0; i < sub_arrays.numel (); ++i)
                encode_string (writer, sub_arrays(i), original_dims,
                               level + 1);

              writer.EndArray ();
            }
        }
    }
}

//! Encodes a struct Octave value into a JSON object or a JSON array depending
//! on the type of the struct (scalar struct or struct array.)
//!
//! @param writer RapidJSON's writer that is responsible for generating JSON.
//! @param obj struct Octave value.
//! @param options The options of jsonencode.
//!
//! @b Example:
//!
//! @code{.cc}
//! octave_value obj (octave_map ());
//! encode_struct (writer, obj, options);
//! @endcode

template <typename T> void
encode_struct (T& writer, const octave_value& obj,
               const jsonencode_options& options)
{
  octave_map struct_array = obj.map_value ();
  octave_idx_type numel = struct_array.numel ();
  bool is_array = (numel != 1);
  string_vector keys = struct_array.keys ();

  if (is_array)
    writer.StartArray ();

  for (octave_idx_type i = 0; i < numel; ++i)
    {
      writer.StartObject ();
      for (octave_idx_type k = 0; k < keys.numel (); ++k)
        {
          writer.Key (keys(k).c_str ());
          encode (writer, struct_array(i).getfield (keys(k)), options);
        }
      writer.EndObject ();
    }

  if (is_array)
    writer.EndArray ();
}

//! Encodes a Cell Octave value into a JSON array
//!
//! @param writer RapidJSON's writer that is responsible for generating JSON.
//! @param obj Cell Octave value.
//! @param options The options of jsonencode.
//!
//! @b Example:
//!
//! @code{.cc}
//! octave_value obj (cell ());
//! encode_cell (writer, obj, options);
//! @endcode

template <typename T> void
encode_cell (T& writer, const octave_value& obj,
             const jsonencode_options& options)
{
  Cell cell = obj.cell_value ();

  writer.StartArray ();

  for (octave_idx_type i = 0; i < cell.numel (); ++i)
    encode (writer, cell(i), options);

  writer.EndArray ();
}

//! Encodes a numeric or logical Octave array into a JSON array
//!
//! @param writer RapidJSON's writer that is responsible for generating JSON.
//! @param obj numeric or logical Octave array.
//! @param ConvertInfAndNaN @c bool that converts @c Inf and @c NaN to @c null.
//! @param original_dims The original dimensions of the array being encoded.
//! @param level The level of recursion for the function.
//! @param is_logical optional @c bool that indicates if the array is logical.
//!
//! @b Example:
//!
//! @code{.cc}
//! octave_value obj (NDArray ());
//! encode_array (writer, obj,true);
//! @endcode

template <typename T> void
encode_array (T& writer, const octave_value& obj, const bool& ConvertInfAndNaN,
              const dim_vector& original_dims, int level = 0,
              bool is_logical = false)
{
  // Complex scalars are encoded by this function as well.
  if (obj.iscomplex ())
    error ("jsonencode: complex numbers are not supported");

  // A double cannot hold every 64-bit integer.
  octave_value array;
  if (obj.is_int64_type ())
    array = obj.int64_array_value ();
  else if (obj.is_uint64_type ())
    array = obj.uint64_array_value ();
  else
    array = obj.array_value ();

  // is_logical is assigned at level 0.  I think this is better than changing
  // many places in the code, and it makes the function more modular.
  if (level == 0)
    is_logical = obj.islogical ();

  if (array.isempty ())
    {
      writer.StartArray ();
      writer.EndArray ();
    }
  else if (array.dims ().isvector ())
    {
      writer.StartArray ();
      for (octave_idx_type i = 0; i < array.numel (); ++i)
        {
          octave_value elt = array.fast_elem_extract (i);

          if (is_logical)
            writer.Bool (elt.bool_value ());
          else
            encode_numeric (writer, elt, ConvertInfAndNaN);
        }
      writer.EndArray ();
    }
  else
    {
      octave_idx_type idx;
      octave_idx_type ndims = array.ndims ();
      const dim_vector& dims = array.dims ();

      // In this case, we already have a vector.  So, we transform it to 2-D
      // vector in order to be detected by "isvector" in the recursive call
      if (dims.num_ones () == ndims - 1)
        {
          // Handle the special case when the input is a vector with more than
          // 2 dimensions (e.g., ones ([1 1 1 1 1 6])).  In this case, we don't
          // add dimension brackets and treat it as if it is a vector
          if (level != 0)
            // Place an opening and a closing bracket (represents a dimension)
            // for every dimension that equals 1 till we reach the 2-D vector
            for (int i = level; i < ndims - 1; ++i)
              writer.StartArray ();

          encode_array (writer, array.reshape (dim_vector (1, array.numel ())),
                        ConvertInfAndNaN, original_dims, level + 1, is_logical);

          if (level != 0)
            for (int i = level; i < ndims - 1; ++i)
              writer.EndArray ();
        }
      else
        {
          // We place an opening and a closing bracket for each dimension
          // that equals 1 to preserve the number of dimensions when decoding
          // the array after encoding it.
          if (original_dims (level) == 1)
            {
              writer.StartArray ();
              encode_array (writer, array, ConvertInfAndNaN,
                            original_dims, level + 1, is_logical);
              writer.EndArray ();
            }
          else
            {
              for (idx = 0; idx < ndims; ++idx)
                if (dims(idx) != 1)
                  break;

              // Create the dimensions that will be used to call "num2cell"
              // We called "num2cell" to divide the array to smaller sub-arrays
              // in order to encode it recursively.
              // The recursive encoding is necessary to support encoding of
              // higher-dimensional arrays.
              RowVector conversion_dims;
              conversion_dims.resize (ndims - 1);
              for (octave_idx_type i = 0; i < idx; ++i)
                conversion_dims(i) = i + 1;
              for (octave_idx_type i = idx ; i < ndims - 1; ++i)
                conversion_dims(i) = i + 2;

              octave_value_list args (obj);
              args.append (conversion_dims);

              Cell sub_arrays = octave::Fnum2cell (args)(0).cell_value ();

              writer.StartArray ();

              for (octave_idx_type i = 0; i < sub_arrays.numel (); ++i)
                encode_array (writer, sub_arrays(i), ConvertInfAndNaN,
                              original_dims, level + 1, is_logical);

              writer.EndArray ();
            }
        }
    }
}

//! Encodes a scalar classdef object: a member of an enumeration class into a
//! JSON string with its name, a @c containers.Map object into a JSON object
//! with its keys and values, and any other object into a JSON object with the
//! properties that can be read publicly and are not hidden.
//!
//! @param writer RapidJSON's writer that is responsible for generating JSON.
//! @param obj scalar classdef object.
//! @param options The options of jsonencode.

template <typename T> void
encode_scalar_object (T& writer, const octave::cdef_object& obj,
                      const jsonencode_options& options)
{
  // Each object nested in another one adds several frames to the C++ stack.
  static const int max_nesting = 1000;

  octave::cdef_class cls = obj.get_class ();

  if (cls.is_enumeration ())
    {
      writer.String (obj.enum_member_name ().c_str ());
      return;
    }

  // Only a handle object can contain itself.  A get method that creates an
  // object on each call can still nest them without an end.
  if (obj.is_handle_object ()
      && std::ranges::find (active_objects, obj.get_rep ())
         != active_objects.end ())
    error ("jsonencode: object of class '%s' contains itself",
           cls.get_name ().c_str ());

  if (active_objects.size () >= max_nesting)
    error ("jsonencode: more than %d nested objects", max_nesting);

  active_objects.push_back (obj.get_rep ());
  octave::unwind_action pop_object ([] () { active_objects.pop_back (); });

  if (cls.get_name () == "containers.Map")
    {
      if (cls.find_property ("KeyType").get_value (obj, false).string_value ()
          != "char")
        error ("jsonencode: keys of a containers.Map object must be character vectors");

      encode_struct (writer, cls.find_property ("map").get_value (obj, false),
                     options);
    }
  else
    {
      writer.StartObject ();

      constexpr auto mode = octave::cdef_class::member_mode::all_visible;

      for (const auto& [key, prop] : cls.get_property_map (mode))
        {
          // This mode leaves out private and hidden properties only.
          octave_value access = prop.get ("GetAccess");

          if (! access.is_string () || access.string_value () != "public")
            continue;

          writer.Key (key.second.c_str ());
          encode (writer, prop.get_value (obj, false), options);
        }

      writer.EndObject ();
    }
}

//! Encodes one dimension of a classdef object array, and recursively the
//! dimensions after it, into nested JSON arrays.
//!
//! @param writer RapidJSON's writer that is responsible for generating JSON.
//! @param array classdef object array.
//! @param options The options of jsonencode.
//! @param dim The dimension to encode.
//! @param offset The index of the first element to encode.
//! @param stride The distance between two elements along the dimension.

template <typename T> void
encode_object_array (T& writer, const Array<octave::cdef_object>& array,
                     const jsonencode_options& options, int dim = 0,
                     octave_idx_type offset = 0, octave_idx_type stride = 1)
{
  writer.StartArray ();

  for (octave_idx_type i = 0; i < array.dims ()(dim); ++i)
    {
      if (dim == array.ndims () - 1)
        encode_scalar_object (writer, array(offset + i * stride), options);
      else
        encode_object_array (writer, array, options, dim + 1,
                             offset + i * stride,
                             stride * array.dims ()(dim));
    }

  writer.EndArray ();
}

//! Encodes an object of any class.  If the class has a @c jsonencode method,
//! the text that the method returns is written as it is.
//!
//! @param writer RapidJSON's writer that is responsible for generating JSON.
//! @param obj classdef object, classdef object array, or old-style object.
//! @param options The options of jsonencode.
//! @param call_method Whether to call the method of the class.  It is false for
//! the argument of jsonencode itself, because the method was not called for it,
//! or is the caller.

template <typename T> void
encode_object (T& writer, const octave_value& obj,
               const jsonencode_options& options, bool call_method)
{
  octave::interpreter& interp = octave::__get_interpreter__ ();

  octave_value method;

  if (call_method)
    method = interp.get_symbol_table ().find_method ("jsonencode",
                                                     obj.class_name ());

  if (method.is_defined ())
    {
      octave_value_list result
        = interp.feval (method,
                        ovl (obj, "PrettyPrint", options.PrettyPrint,
                             "ConvertInfAndNaN", options.ConvertInfAndNaN), 1);

      if (result.empty () || ! result(0).is_string ()
          || result(0).rows () != 1 || result(0).isempty ())
        error ("jsonencode: method of class '%s' must return a character vector",
               obj.class_name ().c_str ());

      std::string text = result(0).string_value ();

      // RapidJSON aborts at a null character.
      if (text.find ('\0') != std::string::npos)
        error ("jsonencode: method of class '%s' returned a null character",
               obj.class_name ().c_str ());

      writer.RawValue (text.data (), text.length (), rapidjson::kObjectType);
    }
  else if (! obj.is_classdef_object ())
    {
      // Old-style objects, whose fields are all private.
      encode_struct (writer, obj, options);
    }
  else
    {
      octave::cdef_object cdef_obj
        = obj.classdef_object_value ()->get_object ();

      if (! cdef_obj.is_array ())
        encode_scalar_object (writer, cdef_obj, options);
      else
        {
          Array<octave::cdef_object> array = cdef_obj.array_value ();

          // As for numeric arrays, a vector along any dimension is one JSON
          // array, and so is an empty array.
          if (array.isempty ()
              || array.dims ().num_ones () == array.ndims () - 1)
            array = array.as_row ();

          if (array.rows () == 1 && array.ndims () == 2)
            encode_object_array (writer, array, options, 1);
          else
            encode_object_array (writer, array, options);
        }
    }
}

//! Encodes any Octave object.  This function only serves as an interface
//! by choosing which function to call from the previous functions.
//!
//! @param writer RapidJSON's writer that is responsible for generating JSON.
//! @param obj any @ref octave_value that is supported.
//! @param options The options of jsonencode.
//! @param call_method Whether to call the @c jsonencode method of an object.
//!
//! @b Example:
//!
//! @code{.cc}
//! octave_value obj (true);
//! encode (writer, obj, options);
//! @endcode

template <typename T> void
encode (T& writer, const octave_value& obj, const jsonencode_options& options,
        bool call_method)
{
  // A member of an enumeration class may also be numeric.
  if (obj.isobject ())
    encode_object (writer, obj, options, call_method);
  else if (obj.is_real_scalar ())
    // Numeric scalars.
    encode_numeric (writer, obj, options.ConvertInfAndNaN);
  else if (obj.isnumeric () || obj.islogical ())
    // Numeric and logical arrays.
    encode_array (writer, obj, options.ConvertInfAndNaN, obj.dims ());
  else if (obj.is_string ())
    encode_string (writer, obj, obj.dims ());
  else if (obj.isstruct ())
    encode_struct (writer, obj, options);
  else if (obj.iscell ())
    encode_cell (writer, obj, options);
  else
    error ("jsonencode: unsupported type");
}

#endif

OCTAVE_BEGIN_NAMESPACE(octave)

DEFUN (jsonencode, args, ,
       doc: /* -*- texinfo -*-
@deftypefn  {} {@var{JSON_txt} =} jsonencode (@var{object})
@deftypefnx {} {@var{JSON_txt} =} jsonencode (@dots{}, "ConvertInfAndNaN", @var{TF})
@deftypefnx {} {@var{JSON_txt} =} jsonencode (@dots{}, "PrettyPrint", @var{TF})

Encode Octave data types into JSON text.

The input @var{object} is an Octave variable to encode.

The output @var{JSON_txt} is the JSON text that contains the result of encoding
@var{object}.

If the value of the option @qcode{"ConvertInfAndNaN"} is true then @code{NaN},
@code{NA}, @code{-Inf}, and @code{Inf} values will be converted to
@qcode{"null"} in the output.  If it is false then they will remain as their
original values.  The default value for this option is true.

If the value of the option @qcode{"PrettyPrint"} is true, the output text will
have indentations and line feeds.  If it is false, the output will be condensed
and written without whitespace.  The default value for this option is false.

Programming Notes:

@itemize @bullet
@item
Complex numbers are not supported.

@item
A classdef object is encoded by those of its properties that can be read
publicly and are not hidden.  If its class has a method @code{jsonencode}, that
method is called instead, also for an object in a cell array, a struct, or a
property of another object.  There, it is called with the object, followed by
the options @qcode{"PrettyPrint"} and @qcode{"ConvertInfAndNaN"} and their
values.  It must return a character vector with JSON text, which is used as it
is.  An object that contains itself, and more than 1000 nested objects, raise an
error.

@item
An object of an old-style class is encoded by all of its fields, or by the
method @code{jsonencode} of its class.

@item
The keys of a @code{containers.Map} object must be character vectors.

@item
To preserve escape characters (e.g., @qcode{"@backslashchar{}n"}), use
single-quoted strings.

@item
Every character after the null character (@qcode{"@backslashchar{}0"}) in a
double-quoted string will be dropped during encoding.

@item
Encoding and decoding an array is not guaranteed to preserve the dimensions
of the array.  In particular, row vectors will be reshaped to column vectors.

@item
Encoding and decoding is not guaranteed to preserve the Octave data type
because JSON supports fewer data types than Octave.  For example, if you
encode an @code{int8} and then decode it, you will get a @code{double}.
@end itemize

This table shows the conversions from Octave data types to JSON data types:

@multitable @columnfractions 0.50 0.50
@headitem Octave data type @tab JSON data type
@item logical scalar @tab Boolean
@item logical vector @tab Array of Boolean, reshaped to row vector
@item logical array  @tab nested Array of Boolean
@item numeric scalar @tab Number
@item numeric vector @tab Array of Number, reshaped to row vector
@item numeric array  @tab nested Array of Number
@item @code{NaN}, @code{NA}, @code{Inf}, @code{-Inf}@*
when @qcode{"ConvertInfAndNaN" = true} @tab @qcode{"null"}
@item @code{NaN}, @code{NA}, @code{Inf}, @code{-Inf}@*
when @qcode{"ConvertInfAndNaN" = false} @tab @qcode{"NaN"}, @qcode{"NaN"},
@qcode{"Infinity"}, @qcode{"-Infinity"}
@item empty array    @tab @qcode{"[]"}
@item character vector @tab String
@item character array @tab Array of String
@item empty character array @tab @qcode{""}
@item cell scalar @tab Array
@item cell vector @tab Array, reshaped to row vector
@item cell array @tab Array, flattened to row vector
@item struct scalar @tab Object
@item struct vector @tab Array of Object, reshaped to row vector
@item struct array  @tab nested Array of Object
@item classdef object @tab Object
@item classdef object vector @tab Array of Object
@item classdef object array @tab nested Array of Object
@item enumeration member @tab String
@item @code{containers.Map} object @tab Object
@end multitable

Examples:

@smallexample
@group
jsonencode ([1, NaN; 3, 4])
@xresult{} [[1,null],[3,4]]
@end group

@group
jsonencode ([1, NaN; 3, 4], "ConvertInfAndNaN", false)
@xresult{} [[1,NaN],[3,4]]
@end group

@group
## Escape characters inside a single-quoted string
jsonencode ('\0\a\b\t\n\v\f\r')
@xresult{} "\\0\\a\\b\\t\\n\\v\\f\\r"
@end group

@group
## Escape characters inside a double-quoted string
jsonencode ("\a\b\t\n\v\f\r")
@xresult{} "\u0007\b\t\n\u000B\f\r"
@end group

@group
jsonencode ([true; false], "PrettyPrint", true)
@xresult{} ans = [
     true,
     false
   ]
@end group

@group
jsonencode (['foo', 'bar'; 'foo', 'bar'])
@xresult{} ["foobar","foobar"]
@end group

@group
jsonencode (struct ('a', Inf, 'b', [], 'c', struct ()))
@xresult{} @{"a":null,"b":[],"c":@{@}@}
@end group

@group
jsonencode (struct ('structarray', struct ('a', @{1; 3@}, 'b', @{2; 4@})))
@xresult{} @{"structarray":[@{"a":1,"b":2@},@{"a":3,"b":4@}]@}
@end group

@group
jsonencode (@{'foo'; 'bar'; @{'foo'; 'bar'@}@})
@xresult{} ["foo","bar",["foo","bar"]]
@end group

@group
jsonencode (containers.Map(@{'foo'; 'bar'; 'baz'@}, [1, 2, 3]))
@xresult{} @{"bar":2,"baz":3,"foo":1@}
@end group
@end smallexample

@seealso{jsondecode}
@end deftypefn */)
{
#if defined (HAVE_RAPIDJSON)

  int nargin = args.length ();
  // jsonencode has two options 'ConvertInfAndNaN' and 'PrettyPrint'
  if (nargin != 1 && nargin != 3 && nargin != 5)
    print_usage ();

  // Initialize options with their default values
  jsonencode_options options;

  for (octave_idx_type i = 1; i < nargin; ++i)
    {
      if (! args(i).is_string ())
        error ("jsonencode: option must be a string");
      if (! args(i+1).is_bool_scalar ())
        error ("jsonencode: option value must be a logical scalar");

      std::string option_name = args(i++).string_value ();
      if (string::strcmpi (option_name, "ConvertInfAndNaN"))
        options.ConvertInfAndNaN = args(i).bool_value ();
      else if (string::strcmpi (option_name, "PrettyPrint"))
        options.PrettyPrint = args(i).bool_value ();
      else
        error ("jsonencode: "
               R"(Valid options are "ConvertInfAndNaN" and "PrettyPrint")");
    }

# if ! defined (HAVE_RAPIDJSON_PRETTYWRITER)
  if (options.PrettyPrint)
    {
      warn_disabled_feature ("jsonencode",
                             R"(the "PrettyPrint" option of RapidJSON)");
      options.PrettyPrint = false;
    }
# endif

  rapidjson::StringBuffer json;
  if (options.PrettyPrint)
    {
# if defined (HAVE_RAPIDJSON_PRETTYWRITER)
      rapidjson::PrettyWriter<rapidjson::StringBuffer, rapidjson::UTF8<>,
                rapidjson::UTF8<>, rapidjson::CrtAllocator,
                rapidjson::kWriteNanAndInfFlag> writer (json);
      writer.SetIndent (' ', 2);
      encode (writer, args(0), options, false);
# endif
    }
  else
    {
      rapidjson::Writer<rapidjson::StringBuffer, rapidjson::UTF8<>,
                rapidjson::UTF8<>, rapidjson::CrtAllocator,
                rapidjson::kWriteNanAndInfFlag> writer (json);
      encode (writer, args(0), options, false);
    }

  return octave_value (json.GetString ());

#else

  octave_unused_parameter (args);

  err_disabled_feature ("jsonencode", "JSON encoding through RapidJSON");

#endif
}

/*
Functional BIST tests are located in test/json/jsonencode_BIST.tst

## Input validation tests
%!testif HAVE_RAPIDJSON
%! fail ("jsonencode ()");
%! fail ("jsonencode (1, 2)");
%! fail ("jsonencode (1, 2, 3, 4)");
%! fail ("jsonencode (1, 2, 3, 4, 5, 6)");
%! fail ("jsonencode (1, 2, true)", "option must be a string");
%! fail ("jsonencode (1, 'string', ones (2,2))", ...
%!       "option value must be a logical scalar");
%! fail ("jsonencode (1, 'foobar', true)", ...
%!       'Valid options are "ConvertInfAndNaN"');

%!testif HAVE_RAPIDJSON; ! __have_feature__ ("RAPIDJSON_PRETTYWRITER")
%! fail ("jsonencode (1, 'PrettyPrint', true)", ...
%!       "warning", 'the "PrettyPrint" option of RapidJSON was unavailable');

*/

OCTAVE_END_NAMESPACE(octave)
