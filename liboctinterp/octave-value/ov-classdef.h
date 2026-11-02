////////////////////////////////////////////////////////////////////////
//
// Copyright (C) 2012-2026 The Octave Project Developers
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

#if ! defined (octave_classdef_h)
#define octave_classdef_h 1

#include "octave-config.h"

#include <string>

#include "cdef-object.h"
#include "ov-base.h"
#include "ov-fcn.h"

OCTAVE_BEGIN_NAMESPACE(octave)

class cdef_object;
class interpreter;
class tree_evaluator;
class type_info;

OCTAVE_END_NAMESPACE(octave)

class octave_classdef : public octave_base_value
{
public:

  octave_classdef ()
    : octave_base_value (), m_object () { }

  octave_classdef (const octave::cdef_object& obj)
    : octave_base_value (), m_object (obj) { }

  octave_classdef (const Array<octave::cdef_object>& arr)
    : octave_base_value (), m_object (arr)
  { }

  OCTAVE_DISABLE_COPY_MOVE (octave_classdef)

  ~octave_classdef () = default;

  octave_base_value * clone () const
  {
    return new octave_classdef (m_object.clone ());
  }

  octave_base_value * empty_clone () const
  {
    return new octave_classdef (m_object.empty_clone ());
  }

  octave_classdef * classdef_object_value (bool = false) { return this; }

  octave::cdef_object get_object () const { return m_object; }

  octave::cdef_object& get_object_ref () { return m_object; }

  bool is_defined () const { return true; }

  bool isstruct () const { return false; }

  bool isobject () const { return true; }

  bool is_classdef_object () const { return true; }

  //! Compare classdef objects by the values of their stored properties.
  //!
  //! Objects of the same class and dimensions are compared through their stored
  //! instance properties, or the values that the get methods of the properties
  //! return; Dependent, Abstract, and Constant properties are excluded.
  //! Corresponding property values of all operands are compared together.
  //! Property comparisons are skipped when all corresponding elements refer to
  //! the same handle object.  Otherwise, repeated handles retain their
  //! positions in the argument list passed to nested overloads.
  //! Metaclass objects are compared by identity.  Enumeration members are
  //! compared by name here.  octave_value::isequal handles classes derived
  //! from built-in types before dispatching to the first operand.

  OCTINTERP_API bool
  isequal (const octave_value_list& others, bool nan_equal,
           int max_recursion_depth) const;

  OCTINTERP_API void print (std::ostream& os, bool pr_as_read_syntax = false);

  OCTINTERP_API void
  print_raw (std::ostream& os, bool pr_as_read_syntax = false) const;

  OCTINTERP_API bool
  print_name_tag (std::ostream& os, const std::string& name) const;

  OCTINTERP_API void short_disp (std::ostream& os) const;

  //! True for a member, or an array of members, of an enumeration class.
  OCTINTERP_API bool is_enum_value () const;

  //! The values of a member, or of an array of members, of an enumeration
  //! class derived from a built-in class, as an array of that class, or an
  //! undefined value for any other object.
  OCTINTERP_API octave_value builtin_value () const;

  // Such members behave as their values in built-in functions.  Any other
  // object answers as before.

  OCTINTERP_API builtin_type_t builtin_type () const;

  bool isnumeric () const { return btyp_isnumeric (builtin_type ()); }
  bool isinteger () const { return btyp_isinteger (builtin_type ()); }
  bool isfloat () const { return btyp_isfloat (builtin_type ()); }
  bool islogical () const { return builtin_type () == btyp_bool; }
  bool isreal () const { return builtin_type () != btyp_unknown; }

  bool is_double_type () const { return builtin_type () == btyp_double; }
  bool is_single_type () const { return builtin_type () == btyp_float; }
  bool is_int8_type () const { return builtin_type () == btyp_int8; }
  bool is_int16_type () const { return builtin_type () == btyp_int16; }
  bool is_int32_type () const { return builtin_type () == btyp_int32; }
  bool is_int64_type () const { return builtin_type () == btyp_int64; }
  bool is_uint8_type () const { return builtin_type () == btyp_uint8; }
  bool is_uint16_type () const { return builtin_type () == btyp_uint16; }
  bool is_uint32_type () const { return builtin_type () == btyp_uint32; }
  bool is_uint64_type () const { return builtin_type () == btyp_uint64; }

  OCTINTERP_API bool is_true () const;

  OCTINTERP_API octave_value all (int dim = 0) const;
  OCTINTERP_API octave_value any (int dim = 0) const;

  OCTINTERP_API octave_idx_type nnz () const;

  OCTINTERP_API double double_value (bool frc_str_conv = false) const;
  OCTINTERP_API float float_value (bool frc_str_conv = false) const;
  OCTINTERP_API Matrix matrix_value (bool frc_str_conv = false) const;
  OCTINTERP_API FloatMatrix
  float_matrix_value (bool frc_str_conv = false) const;
  OCTINTERP_API NDArray array_value (bool frc_str_conv = false) const;
  OCTINTERP_API FloatNDArray
  float_array_value (bool frc_str_conv = false) const;
  OCTINTERP_API Complex complex_value (bool frc_str_conv = false) const;
  OCTINTERP_API FloatComplex
  float_complex_value (bool frc_str_conv = false) const;
  OCTINTERP_API ComplexMatrix
  complex_matrix_value (bool frc_str_conv = false) const;
  OCTINTERP_API FloatComplexMatrix
  float_complex_matrix_value (bool frc_str_conv = false) const;
  OCTINTERP_API ComplexNDArray
  complex_array_value (bool frc_str_conv = false) const;
  OCTINTERP_API FloatComplexNDArray
  float_complex_array_value (bool frc_str_conv = false) const;
  OCTINTERP_API bool bool_value (bool warn = false) const;
  OCTINTERP_API boolMatrix bool_matrix_value (bool warn = false) const;
  OCTINTERP_API boolNDArray bool_array_value (bool warn = false) const;

  OCTINTERP_API octave_int8 int8_scalar_value () const;
  OCTINTERP_API octave_int16 int16_scalar_value () const;
  OCTINTERP_API octave_int32 int32_scalar_value () const;
  OCTINTERP_API octave_int64 int64_scalar_value () const;
  OCTINTERP_API octave_uint8 uint8_scalar_value () const;
  OCTINTERP_API octave_uint16 uint16_scalar_value () const;
  OCTINTERP_API octave_uint32 uint32_scalar_value () const;
  OCTINTERP_API octave_uint64 uint64_scalar_value () const;

  OCTINTERP_API int8NDArray int8_array_value () const;
  OCTINTERP_API int16NDArray int16_array_value () const;
  OCTINTERP_API int32NDArray int32_array_value () const;
  OCTINTERP_API int64NDArray int64_array_value () const;
  OCTINTERP_API uint8NDArray uint8_array_value () const;
  OCTINTERP_API uint16NDArray uint16_array_value () const;
  OCTINTERP_API uint32NDArray uint32_array_value () const;
  OCTINTERP_API uint64NDArray uint64_array_value () const;

  OCTINTERP_API octave_value as_double () const;
  OCTINTERP_API octave_value as_single () const;
  OCTINTERP_API octave_value as_int8 () const;
  OCTINTERP_API octave_value as_int16 () const;
  OCTINTERP_API octave_value as_int32 () const;
  OCTINTERP_API octave_value as_int64 () const;
  OCTINTERP_API octave_value as_uint8 () const;
  OCTINTERP_API octave_value as_uint16 () const;
  OCTINTERP_API octave_value as_uint32 () const;
  OCTINTERP_API octave_value as_uint64 () const;

  OCTINTERP_API octave::idx_vector
  index_vector (bool require_integers = false) const;

  OCTINTERP_API octave_value map (unary_mapper_t umap) const;

  // Members sort by value and stay members.

  OCTINTERP_API octave_value
  sort (octave_idx_type dim = 0, sortmode mode = ASCENDING) const;

  OCTINTERP_API octave_value
  sort (Array<octave_idx_type>& sidx, octave_idx_type dim = 0,
        sortmode mode = ASCENDING) const;

  OCTINTERP_API sortmode issorted (sortmode mode = UNSORTED) const;

  OCTINTERP_API Array<octave_idx_type>
  sort_rows_idx (sortmode mode = ASCENDING) const;

  OCTINTERP_API sortmode is_sorted_rows (sortmode mode = UNSORTED) const;

  OCTINTERP_API octave_value sort_key () const;

  OCTINTERP_API bool is_instance_of (const std::string& cls_name) const;

  void break_closure_cycles (const std::shared_ptr<octave::stack_frame>& frame)
  {
    m_object.break_closure_cycles (frame);
  }

  OCTINTERP_API octave_value_list
  subsref (const std::string& type, const std::list<octave_value_list>& idx,
           int nargout);

  octave_value subsref (const std::string& type,
                        const std::list<octave_value_list>& idx)
  {
    octave_value_list retval = subsref (type, idx, 1);
    return (retval.length () > 0 ? retval(0) : octave_value ());
  }

  OCTINTERP_API octave_value
  subsref (const std::string& type, const std::list<octave_value_list>& idx,
           bool auto_add);

  OCTINTERP_API octave_value
  subsasgn (const std::string& type, const std::list<octave_value_list>& idx,
            const octave_value& rhs);

  OCTINTERP_API octave_value
  undef_subsasgn (const std::string& type,
                  const std::list<octave_value_list>& idx,
                  const octave_value& rhs);

  OCTINTERP_API Matrix size ();

  OCTINTERP_API octave_value reshape (const dim_vector& new_dims) const;

  OCTINTERP_API octave_idx_type xnumel (const octave_value_list&);

  string_vector map_keys () const { return m_object.map_keys (); }

  octave_map map_value () const { return m_object.map_value (true); }

  octave_map map_value (bool warn) const { return m_object.map_value (warn); }

  octave_map map_value (bool warn, bool for_save) const
  { return m_object.map_value (warn, for_save); }

  dim_vector dims () const { return m_object.dims (); }

  void set_property (octave_idx_type idx, const std::string& name,
                     const octave_value& pval)
  {
    m_object.set_property (idx, name, pval);
  }

  octave_value
  get_property (octave_idx_type idx, const std::string& name) const
  {
    return m_object.get_property (idx, name);
  }

  static OCTINTERP_API octave_value
  superclass_ref (const std::string& meth, const std::string& cls);

  static OCTINTERP_API octave_value metaclass_query (const std::string& cls);

  OCTINTERP_API bool save_ascii (std::ostream& os);

  OCTINTERP_API bool load_ascii (std::istream& is);

  OCTINTERP_API bool save_binary (std::ostream& os, bool save_as_floats);

  OCTINTERP_API bool
  load_binary (std::istream& is, bool swap,
               octave::mach_info::float_format fmt);

  //! Load the members of the enumeration class @p cls that save_ascii wrote,
  //! or the struct that stands for them if the class no longer has a member
  //! of one of their names.
  static OCTINTERP_API octave_value
  load_enum_ascii (std::istream& is, const octave::cdef_class& cls);

  //! Load the members of the enumeration class @p cls that save_binary
  //! wrote, or the struct that stands for them if the class no longer has a
  //! member of one of their names.
  static OCTINTERP_API octave_value
  load_enum_binary (std::istream& is, bool swap,
                    octave::mach_info::float_format fmt,
                    const octave::cdef_class& cls);

  //! The members of the enumeration class @p cls named @p names, as loaded
  //! from a file, with the saved value of each in @p values for a class
  //! derived from a built-in class, undefined otherwise.  A member is loaded
  //! by its name, with a warning if its value has changed since it was
  //! saved.  If the class no longer has a member of one of the names, they
  //! load, as in Matlab, as a struct with the distinct names, their saved
  //! values and the index of each element's name.
  static OCTINTERP_API octave_value
  enum_from_names (octave::cdef_class cls, const Array<std::string>& names,
                   const Cell& values);

  octave_value
  permute (const Array<int>& vec, bool inv = false) const
  {
    return new octave_classdef (m_object.permute (vec, inv));
  }

  octave_value
  resize (const dim_vector& dv, bool fill = false) const
  {
    return new octave_classdef (m_object.resize (dv, fill));
  }

  std::size_t byte_size () const { return m_object.byte_size (); }

public:

  int type_id () const { return s_t_id; }
  std::string type_name () const { return s_t_name; }
  std::string class_name () const { return m_object.class_name (); }

  static int static_type_id () { return s_t_id; }
  static std::string static_type_name () { return s_t_name; }
  static std::string static_class_name () { return "<unknown>"; }
  static OCTINTERP_API void register_type (octave::type_info&);

  // Load an array of the size dv using a vector with
  // * a map with the values of the class properties
  // * a unique identifier of the object in the file
  // * an indicator whether the object has a custom return type
  OCTINTERP_API void
  loadobj (std::vector<std::tuple<octave_map, uint32_t, bool>>& m,
           dim_vector& dv);

  // Return a vector for each element in the array containing:
  // * a map with the values of the class properties
  // * a unique identifier of the object in the file
  // * an indicator whether the object has a custom return type
  OCTINTERP_API std::vector<std::tuple<octave_map, uint32_t, bool>>
  saveobj (std::vector<bool>& is_new);

private:
  //! Dispatch a classdef @c isequal or @c isequaln method if one exists.

  OCTINTERP_API bool
  maybe_dispatch_isequal (const octave_value_list& args, bool nan_equal,
                          bool& handled) const;

  octave::cdef_object m_object;

  static int s_t_id;

  static const std::string s_t_name;
};

void install_classdef (octave::interpreter& interp);

//! The values of @p val if it is a member, or an array of members, of an
//! enumeration class derived from a built-in class, or else @p val itself.
extern OCTINTERP_API octave_value
builtin_value_or_self (const octave_value& val);

class octave_classdef_meta : public octave_function
{
public:

  octave_classdef_meta (const octave::cdef_meta_object& obj)
    : m_object (obj)
  { }

  OCTAVE_DISABLE_COPY_MOVE (octave_classdef_meta)

  ~octave_classdef_meta () { m_object.meta_release (); }

  bool is_classdef_meta () const { return true; }

  bool is_package () const { return m_object.is_package(); }

  octave_function * function_value (bool = false) { return this; }

  // We don't need to override all three forms of subsref.  The using
  // declaration will avoid warnings about partially-overloaded virtual
  // functions.
  using octave_function::subsref;

  octave_value_list
  subsref (const std::string& type,
           const std::list<octave_value_list>& idx,
           int nargout)
  {
    return m_object.meta_subsref (type, idx, nargout);
  }

  // Override default call method because we don't push a new stack
  // frame for this operation on classdef_meta objects.

  octave_value_list call (octave::tree_evaluator& tw, int nargout,
                          const octave_value_list& args)
  {
    return execute (tw, nargout, args);
  }

  octave_value_list execute (octave::tree_evaluator&, int nargout,
                             const octave_value_list& args)
  {
    // Emulate ()-type meta subsref

    std::list<octave_value_list> idx (1, args);
    std::string type ("(");

    return subsref (type, idx, nargout);
  }

  bool accepts_postfix_index (char type) const
  { return m_object.meta_accepts_postfix_index (type); }

  OCTINTERP_API bool is_classdef_method (const std::string& cname = "") const;

  OCTINTERP_API bool
  is_classdef_constructor (const std::string& cname = "") const;

  OCTINTERP_API std::string doc_string (const std::string& meth_name) const;

  OCTINTERP_API std::string file_name () const;

private:

  octave::cdef_meta_object m_object;
};

class octave_classdef_superclass_ref : public octave_function
{
public:
  octave_classdef_superclass_ref () = delete;

  octave_classdef_superclass_ref (const std::string& meth,
                                  const std::string& cls)
    : octave_function (), m_method_name (meth), m_class_name (cls)
  { }

  OCTAVE_DISABLE_COPY_MOVE (octave_classdef_superclass_ref)

  ~octave_classdef_superclass_ref () = default;

  bool is_classdef_superclass_ref () const { return true; }

  octave_function * function_value (bool = false) { return this; }

  // Override default call method because we don't push a new stack
  // frame for this operation on classdef_superclass_ref objects.

  octave_value_list call (octave::tree_evaluator& tw, int nargout,
                          const octave_value_list& args)
  {
    return execute (tw, nargout, args);
  }

  OCTINTERP_API octave_value_list
  execute (octave::tree_evaluator& tw, int nargout,
           const octave_value_list& idx);

private:

  OCTINTERP_API bool
  is_constructed_object (octave::tree_evaluator& tw, const std::string& nm);

private:

  std::string m_method_name;
  std::string m_class_name;
};

#endif
