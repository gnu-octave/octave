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

#if defined (HAVE_CONFIG_H)
#  include "config.h"
#endif

#include <algorithm>
#include <cmath>
#include <limits>
#include <set>

#include "Cell.h"
#include "file-ops.h"
#include "oct-map.h"
#include "oct-string.h"

#include "cdef-class.h"
#include "cdef-manager.h"
#include "cdef-utils.h"
#include "errwarn.h"
#include "interpreter-private.h"
#include "interpreter.h"
#include "ov-builtin.h"
#include "ov-classdef.h"
#include "ov-fcn-handle.h"
#include "ov-usr-fcn.h"
#include "parse.h"
#include "pt-arg-list.h"
#include "pt-args-block.h"
#include "pt-assign.h"
#include "pt-classdef.h"
#include "pt-eval.h"
#include "pt-fcn-handle.h"
#include "pt-idx.h"
#include "pt-misc.h"
#include "pt-stmt.h"
#include "pt-walk.h"
#include "symscope.h"
#include "token.h"
#include "unwind-prot.h"

OCTAVE_BEGIN_NAMESPACE(octave)

// Property validation.  The declared class, size and validator functions of
// a property, checked in that order whenever the property is assigned, as in
// Matlab.

static bool
is_builtin_numeric_class (const std::string& cname)
{
  static const std::set<std::string> names
    = {"double", "single", "int8", "int16", "int32", "int64",
       "uint8", "uint16", "uint32", "uint64"};

  return names.contains (cname);
}

// A dimension vector for the declared size SZ, a free dimension (':') having
// length FREE_LEN.

static dim_vector
declared_dims (const std::vector<octave_idx_type>& sz, octave_idx_type free_len)
{
  dim_vector dv = dim_vector::alloc (sz.size ());

  for (std::size_t i = 0; i < sz.size (); i++)
    dv(i) = (sz[i] < 0 ? free_len : sz[i]);

  return dv;
}

static octave_value
dims_as_value (const dim_vector& dv)
{
  RowVector v (dv.ndims ());

  for (int i = 0; i < dv.ndims (); i++)
    v(i) = dv(i);

  return v;
}

// The validator VAL of the property named by PID, as a function of the value:
// @(NAME) VAL (NAME) for the name of a function, in a namespace or not, and
// @(NAME) VAL for a call, in which NAME stands for the value.  The function
// belongs to the file of the class, so that a local function of that file,
// or a private function of its folder, may be a validator.

static octave_value
make_validator (tree_evaluator& tw, const cdef_class& cls,
                tree_identifier *pid, tree_expression *val)
{
  symbol_scope af_scope = symbol_scope::anonymous ();

  tree_expression *body = nullptr;

  if (val->is_identifier ())
    {
      tree_identifier *fid = dynamic_cast<tree_identifier *> (val);

      tree_argument_list *args
        = new tree_argument_list (pid->dup (af_scope));

      body = new tree_index_expression (fid->dup (af_scope), token (), args,
                                        token (), '(');
    }
  else if (val->is_index_expression ())
    {
      tree_index_expression *idx
        = dynamic_cast<tree_index_expression *> (val->dup (af_scope));

      // The name of a function in a namespace, ns.chk, is called with the
      // value, as a name alone is.
      std::string tags = idx->type_tags ();

      if (tags.find_first_not_of ('.') == std::string::npos)
        idx->append (token (), new tree_argument_list (pid->dup (af_scope)),
                     token (), '(');

      body = idx;
    }
  else
    error_with_id ("Octave:property-validation:validator",
                   "property '%s' of class '%s': a validator must be the name of a function or a call to one",
                   pid->name ().c_str (), cls.get_name ().c_str ());

  tree_parameter_list *params
    = new tree_parameter_list (tree_parameter_list::in, pid->dup (af_scope));

  tree_anon_fcn_handle afh (token (), params, body, af_scope,
                            symbol_scope::invalid ());

  octave_value retval = afh.evaluate (tw);

  // The function belongs to the file of the class, not to the code that
  // happens to be running when the class is defined, so that it finds the
  // local functions of that file and the private functions of its folder.

  octave_user_function *af = retval.user_function_value (true);

  if (af)
    {
      std::string file = cls.file_name ();
      std::string dir = sys::file_ops::dirname (file);

      af->stash_fcn_file_name (file);
      af->stash_dir_name (dir);
      af->scope ().cache_fcn_file_name (file);
      af->scope ().cache_dir_name (dir);
    }

  return retval;
}

// The declared size, evaluated once when the class is defined.

static std::vector<octave_idx_type>
declared_size (tree_evaluator& tw, tree_argument_list *args,
               const std::string& pname, const std::string& cname)
{
  std::vector<octave_idx_type> sz;

  for (tree_expression *e : *args)
    {
      octave_value d = e->evaluate (tw);

      if (d.is_magic_colon ())
        sz.push_back (-1);
      else
        {
          double x = (d.numel () == 1 && (d.isnumeric () || d.islogical ())
                      ? d.double_value () : -1);

          if (! (x >= 0) || x != std::trunc (x))
            error_with_id ("Octave:property-validation:size",
                           "property '%s' of class '%s': a size must be given by nonnegative integers or ':'",
                           pname.c_str (), cname.c_str ());

          if (x >= static_cast<double> (std::numeric_limits<octave_idx_type>::max ()))
            error_with_id ("Octave:property-validation:size",
                           "property '%s' of class '%s': a size is too large for Octave's index type",
                           pname.c_str (), cname.c_str ());

          sz.push_back (static_cast<octave_idx_type> (x));
        }
    }

  if (sz.size () < 2)
    error_with_id ("Octave:property-validation:size",
                   "property '%s' of class '%s': a size must have at least two dimensions",
                   pname.c_str (), cname.c_str ());

  return sz;
}

// The message for a value whose size is not the declared size SZ.

static std::string
size_message (const std::vector<octave_idx_type>& sz)
{
  auto dims_text = [&sz] ()
  {
    std::string txt;

    for (std::size_t i = 0; i < sz.size (); i++)
      txt += (i > 0 ? "-by-" : "")
             + (sz[i] < 0 ? std::string (":") : std::to_string (sz[i]));

    return txt;
  };

  bool all_one = std::ranges::all_of (sz, [] (octave_idx_type d)
                                      { return d == 1; });

  if (all_one)
    return "value must be a scalar";

  if (sz.size () == 2 && (sz[0] == 1 || sz[1] == 1))
    {
      octave_idx_type len = (sz[0] == 1 ? sz[1] : sz[0]);

      if (len < 0)
        return "value must be a vector";

      return "value must be a vector with " + std::to_string (len)
             + " elements";
    }

  if (sz.size () == 2 && sz[0] >= 0 && sz[1] < 0)
    return "value must be a matrix with " + std::to_string (sz[0]) + " rows";

  if (sz.size () == 2 && sz[0] < 0 && sz[1] >= 0)
    return "value must be a matrix with " + std::to_string (sz[1])
           + " columns";

  if (sz.size () == 2)
    return "value must be a matrix of size " + dims_text ();

  return "value must be an array of size " + dims_text ();
}

// VAL in the declared size SZ: a scalar fills the fixed dimensions (a free
// one has length 1), [] is empty in the free dimensions, and a vector takes
// the orientation of a declared vector, as in Matlab.

static octave_value
conform_size (const octave_value& val, const std::vector<octave_idx_type>& sz,
              const std::string& who)
{
  dim_vector vd = val.dims ();

  auto matches = [&sz] (const dim_vector& d)
  {
    octave_idx_type nsz = sz.size ();
    octave_idx_type nd = std::max (nsz, octave_idx_type (d.ndims ()));

    for (octave_idx_type i = 0; i < nd; i++)
      {
        octave_idx_type want = (i < nsz ? sz[i] : 1);
        octave_idx_type have = (i < d.ndims () ? d(i) : 1);

        if (want >= 0 && want != have)
          return false;
      }

    return true;
  };

  if (matches (vd))
    return val;

  bool any_free = std::ranges::any_of (sz, [] (octave_idx_type d)
                                       { return d < 0; });

  if (val.numel () == 1)
    return feval ("repmat", ovl (val, dims_as_value (declared_dims (sz, 1))), 1)(0);

  if (any_free && vd.ndims () == 2 && vd(0) == 0 && vd(1) == 0)
    return feval ("reshape", ovl (val, dims_as_value (declared_dims (sz, 0))), 1)(0);

  // A vector into a size with one dimension other than 1, such as (1,3),
  // (:,1) or (1,1,3), lies along that dimension.
  std::size_t nvec = std::ranges::count_if (sz, [] (octave_idx_type d)
                                            { return d != 1; });

  if (nvec == 1 && vd.num_ones () >= vd.ndims () - 1)
    {
      std::size_t k = std::ranges::find_if (sz, [] (octave_idx_type d)
                                            { return d != 1; }) - sz.begin ();
      octave_idx_type len = val.numel ();

      if (sz[k] < 0 || sz[k] == len)
        {
          dim_vector dv = declared_dims (sz, 1);
          dv(k) = len;

          return val.reshape (dv);
        }
    }

  error_with_id ("Octave:property-validation:size", "%s: %s", who.c_str (),
                 size_message (sz).c_str ());
}

// The list of the members of the enumeration class CLS, for a message.

static std::string
enum_names_message (const cdef_class& cls)
{
  std::vector<std::string> names;

  for (const auto& nm : cls.enum_member_names ())
    if (! cls.is_hidden_enum_member (nm))
      names.push_back ("'" + nm + "'");

  std::string txt;

  for (std::size_t i = 0; i < names.size (); i++)
    {
      if (i > 0)
        txt += (names.size () > 2 ? ", " : " ");

      if (i > 0 && i == names.size () - 1)
        txt += "or ";

      txt += names[i];
    }

  return "value must be " + txt;
}

// VAL as members of the enumeration class CLS: a member from its name, in any
// case, or for a class derived from a built-in class from its value, element
// by element for a cell array of names or an array of values, as in Matlab.

static octave_value
convert_to_enumeration (const octave_value& val, cdef_class& cls,
                        const std::string& who)
{
  auto by_name = [&cls, &who] (const std::string& nm)
  {
    for (const auto& member : cls.enum_member_names ())
      if (string::strcmpi (member, nm))
        return cls.enum_member (member);

    error_with_id ("Octave:property-validation:class",
                   "%s: '%s' is invalid; %s",
                   who.c_str (), nm.c_str (),
                   enum_names_message (cls).c_str ());
  };

  auto by_value = [&cls, &who] (const octave_value& v)
  {
    cdef_object member = cls.enum_member_by_value (v);

    if (! member.ok ())
      error_with_id ("Octave:property-validation:class", "%s: %s",
                     who.c_str (), enum_names_message (cls).c_str ());

    return member;
  };

  if (val.is_string () && val.rows () <= 1)
    return to_ov (by_name (val.string_value ()));

  Array<cdef_object> members;

  if (val.iscellstr ())
    {
      Array<std::string> names = val.cellstr_value ();

      members = Array<cdef_object> (names.dims ());

      for (octave_idx_type i = 0; i < names.numel (); i++)
        members(i) = by_name (names(i));
    }
  else if ((val.isnumeric () || val.islogical ()) && ! val.isobject ())
    {
      if (val.numel () == 1)
        return to_ov (by_value (val));

      members = Array<cdef_object> (val.dims ());

      for (octave_idx_type i = 0; i < val.numel (); i++)
        members(i) = by_value (val.fast_elem_extract (i));
    }
  else
    error_with_id ("Octave:property-validation:class", "%s: %s",
                   who.c_str (), enum_names_message (cls).c_str ());

  return to_ov (cdef_object (members, cls));
}

// VAL converted to the declared class CNAME, as in Matlab: a value of the
// class or a subclass as it is; an object through a converter method of its
// class, the method named after CNAME; numbers, logical values and
// characters between the numeric, logical and char classes, a member of an
// enumeration class derived from a built-in class by its value; members of
// an enumeration class from their names or values; and an object of another
// classdef class through the constructor of that class.

static octave_value
convert_to_class (const octave_value& val, const std::string& cname,
                  const std::string& who)
{
  if (val.class_name () == cname)
    return val;

  auto fail = [&who, &cname] ()
  {
    error_with_id ("Octave:property-validation:class",
                   "%s: value must be of type %s or be convertible to %s",
                   who.c_str (), cname.c_str (), cname.c_str ());
  };

  interpreter& interp = __get_interpreter__ ();

  // A built-in conversion that raises an error (logical (NaN)) fails as a
  // conversion.
  auto convert = [&] (const std::string& fname, const octave_value& v)
  {
    octave_value retval;

    try
      {
        retval = feval (fname, ovl (v), 1)(0);
      }
    catch (const execution_exception&)
      {
        interp.recover_from_exception ();
        fail ();
      }

    return retval;
  };

  cdef_class target;

  if (! is_builtin_numeric_class (cname) && cname != "logical"
      && cname != "char" && cname != "cell" && cname != "struct"
      && cname != "function_handle")
    {
      target = lookup_class (cname, false);

      if (! target.ok ())
        error_with_id ("Octave:property-validation:class",
                       "%s: class '%s' is undefined or does not support property validation",
                       who.c_str (), cname.c_str ());

      if (val.is_classdef_object ()
          && is_superclass (target, to_cdef (val).get_class ()))
        return val;
    }

  // A converter method of the class of an object, named after CNAME.
  if (val.is_classdef_object ())
    {
      cdef_method meth = to_cdef (val).get_class ().find_method (cname);

      if (meth.ok ())
        {
          octave_value_list r = meth.execute (ovl (val), 1, true, cname);

          if (r.length () > 0 && r(0).is_defined ()
              && (target.ok ()
                  ? (r(0).is_classdef_object ()
                     && is_superclass (target, to_cdef (r(0)).get_class ()))
                  : r(0).class_name () == cname))
            return r(0);

          fail ();
        }
    }

  // A member of an enumeration class derived from a built-in class has a
  // value, which a numeric, logical or char class takes.
  octave_value v = val;

  if (! target.ok () && val.is_classdef_object ())
    v = builtin_value_or_self (val);

  bool number_like = (! v.isobject ()
                      && (v.isnumeric () || v.islogical () || v.is_string ()));

  if (is_builtin_numeric_class (cname))
    {
      // Octave has no complex integers.
      if (! number_like
          || (v.iscomplex () && cname != "double" && cname != "single"))
        fail ();

      return convert (cname, v);
    }

  if (cname == "logical")
    {
      if (! number_like || v.iscomplex ())
        fail ();

      return convert ("logical", v.is_string () ? convert ("double", v) : v);
    }

  if (cname == "char")
    {
      if (v.iscellstr () && v.numel () == 1)
        return v.cell_value ()(0);

      if (! number_like || v.iscomplex ())
        fail ();

      return convert ("char", v);
    }

  // An empty numeric, logical or char array converts to an empty cell or
  // struct array of the same size.
  bool is_empty_array = (! val.isobject () && number_like && val.isempty ());

  if (cname == "cell")
    {
      if (is_empty_array)
        return Cell (val.dims ());

      fail ();
    }

  if (cname == "struct")
    {
      if (is_empty_array)
        return octave_map (val.dims ());

      fail ();
    }

  if (cname == "function_handle")
    fail ();

  if (target.is_enumeration ())
    return convert_to_enumeration (val, target, who);

  // The constructor of the class, called with the value, if the class has
  // one: the implicit constructor of a class without one takes no argument
  // in Matlab, though Octave's ignores the arguments it is given.
  if (! target.find_method (get_base_name (cname)).ok ())
    fail ();

  octave_value retval;

  try
    {
      retval = target.construct (ovl (val));
    }
  catch (const execution_exception&)
    {
      interp.recover_from_exception ();
      fail ();
    }

  if (! (retval.is_classdef_object ()
         && is_superclass (target, to_cdef (retval).get_class ())))
    fail ();

  return retval;
}


cdef_property::cdef_property_rep::cdef_property_rep (
  const cdef_object& defining_class,
  octave_value name,
  cdef_property_opt_properties opt_args)
  : cdef_meta_object_rep ()
{
  set_class (__get_cdef_manager__ ().meta_property ());

  if (! defining_class.ok ())
    error ("invalid property: DefiningClass not valid");

  put ("DefiningClass", to_ov (defining_class));

  // Empty names are reserved for metadata-array filler objects.
  if (! name.isempty ()
      && name.string_value () == defining_class.get ("Name").string_value ())
    error ("invalid property: cannot have the same name as the classdef itself");
  put ("Name", name);
  put ("Description", opt_args.description);
  put ("DetailedDescription", opt_args.detailed_description);
  put ("Validation", opt_args.validation);

  // Resolve Access -> GetAccess/SetAccess inheritance.
  // Empty string means "not explicitly set", so inherit from Access.
  auto is_unset = [] (const octave_value& val)
  {
    return val.is_string () && val.string_value ().empty ();
  };

  octave_value access = opt_args.access;
  octave_value get_access = opt_args.get_access;
  octave_value set_access = opt_args.set_access;

  const cdef_class cls (defining_class);
  validate_access (access, "Access", "property", name.string_value (), cls);
  if (! is_unset (get_access))
    validate_access (get_access, "GetAccess", "property", name.string_value (), cls);
  if (! is_unset (set_access))
    validate_access (set_access, "SetAccess", "property", name.string_value (), cls);

  if (! is_unset (get_access) || ! is_unset (set_access))
    {
      // If either GetAccess or SetAccess is set, then
      // Access cannot also be set.
      if (! access.is_string () || access.string_value () != "public")
        error ("invalid property: cannot set \'Access\' and \'%s\' on the same property",
               is_unset (get_access) ? "SetAccess" : "GetAccess");

      put ("GetAccess", is_unset (get_access) ? octave_value ("public")
                                              : get_access);
      put ("SetAccess", is_unset (set_access) ? octave_value ("public")
                                              : set_access);
    }
  else
    {
      put ("GetAccess", access);
      put ("SetAccess", access);
    }

  // Attributes
  put ("AbortSet", opt_args.abort_set);
  put ("Abstract", opt_args.abstract);
  put ("Constant", opt_args.constant);
  put ("Dependent", opt_args.dependent);
  put ("GetObservable", opt_args.get_observable);
  put ("GetMethod", opt_args.get_method);

  if (opt_args.default_value.is_defined ())
    {
      put ("HasDefault", true);
      put ("DefaultValue", opt_args.default_value);
    }
  else
    {
      put ("HasDefault", false);
      put ("DefaultValue", octave_value ());
    }

  put ("Hidden", opt_args.hidden);
  put ("NonCopyable", opt_args.non_copyable);
  put ("PartialMatchPriority", opt_args.partial_match_priority);
  put ("SetMethod", opt_args.set_method);
  put ("SetObservable", opt_args.set_observable);
  put ("Transient", opt_args.transient);
  put ("WeakHandle", opt_args.weak_handle);
}

void
cdef_property::cdef_property_rep::put (const std::string& pname,
                                       const octave_value& val)
{
  try
    {
      if (pname == "AbortSet")
        {
          auto coerced = val.bool_value ();
          m_map.assign (pname, coerced);
        }
      else if (pname == "Abstract")
        {
          auto coerced = val.bool_value ();
          m_map.assign (pname, coerced);
        }
      else if (pname == "Access")
        {
          if (val.is_string ())
            {
              auto coerced = val.string_value ();
              if (coerced == "public" || coerced == "private"
                  || coerced == "protected")
                m_map.assign (pname, coerced);
              else
                error ("Access must be 'public', 'private', 'protected', or a list of classes");
            }
          else if (is_access_list (val))
            m_map.assign (pname, val);
          else
            error ("Access must be 'public', 'private', 'protected', or a list of classes");
        }
      else if (pname == "Constant")
        {
          auto coerced = val.bool_value ();
          m_map.assign (pname, coerced);
        }
      else if (pname == "DefaultValue")
        {
          // Can be any value or empty
          m_map.assign (pname, val);
        }
      else if (pname == "DefiningClass")
        {
          // Must be a classdef object wrapping a meta.class
          m_map.assign (pname, val);
        }
      else if (pname == "Dependent")
        {
          auto coerced = val.bool_value ();
          m_map.assign (pname, coerced);
        }
      else if (pname == "Description")
        {
          auto coerced = val.string_value ();
          m_map.assign (pname, coerced);
        }
      else if (pname == "DetailedDescription")
        {
          auto coerced = val.string_value ();
          m_map.assign (pname, coerced);
        }
      else if (pname == "GetAccess")
        {
          if (val.is_string ())
            {
              auto coerced = val.string_value ();
              if (coerced == "public" || coerced == "private"
                  || coerced == "protected")
                m_map.assign (pname, coerced);
              else
                error ("GetAccess must be 'public', 'private', 'protected', or a list of classes");
            }
          else if (is_access_list (val))
            m_map.assign (pname, val);
          else
            error ("GetAccess must be 'public', 'private', 'protected', or a list of classes");
        }
      else if (pname == "GetMethod")
        {
          // Can be a function handle, function, or empty
          m_map.assign (pname, val);
        }
      else if (pname == "GetObservable")
        {
          auto coerced = val.bool_value ();
          m_map.assign (pname, coerced);
        }
      else if (pname == "HasDefault")
        {
          auto coerced = val.bool_value ();
          m_map.assign (pname, coerced);
        }
      else if (pname == "Hidden")
        {
          auto coerced = val.bool_value ();
          m_map.assign (pname, coerced);
        }
      else if (pname == "Name")
        {
          auto coerced = val.string_value ();
          m_map.assign (pname, coerced);
        }
      else if (pname == "NonCopyable")
        {
          auto coerced = val.bool_value ();
          m_map.assign (pname, coerced);
        }
      else if (pname == "PartialMatchPriority")
        {
          auto coerced = val.int_value ();
          m_map.assign (pname, coerced);
        }
      else if (pname == "SetAccess")
        {
          if (val.is_string ())
            {
              auto coerced = val.string_value ();
              if (coerced == "public" || coerced == "private"
                  || coerced == "protected" || coerced == "immutable")
                m_map.assign (pname, coerced);
              else
                error ("SetAccess must be 'public', 'private', 'protected', 'immutable', or a list of classes");
            }
          else if (is_access_list (val))
            m_map.assign (pname, val);
          else
            error ("SetAccess must be 'public', 'private', 'protected', 'immutable', or a list of classes");
        }
      else if (pname == "SetMethod")
        {
          octave_value access = get ("SetAccess");

          if ((val.is_function () || val.is_function_handle ())
              && access.is_string () && access.string_value () == "immutable")
            error ("immutable property '%s' cannot have a set method",
                   get_name ().c_str ());

          // Can be a function handle, function, or empty
          m_map.assign (pname, val);
        }
      else if (pname == "SetObservable")
        {
          auto coerced = val.bool_value ();
          m_map.assign (pname, coerced);
        }
      else if (pname == "Transient")
        {
          auto coerced = val.bool_value ();
          m_map.assign (pname, coerced);
        }
      else if (pname == "Validation")
        {
          // Array of validation objects or empty
          m_map.assign (pname, val);
        }
      else if (pname == "WeakHandle")
        {
          auto coerced = val.bool_value ();
          m_map.assign (pname, coerced);
        }
      else
        {
          error ("unknown property '%s' of meta.property", pname.c_str ());
        }
    }
  catch (const execution_exception& ee)
    {
      error ("put: setting '%s' on meta.property failed with error: %s",
             pname.c_str (), ee.message ().c_str ());
    }
}

static bool
is_method_executing (const octave_value& ov, const cdef_object& obj)
{
  tree_evaluator& tw = __get_evaluator__ ();

  octave_function *stack_fcn = tw.current_function ();

  octave_function *method_fcn = ov.function_value (true);

  // Does the top of the call stack match our target function?

  if (stack_fcn && stack_fcn == method_fcn)
    {
      octave_user_function *uf = method_fcn->user_function_value (true);

      // We can only check the context object for user-function (not builtin),
      // where we have access to the parameters (arguments and return values).
      // That's ok as there's no need to call this function for builtin
      // methods.

      if (uf)
        {
          // At this point, the method is executing, but we still need to
          // check the context object for which the method is executing.  For
          // methods, it's the first argument of the function; for ctors, it
          // is the first return value.

          tree_parameter_list *pl = uf->is_classdef_constructor ()
                                    ? uf->return_list ()
                                    : uf->parameter_list ();

          if (pl && pl->size () > 0)
            {
              tree_decl_elt *elt = pl->front ();

              octave_value arg0 = tw.evaluate (elt);

              if (arg0.is_defined () && arg0.type_name () == "object")
                {
                  cdef_object arg0_obj = to_cdef (arg0);

                  return obj.is (arg0_obj);
                }
            }
        }
    }

  return false;
}

octave_value
cdef_property::cdef_property_rep::get_value (const cdef_object& obj,
    bool do_check_access,
    const std::string& who) const
{
  octave_value retval;

  if (do_check_access && ! check_get_access ())
    err_property_access (who, false);

  if (! obj.is_constructed ())
    {
      cdef_class cls (to_cdef (get ("DefiningClass")));

      if (! obj.is_partially_constructed_for (cls))
        error ("cannot reference properties of class '%s' for non-constructed object",
               cls.get_name ().c_str ());
    }

  octave_value get_fcn = get ("GetMethod");

  // FIXME: should check whether we're already in get accessor method

  if ((! get_fcn.is_function () && ! get_fcn.is_function_handle ())
      || is_method_executing (get_fcn, obj))
    {
      retval = obj.get (value_name (obj));

      if (! retval.is_defined ())
        {
          retval = get_default_value ();
        }
    }
  else
    {
      octave_value_list args;

      args(0) = to_ov (obj);

      interpreter& interp = __get_interpreter__ ();

      args = interp.feval (get_fcn, args, 1);

      retval = args(0);
    }

  return retval;
}

cdef_class
cdef_property::cdef_property_rep::get_defining_class () const
{
  return to_cdef (m_map.contents ("DefiningClass"));
}

octave_value
cdef_property::cdef_property_rep::get_value (bool do_check_access,
    const std::string& who) const
{
  if (do_check_access && ! check_get_access ())
    err_property_access (who, false);

  // A constant property is validated when it is first used, as in Matlab.

  return get_validated_default ();
}

void
cdef_property::cdef_property_rep::evaluate_default ()
{
  if (! m_default_expr)
    return;

  if (m_evaluating_default)
    error ("property '%s' in class '%s' cannot be used in its own definition",
           get_name ().c_str (), get_defining_class ().get_name ().c_str ());

  m_evaluating_default = true;

  unwind_action reset_evaluating ([this] () { m_evaluating_default = false; });

  // A default value is code of its class, so it may use the private and
  // protected members of the class.

  tree_evaluator& tw = __get_evaluator__ ();

  std::string dispatch_class = tw.get_dispatch_class ();

  tw.set_dispatch_class (get_defining_class ().get_name ());

  unwind_action restore_dispatch_class
    ([&tw, &dispatch_class] () { tw.set_dispatch_class (dispatch_class); });

  octave_value val = m_default_expr->evaluate (tw);

  m_default_expr = nullptr;

  put ("DefaultValue", val);
}

octave_value
cdef_property::cdef_property_rep::get_default_value () const
{
  // While the class is being defined, a default value that refers to another
  // property of the class evaluates that property's default value first.

  if (m_default_expr)
    const_cast<cdef_property_rep *> (this)->evaluate_default ();

  return get ("DefaultValue");
}

octave_value
cdef_property::cdef_property_rep::validate (const octave_value& val,
                                            const std::string& what) const
{
  if (! m_validation)
    return val;

  std::string who = what + " '" + get_name () + "' of class '"
                    + m_validation->declaring_class + "'";

  octave_value retval = val;

  if (! m_validation->class_name.empty ())
    retval = convert_to_class (retval, m_validation->class_name, who);

  if (m_validation->has_size)
    retval = conform_size (retval, m_validation->size, who);

  // A validator's own identifier is kept, as in Matlab; Octave's mustBe*
  // functions have none.

  interpreter& interp = __get_interpreter__ ();

  for (const auto& fcn : m_validation->validators)
    {
      try
        {
          interp.feval (fcn, ovl (retval), 0);
        }
      catch (const execution_exception& ee)
        {
          std::string id = ee.identifier ();
          std::string msg = ee.message ();

          interp.recover_from_exception ();

          if (id.empty ())
            id = "Octave:property-validation:validator";

          error_with_id (id.c_str (), "%s: %s", who.c_str (), msg.c_str ());
        }
    }

  return retval;
}

// The default value of a property declared without one, as in Matlab: with
// no size an empty array of the class, and with a size an array of that size
// of zeros, NUL characters, false, empty cells, structs with no fields, the
// first member of an enumeration, or the default object of a class, its
// constructor called once.

octave_value
cdef_property::cdef_property_rep::implicit_default () const
{
  const cdef_property_validation& v = *m_validation;

  std::string cname = (v.class_name.empty () ? "double" : v.class_name);

  std::string who = "implicit default value of property '" + get_name ()
                    + "' of class '" + v.declaring_class + "'";

  dim_vector dv = (v.has_size ? declared_dims (v.size, 0) : dim_vector (0, 0));

  if (is_builtin_numeric_class (cname))
    return feval ("zeros", ovl (dims_as_value (dv), cname), 1)(0);

  if (cname == "logical")
    return boolNDArray (dv, false);

  if (cname == "char")
    return octave_value (charNDArray (dv, '\0'), '\'');

  if (cname == "cell")
    return Cell (dv);

  if (cname == "struct")
    return octave_map (dv);

  if (cname == "function_handle")
    error_with_id ("Octave:property-validation:default",
                   "%s: unable to construct a default value of class function_handle",
                   who.c_str ());

  cdef_class cls = lookup_class (cname, false);

  if (! cls.ok ())
    error_with_id ("Octave:property-validation:class",
                   "%s: class '%s' is undefined or does not support property validation",
                   who.c_str (), cname.c_str ());

  interpreter& interp = __get_interpreter__ ();

  // With no size, or a size with no elements, an empty array of the class,
  // from its empty method as in Matlab.  The constructor is never called for
  // an array with no elements: where the empty method fails, the empty array
  // is made directly, as the implicit empty method makes it.  With no size, a
  // class that is not abstract has its default object instead.

  bool no_elements = (v.has_size && dv.numel () == 0);

  if (! v.has_size || no_elements)
    {
      cdef_method empty = cls.find_method ("empty");

      if (empty.ok ())
        {
          try
            {
              octave_value_list args;

              if (v.has_size)
                args = ovl (dims_as_value (dv));

              octave_value_list r = empty.execute (args, 1, true, "empty");

              if (r.length () > 0 && r(0).is_defined ())
                return r(0);
            }
          catch (const execution_exception&)
            {
              interp.recover_from_exception ();
            }
        }

      if (no_elements || cls.is_abstract ())
        return to_ov (cdef_object (Array<cdef_object> (dv), cls));
    }

  octave_value elt;

  if (cls.is_enumeration ())
    {
      const auto& names = cls.enum_member_names ();

      for (const auto& nm : names)
        if (! cls.is_hidden_enum_member (nm))
          {
            elt = to_ov (cls.enum_member (nm));
            break;
          }
    }
  else
    {
      try
        {
          elt = cls.construct (octave_value_list ());
        }
      catch (const execution_exception& ee)
        {
          std::string id = ee.identifier ();
          std::string msg = ee.message ();

          interp.recover_from_exception ();

          if (id.empty ())
            id = "Octave:property-validation:default";

          // The error already names this default value when the constructor
          // needed it again; an error from another class's default value is
          // named after this one.
          if (msg.compare (0, who.size (), who) == 0)
            error_with_id (id.c_str (), "%s", msg.c_str ());

          error_with_id (id.c_str (), "%s: %s", who.c_str (), msg.c_str ());
        }
    }

  if (! v.has_size || dv.all_ones ())
    return elt;

  return feval ("repmat", ovl (elt, dims_as_value (dv)), 1)(0);
}

octave_value
cdef_property::cdef_property_rep::get_validated_default () const
{
  if (! m_validation)
    return get_default_value ();

  if (m_default_validated)
    return m_validated_default;

  // An implicit default of the class of the property itself would make an
  // object of the class to make the object.
  if (m_making_default)
    error_with_id ("Octave:property-validation:default",
                   "implicit default value of property '%s' of class '%s': the default value needs an object of the class itself",
                   get_name ().c_str (),
                   m_validation->declaring_class.c_str ());

  m_making_default = true;

  unwind_action reset_making ([this] () { m_making_default = false; });

  octave_value has_default = get ("HasDefault");

  octave_value def;

  if (has_default.is_defined () && has_default.is_true ())
    def = validate (get_default_value (), "default value of property");
  else if (m_validation->class_name == "function_handle"
           && ! m_validation->has_size)
    {
      // Octave has no empty array of function handles: the property starts
      // empty, as without a declared class.
      def = Matrix ();
    }
  else
    def = validate (implicit_default (), "implicit default value of property");

  m_validated_default = def;
  m_default_validated = true;

  return def;
}

bool
cdef_property::cdef_property_rep::is_recursive_set (const cdef_object& /* obj */) const
{
  // FIXME: implement
  return false;
}

OCTAVE_NORETURN void
cdef_property::cdef_property_rep::err_property_access
(const std::string& from, bool is_set) const
{
  octave_value acc = get (is_set ? "SetAccess" : "GetAccess");
  std::string acc_s;

  if (acc.is_string ())
    acc_s = acc.string_value ();
  else
    acc_s = "class-restricted";

  if (is_set)
    error ("%s: property '%s' has %s access and cannot be set in this context",
           from.c_str (), get_name ().c_str (), acc_s.c_str ());
  else
    error ("%s: property '%s' has %s access and cannot be obtained in this context",
           from.c_str (), get_name ().c_str (), acc_s.c_str ());
}

void
cdef_property::cdef_property_rep::set_value (cdef_object& obj,
    const octave_value& val,
    bool do_check_access,
    const std::string& who,
    bool do_validate)
{
  // The properties of a member of a value enumeration class are fixed when
  // the member is created.  A handle member is a single object, whose
  // properties may change.

  if (obj.is_enum_member () && ! obj.is_handle_object ())
    error ("unable to set the '%s' property of class '%s' because it is read-only", get_name ().c_str (), obj.class_name ().c_str ());

  if (do_check_access)
    {
      if (! check_set_access ())
        err_property_access (who, true);

      octave_value access = get ("SetAccess");

      // Constructor access does not permit modifying another, already
      // constructed instance of the same class.
      if (access.is_string () && access.string_value () == "immutable"
          && obj.is_constructed_for (get_defining_class ()))
        err_property_access (who, true);
    }

  if (! obj.is_constructed ())
    {
      cdef_class cls (to_cdef (get ("DefiningClass")));

      if (! obj.is_partially_constructed_for (cls))
        error ("cannot reference properties of class '%s' for non-constructed object",
               cls.get_name ().c_str ());
    }

  octave_value set_fcn = get ("SetMethod");

  bool has_set_fcn = (set_fcn.is_function () || set_fcn.is_function_handle ());

  // The set method of the property assigns the value it is given as it is;
  // any other assignment is validated first, so that a set method receives
  // the converted value, as in Matlab.

  bool own_set_fcn = (has_set_fcn && is_method_executing (set_fcn, obj));

  octave_value value = ((do_validate && m_validation && ! own_set_fcn)
                        ? validate (val, "property") : val);

  if (! has_set_fcn || own_set_fcn)
    obj.put (value_name (obj), value);
  else
    {
      octave_value_list args;

      args(0) = to_ov (obj);
      args(1) = value;

      interpreter& interp = __get_interpreter__ ();

      if (obj.is_handle_object ())
        interp.feval (set_fcn, args, 0);
      else
        {
          args = interp.feval (set_fcn, args, 1);

          if (args.length () > 0 && args(0).is_defined ())
            {
              if (args(0).is_classdef_object ())
                {
                  cdef_object new_obj = to_cdef (args(0));

                  obj = new_obj;
                }
              else
                ::warning ("set-method of property '%s' returned a non-classdef object",
                           get_name ().c_str ());
            }
        }
    }
}

bool
cdef_property::cdef_property_rep::is_private () const
{
  octave_value get_acc = get ("GetAccess");
  octave_value set_acc = get ("SetAccess");

  if (! get_acc.is_string () || get_acc.string_value () != "private"
      || ! set_acc.is_string ())
    return false;

  std::string set_acc_s = set_acc.string_value ();

  return (set_acc_s == "private" || set_acc_s == "immutable");
}

std::string
cdef_property::cdef_property_rep::value_name (const cdef_object& obj) const
{
  std::string name = get_name ();

  cdef_class cls = obj.get_class ();

  if (cls.ok () && cls.has_qualified_name (name))
    {
      std::string cls_name = get_defining_class ().get_name ();

      if (cls.is_qualified_name (cls_name, name))
        return cls_name + '.' + name;
    }

  return name;
}

bool
cdef_property::cdef_property_rep::check_get_access () const
{
  cdef_class cls (to_cdef (get ("DefiningClass")));

  return check_access (cls, get ("GetAccess"), "", get_name (), false);

  return false;
}

bool
cdef_property::cdef_property_rep::check_set_access () const
{
  cdef_class cls (to_cdef (get ("DefiningClass")));

  return check_access (cls, get ("SetAccess"), "", get_name (), true);

  return false;
}

cdef_class
cdef_property::get_defining_class () const
{
  return get_rep ()->get_defining_class ();
}

void
cdef_property::make_property (cdef_class& cls, tree_evaluator& tw,
                              tree_classdef_properties_block* pb_p)
{
  std::map<std::string, octave_value> amap = {
    {"AbortSet", false},
    {"Abstract", false},
    {"Access", "public"},
    {"Constant", false},
    {"Dependent", false},
    {"Description", ""},
    {"DetailedDescription", ""},
    {"GetAccess", ""},
    {"GetObservable", false},
    {"Hidden", false},
    {"NonCopyable", false},
    {"PartialMatchPriority", 1},
    {"SetAccess", ""},
    {"SetObservable", false},
    {"Transient", false},
    {"WeakHandle", false}
  };

  if (pb_p->attribute_list ())
    {
      for (auto& attr_p : *pb_p->attribute_list ())
        {
          std::string aname = attr_p->ident ()->name ();
          auto it = amap.find (aname);

          if (it == amap.end ())
            error ("invalid attribute: attribute %s cannot be assigned in a properties block", aname.c_str ());

          it->second = compute_attribute_value (tw, attr_p);
        }
    }

  if (pb_p->element_list ())
    {
      for (auto& prop_p : *pb_p->element_list ())
        {
          std::string pname = prop_p->ident ()->name ();

          // Docstring of a property is separated into the
          // Description and DetailedDescription properties

          const std::string doc_string = prop_p->doc_string ();
          std::string description = "";
          std::string detailed_description = "";

          size_t pos = doc_string.find('\n');
          if (pos != std::string::npos)
            {
              description = doc_string.substr (0, pos);
              detailed_description = doc_string.substr (pos + 1);
            }
          else
              description = doc_string;

          // Setting attributes "Description" and "DetailedDescription"
          // should override the doc string written in the properties block.
          // Strip the whitespace in front of the description string.
          // Weirdly, the whitespace isn't stripped from the
          // detailed_description string

          const std::string whitespaces = " \t\n\r\f\v";
          size_t start = description.find_first_not_of (whitespaces);
          if (start != std::string::npos)
            description.erase (0, start);

          if (amap["Description"].string_value () != "")
            description = amap["Description"].string_value ();
          if (amap["DetailedDescription"].string_value () != "")
            detailed_description = amap["DetailedDescription"].string_value ();

          cdef_property_opt_properties opts {
            .abort_set = amap["AbortSet"],
            .abstract = amap["Abstract"],
            .access = amap["Access"],
            .constant = amap["Constant"],
            .dependent = amap["Dependent"],
            // Description and DetailedDescription might be
            // different for each property in a property
            // block, so it should not be set by the map
            .description = description,
            .detailed_description = detailed_description,
            .get_access = amap["GetAccess"],
            .get_observable = amap["GetObservable"],
            .hidden = amap["Hidden"],
            .non_copyable = amap["NonCopyable"],
            .partial_match_priority = amap["PartialMatchPriority"],
            .set_access = amap["SetAccess"],
            .set_observable = amap["SetObservable"],
            .transient = amap["Transient"],
            .weak_handle = amap["WeakHandle"]
          };

          cdef_property prop = cdef_property (cls, pname, opts);

          // The declared class, size and validators, kept in a form that
          // outlives the parse tree.

          tree_arg_validation *av = prop_p->arg_validation ();

          if (av && (av->class_name () || av->size_spec ()
                     || av->validation_fcns ()))
            {
              auto v = std::make_shared<cdef_property_validation> ();

              v->declaring_class = cls.get_name ();

              if (av->class_name ())
                v->class_name = av->class_name ()->name ();

              if (av->size_spec () && av->size_spec ()->size_args ())
                {
                  v->has_size = true;
                  v->size = declared_size (tw, av->size_spec ()->size_args (),
                                           pname, cls.get_name ());
                }

              tree_arg_validation_fcns *fcns = av->validation_fcns ();

              if (fcns && fcns->fcn_args ())
                for (tree_expression *fcn : *fcns->fcn_args ())
                  v->validators.push_back (make_validator (tw, cls,
                                                           prop_p->ident (),
                                                           fcn));

              prop.get_rep ()->set_validation (v);
            }
          else
            {
              // A property that implements an abstract one keeps the
              // validation declared for it, as in Matlab.
              cdef_property inherited = cls.find_property (pname);

              if (inherited.ok () && inherited.get ("Abstract").bool_value ()
                  && inherited.has_validation ())
                prop.get_rep ()->set_validation (inherited.get_validation ());
            }

          // The default value is evaluated once the class is defined, when
          // the static methods and the other properties of the class exist.

          tree_expression *expr = prop_p->expression ();

          if (expr)
            {
              prop.put ("HasDefault", true);
              prop.get_rep ()->set_default_expression (expr);
            }

          cls.install_property (prop);
        }
     }
}

OCTAVE_END_NAMESPACE(octave)
