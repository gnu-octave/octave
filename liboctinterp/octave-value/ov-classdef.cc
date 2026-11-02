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
#include <functional>
#include <iomanip>
#include <limits>
#include <map>
#include <ranges>
#include <variant>
#include <vector>

#include "boolNDArray.h"
#include "byte-swap.h"
#include "uint32NDArray.h"

#include "builtin-defun-decls.h"
#include "cdef-class.h"
#include "cdef-manager.h"
#include "cdef-method.h"
#include "cdef-package.h"
#include "cdef-property.h"
#include "cdef-utils.h"
#include "defun.h"
#include "errwarn.h"
#include "interpreter-private.h"
#include "load-path.h"
#include "ls-oct-binary.h"
#include "ls-oct-text.h"
#include "oct-lvalue.h"
#include "ov-classdef.h"
#include "ov-fcn-handle.h"
#include "ov-typeinfo.h"
#include "ov-usr-fcn.h"
#include "parse.h"
#include "pr-output.h"
#include "pt-eval.h"
#include "pt-misc.h"
#include "unwind-prot.h"

std::vector<std::tuple<octave_map, uint32_t, bool>>
octave_classdef::saveobj (std::vector<bool>& is_new)
{
  octave::cdef_class cls = m_object.get_class ();
  octave::cdef_method meth = cls.find_method ("saveobj");

  // Vector with tuples consisting of a map with property values, the object ID,
  // and an indicator whether the object has a custom return type
  std::vector<std::tuple<octave_map, uint32_t, bool>> m (numel ());

  octave::load_save_system& lss = octave::__get_load_save_system__ ();

  // The saveobj method needs to be called separately for each element of
  // N-D arrays.
  for (octave_idx_type n = 0; n < numel (); n++)
    {
      octave_value retval;

      octave_value_list ovl_idx;
      std::list<octave_value_list> idx_tmp;
      ovl_idx(0) = n+1;
      idx_tmp.push_back (ovl_idx);

      // Index with the built-in mechanism.  Like Matlab, never call an
      // overloaded subsref method when saving an object.
      std::size_t skip = 0;
      octave_value elem
        = (m_object.subsref ("(", idx_tmp, 1, skip, octave::cdef_class ()))(0);

      // Check if the element is already in the cache of objects that are
      // stored in this file.
      // Use the address of the cdef_object_rep as the key.
      const octave::cdef_object co = elem.classdef_object_value ()->get_object_ref ();
      bool is_new_elem;
      std::get<uint32_t> (m[n])
        = lss.get_mcos_object_cache_id (co.get_rep (), is_new_elem);
      is_new[n] = is_new_elem;

      if (is_new[n])
        {
          // Default behavior of 'loadobj' is to return this object's
          // map_value, including all protected, private and hidden properties.
          if (! meth.ok () || meth.is_static ())
            // Default behaviour of saving is triggered if saveobj is static
            std::get<octave_map> (m[n])
              = elem.classdef_object_value ()->map_value (false, true);
          else
            {
              retval = (meth.execute (elem.classdef_object_value ()->get_object_ref (),
                                      octave_value_list (), 1))(0);

              // default: no custom return type
              std::get<bool> (m[n]) = false;

              if (! retval.is_defined ())
                {
                  warning ("save: saveobj method does not return a value");
                  return m;
                }
              else if (! retval.is_classdef_object ()
                       || retval.class_name () != class_name ())
                {
                  // If retval is not an object of the matching class, we put
                  // the value in a map and set the 'custom_saveobj_ret_type'
                  // flag, which has to be encoded in the file metadata.
                  // It's the caller's responsibility to check the flag.
                  std::get<octave_map> (m[n]).setfield ("any", retval);
                  std::get<bool> (m[n]) = true;
                }

              else if (retval.is_classdef_object ())
                std::get<octave_map> (m[n])
                  = retval.classdef_object_value ()->map_value (false, true);
              else
                std::get<octave_map> (m[n]) = retval.map_value ();
            }
        }
    }

  return m;
}

// Restore the saved property values PROP_MAP to OBJ through the set methods
// of its class, as Matlab does: first the values that equal the default value
// of their property, which Matlab does not save but assigns from the saved
// defaults, then the others, each group in the order of PROP_MAP.  Values of
// unknown and constant properties are ignored.  If a set method raises an
// error, the property keeps its value, as in Matlab, but with a warning.

static void
restore_properties (octave::cdef_object& obj, const octave_map& prop_map,
                    const std::map<std::string, octave::cdef_property>& props)
{
  octave::interpreter& interp = octave::__get_interpreter__ ();

  string_vector fnames = prop_map.fieldnames ();
  octave_idx_type nf = fnames.numel ();

  std::vector<bool> is_default (nf, false);

  for (octave_idx_type i = 0; i < nf; i++)
    {
      auto it = props.find (fnames(i));
      if (it == props.end ())
        continue;

      octave_value def = it->second.get_default_value ();
      if (def.is_undefined ())
        def = Matrix ();

      try
        {
          octave_value_list tmp
            = octave::feval ("isequal",
                             ovl (prop_map.contents (fnames(i)).xelem (0), def),
                             1);
          is_default[i] = tmp(0).is_true ();
        }
      catch (const octave::execution_exception&)
        {
          interp.recover_from_exception ();
        }
    }

  for (int pass = 0; pass < 2; pass++)
    for (octave_idx_type i = 0; i < nf; i++)
      {
        if (is_default[i] != (pass == 0))
          continue;

        auto it = props.find (fnames(i));
        if (it == props.end () || it->second.get ("Constant").bool_value ())
          continue;

        octave::cdef_property prop = it->second;

        octave_value val = prop_map.contents (fnames(i)).xelem (0);

        // A value that the declared class, size or validators of the
        // property no longer accept is replaced by the default value, as in
        // Matlab, but with a warning.
        if (prop.has_validation ())
          {
            try
              {
                val = prop.validate (val, "property");
              }
            catch (const octave::execution_exception& ee)
              {
                std::string msg = ee.message ();

                interp.recover_from_exception ();

                warning_with_id ("Octave:property-validation:load",
                                 "load: %s; using the default value",
                                 msg.c_str ());
                continue;
              }
          }

        try
          {
            prop.set_value (obj, val, false, "load", false);
          }
        catch (const octave::execution_exception& ee)
          {
            std::string msg = ee.message ();

            interp.recover_from_exception ();

            warning_with_id ("Octave:load:set-method-error",
                             "load: unable to restore property '%s' of class "
                             "'%s': %s", fnames(i).c_str (),
                             obj.class_name ().c_str (), msg.c_str ());
          }
      }
}

void
octave_classdef::loadobj (std::vector<std::tuple<octave_map, uint32_t, bool>>& m,
                          dim_vector& dv)
{
  octave::cdef_object scalar_obj = m_object.copy ();
  octave::cdef_class cls = m_object.get_class ();
  octave::cdef_method meth = cls.find_method ("loadobj");

  // All properties by the names that save writes, whatever their access.
  std::map<std::string, octave::cdef_property> props;
  for (auto& pname_prop
       : cls.get_property_map (octave::cdef_class::member_mode::all))
    props[pname_prop.first.second] = pname_prop.second;

  // A file written by an earlier version of Octave names the private property
  // of a superclass by its plain name.  Accept that name for it, unless
  // another property has that name, or several private properties do.
  std::map<std::string, int> n_qualified;
  for (const auto& [vname, prop] : props)
    if (vname != prop.get_name ())
      n_qualified[prop.get_name ()]++;

  for (const auto& [name, count] : n_qualified)
    if (count == 1 && ! props.contains (name))
      for (const auto& [vname, prop] : props)
        if (prop.get_name () == name)
          {
            props[name] = prop;
            break;
          }

  octave::load_save_system& lss = octave::__get_load_save_system__ ();

  // Elements of an object array.  The array is built from them directly so
  // that, like in Matlab, an overloaded subsasgn method is never called when
  // loading an object.
  Array<octave::cdef_object> elems (dim_vector (1, m.size ()));

  // The loadobj method needs to be called separately for each element of
  // N-D arrays.
  for (octave_idx_type n = 0; static_cast<size_t> (n) < m.size (); n++)
    {
      octave_value ovc;

      // Check if object is already loaded in cache
      uint32_t id = std::get<uint32_t> (m[n]);
      bool in_obj_cache = lss.is_mcos_object_cache_entry (id);
      if (in_obj_cache)
        ovc = lss.get_mcos_object_cache_entry (id);

      octave_map& prop_map = std::get<octave_map> (m[n]);

      if (! in_obj_cache || prop_map.nfields () > 0)
        {
          // Default behaviour of loading is triggered if loadobj is not static
          if (meth.ok () && meth.is_static () && prop_map.nfields () > 0)
            {
              octave_value ov;
              if (std::get<bool> (m[n]))
                {
                  octave_value any = prop_map.contents ("any").elem (0);
                  ov = (meth.execute (octave_value_list (any), 1))(0);
                }
              else
                {
                  // create object from saved properties
                  octave::cdef_object new_object;
                  if (in_obj_cache)
                    new_object = ovc.classdef_object_value ()->m_object;
                  else
                    new_object = scalar_obj.copy ();

                  bool props_changed = false;
                  string_vector fnames = prop_map.fieldnames ();
                  for (octave_idx_type i = 0; i < fnames.numel (); i++)
                    {
                      if (props.find (fnames(i)) == props.end ())
                        {
                          // properties have been renamed or deleted
                          props_changed = true;
                          break;
                        }
                    }

                  if (props_changed)
                    // attempting to create the object failed
                    // call loadobj with struct
                    ov = (meth.execute (octave_value_list (prop_map), 1))(0);
                  else
                    {
                      restore_properties (new_object, prop_map, props);

                      // A set method of a value class returns a new object.
                      if (in_obj_cache)
                        ovc.classdef_object_value ()->m_object = new_object;
                      else
                        ovc = octave::to_ov (new_object);

                      // pass object to loadobj
                      ov = (meth.execute (octave_value_list (ovc), 1))(0);
                    }
                }

              if (! ov.is_defined ())
                {
                  warning ("load: loadobj method does not return a value");
                  return;
                }

              // FIXME: A loadobj method can return any type.  If the return
              //        type is not a classdef object of the correct class,
              //        then the loaded object must be replaced by whatever the
              //        return type and contents are.
              if (! ov.is_classdef_object ())
                {
                  std::string type = ov.type_name ();
                  warning ("load: loadobj method does not return correct type "
                           "'%s'. This is currently not supported.",
                           type.c_str ());
                  return;
                }
              else if (ov.class_name () != class_name ())
                {
                  std::string class_nm = ov.class_name ();
                  warning ("load: loadobj method does not return classdef object "
                           "of correct class '%s'. This is currently not supported.",
                           class_nm.c_str ());
                  return;
                }

              if (in_obj_cache)
                // Copy the results from the loadobj methods to the object in
                // the cache.
                ovc.classdef_object_value ()->m_object = ov.classdef_object_value ()->m_object;
              else
                ovc = ov;
            }
          else
            {
              if (std::get<bool> (m[n]))
                {
                  // If saveobj is overloaded by this classdef and it returned
                  // anything other than a classdef object of the correct
                  // class, then a variable named 'any' is meant to be passed
                  // to loadobj, but if loadobj is not overloaded, it should
                  // not fill in any property 'any' in the loaded object.
                  if (! prop_map.isfield ("any") || prop_map.numel () != 1)
                    {
                      warning ("load: expected scalar value for custom type when loading object");
                      return;
                    }

                  // FIXME: What should be done here?
                  octave_value any_val = (prop_map.getfield ("any"))(0);
                  std::string type = any_val.type_name ();
                  if (type != type_name ())
                    {
                      warning ("load: cannot restore value of object that was saved as a different type (%s)",
                               type.c_str ());
                      return;
                    }

                  std::string cls_nm = any_val.class_name ();
                  if (cls_nm != class_name ())
                    {
                      warning ("load: cannot restore value of object that was saved as a different class (%s)",
                               cls_nm.c_str ());
                      return;
                    }

                  // If the value in the "any" field has the correct type and
                  // class, we can load it like it were saved "normally".
                  // FIXME: Can this ever happen?
                  prop_map = any_val.classdef_object_value ()->map_value (false, true);
                }

              octave::cdef_object new_object;
              if (in_obj_cache)
                new_object = ovc.classdef_object_value ()->m_object;
              else
                new_object = scalar_obj.copy ();

              restore_properties (new_object, prop_map, props);

              // A set method of a value class returns a new object.
              if (in_obj_cache)
                ovc.classdef_object_value ()->m_object = new_object;
              else
                ovc = octave::to_ov (new_object);
            }

          lss.set_mcos_object_cache_entry (id, ovc);
        }

      if (m.size () == 1)
        m_object = ovc.classdef_object_value ()->m_object;
      else
        elems(n) = ovc.classdef_object_value ()->m_object;
    }

  if (m.size () > 1)
    m_object = octave::cdef_object (elems, cls);

  // Reshape to the correct dimensions.
  if (dv != dims ())
    {
      octave_value ov_reshaped = reshape (dv);
      m_object = ov_reshaped.classdef_object_value ()->m_object;
    }
}

// The elements of OBJ, an object or an object array.

static Array<octave::cdef_object>
object_elements (const octave::cdef_object& obj)
{
  if (obj.is_array ())
    return obj.array_value ();

  return Array<octave::cdef_object> (dim_vector (1, 1), obj);
}

octave_value
octave_classdef::enum_from_names (octave::cdef_class cls,
                                  const Array<std::string>& names,
                                  const Cell& values)
{
  std::string cls_nm = cls.get_name ();

  std::vector<std::string> distinct;
  std::vector<octave_idx_type> first;
  uint32NDArray indices (names.dims ());

  for (octave_idx_type i = 0; i < names.numel (); i++)
    {
      const std::string& nm = names.xelem (i);

      auto it = std::ranges::find (distinct, nm);

      if (it == distinct.end ())
        {
          distinct.push_back (nm);
          first.push_back (i);
          it = distinct.end () - 1;
        }

      indices.xelem (i) = it - distinct.begin () + 1;
    }

  octave_idx_type k = distinct.size ();

  auto missing = std::ranges::find_if (distinct, [&cls] (const std::string& nm)
                                       { return ! cls.has_enum_member (nm); });

  if (missing != distinct.end ())
    {
      warning_with_id ("Octave:load:classdef-not-found",
                       "load: enumeration class '%s' has no member '%s'.  Element loaded as struct",
                       cls_nm.c_str (), missing->c_str ());

      Cell value_names (dim_vector (k, 1));
      octave_value_list saved (k);

      for (octave_idx_type j = 0; j < k; j++)
        {
          value_names(j) = distinct[j];
          saved(j) = values(first[j]);
        }

      octave_scalar_map s;

      s.assign ("ValueNames", value_names);

      if (k > 0 && saved(0).is_defined ())
        s.assign ("Values", octave::Fvertcat (saved, 1)(0));
      else
        s.assign ("Values", octave_map (dim_vector (k, 1)));

      s.assign ("ValueIndices", indices);

      return s;
    }

  std::vector<octave::cdef_object> members (k);

  for (octave_idx_type j = 0; j < k; j++)
    {
      members[j] = cls.enum_member (distinct[j]);

      // A saved value is compared only with a value that the member still
      // has: a class may no longer derive from a built-in class.

      const octave_value& val = values(first[j]);

      if (val.is_defined () && members[j].builtin_value ().is_defined ()
          && ! cls.enum_member_by_value (val).is (members[j]))
        warning ("load: the value of member '%s' of the enumeration class '%s' differs from the saved value; loaded with the current value",
                 distinct[j].c_str (), cls_nm.c_str ());
    }

  if (names.numel () == 1)
    return octave::to_ov (members[0]);

  Array<octave::cdef_object> arr (names.dims ());

  for (octave_idx_type i = 0; i < arr.numel (); i++)
    arr.xelem (i) = members[indices.xelem (i).value () - 1];

  return octave::to_ov (octave::cdef_object (arr, cls));
}

bool
octave_classdef::save_ascii (std::ostream& os)
{
  os << "# classname: " << class_name () << "\n";

  const dim_vector dv = m_object.dims ();
  os << "# ndims: " << dv.ndims () << "\n";

  for (int i = 0; i < dv.ndims (); i++)
    os << ' ' << dv(i);
  os << "\n";

  // A member of an enumeration class is saved by its name, never by its
  // properties, and with its value for a class derived from a built-in
  // class, so that loading can tell whether the class has changed it.  The
  // value is saved in full precision, whatever save_precision is, or a member
  // of a class derived from double could look changed.

  if (is_enum_value ())
    {
      Array<octave::cdef_object> elems = object_elements (m_object);

      for (octave_idx_type i = 0; i < elems.numel (); i++)
        {
          const octave::cdef_object& elem = elems.xelem (i);
          octave_value val = elem.builtin_value ();

          os << "# id: 0\n";
          os << "# length: " << (val.is_defined () ? 2 : 1) << "\n";
          os << "# metadata: enumeration\n";
          os << "# member: " << elem.enum_member_name () << "\n";

          if (val.is_defined ()
              && ! save_text_data (os, val, "value", false,
                                   std::numeric_limits<double>::max_digits10))
            return ! os.fail ();
        }

      return true;
    }

  std::vector<bool> is_new (numel ());
  std::vector<std::tuple<octave_map, uint32_t, bool>> m
    = saveobj (is_new);

  for (octave_idx_type n = 0; static_cast<size_t> (n) < m.size (); n++)
    {
      os << "# id: " << std::get<uint32_t> (m[n]) << "\n";

      // Check if this is a reference to an already existing object
      if (! is_new[n])
        {
          os << "# length: 0\n";
          continue;
        }

      octave_idx_type nf = std::get<octave_map> (m[n]).nfields ();

      os << "# length: " << nf << "\n";

      os << "# metadata: ";
      if (std::get<bool> (m[n]))
        os << "saveobj_defined";
      os << "\n";

      string_vector keys = std::get<octave_map> (m[n]).fieldnames ();

      for (octave_idx_type i = 0; i < nf; i++)
        {
          std::string key = keys(i);

          // querying values from an octave_map returns 'Cell' objects
          octave_value val = (std::get<octave_map> (m[n]).contents (key))(0);

          bool b = save_text_data (os, val, key, false, 0);

          if (! b)
            return ! os.fail ();
        }
    }

  return true;
}

bool
octave_classdef::load_ascii (std::istream& is)
{
  octave_idx_type len = 0;
  dim_vector dv (1, 1);

  if (extract_keyword (is, "ndims", len, true))
    {
      int mdims = std::max (static_cast<int> (len), 2);
      dv.resize (mdims);
      for (int i = 0; i < mdims; i++)
        is >> dv(i);
    }
  else
    error ("load: failed to extract keyword 'ndims' for classdef object");

  // vector for each element in the array containing:
  // * a map with the values of the class properties
  // * a unique identifier of the object in the file
  // * an indicator whether the object has a custom return type
  std::vector<std::tuple<octave_map, uint32_t, bool>> m (dv.numel ());

  for (octave_idx_type i = 0; i < dv.numel (); i++)
    {
      if (! extract_keyword (is, "id", std::get<uint32_t> (m[i]), true))
        error ("load: failed to extract keyword 'id' for classdef object");

      if (! extract_keyword (is, "length", len, true))
        error ("load: failed to extract keyword 'length' for classdef object");

      if (len < 0)
        error ("load: failed to extract number of properties for classdef object");

      if (len == 0)
        continue;

      std::string metadata;
      if (! extract_keyword (is, "metadata", metadata, true))
        error ("load: failed to extract keyword 'metadata' for classdef object");

      if (metadata.find ("enumeration") != std::string::npos)
        error ("load: the file holds members of class '%s', which is not an enumeration class", class_name ().c_str ());

      size_t pos = metadata.find ("saveobj_defined");
      std::get<bool> (m[i]) = (pos != std::string::npos);

      for (octave_idx_type j = 0; j < len; j++)
        {
          octave_value t2;
          bool dummy;

          std::string nm = read_text_data (is, "", dummy, t2, j, false);

          if (! is)
            break;

          // Set the field in the octave_map
          std::get<octave_map> (m[i]).setfield (nm, t2);
        }

      if (! is)
        error ("load: failed to load classdef object");
    }

  loadobj (m, dv);

  return true;
}

octave_value
octave_classdef::load_enum_ascii (std::istream& is,
                                  const octave::cdef_class& cls)
{
  std::string cls_nm = cls.get_name ();
  octave_idx_type len = 0;
  dim_vector dv;

  if (! extract_keyword (is, "ndims", len, true))
    error ("load: failed to extract keyword 'ndims' for classdef object");

  int mdims = std::max (static_cast<int> (len), 2);
  dv.resize (mdims);
  for (int i = 0; i < mdims; i++)
    is >> dv(i);

  // The saved values stay undefined for a class not derived from a built-in
  // class.

  Array<std::string> names (dv);
  Cell values (dv, octave_value ());

  for (octave_idx_type i = 0; i < dv.numel (); i++)
    {
      uint32_t id;
      std::string metadata;

      if (! extract_keyword (is, "id", id, true)
          || ! extract_keyword (is, "length", len, true))
        error ("load: failed to load members of the enumeration class '%s'", cls_nm.c_str ());

      // A member has its name, so a length of at least one.

      if (len < 1 || ! extract_keyword (is, "metadata", metadata, true)
          || metadata.find ("enumeration") == std::string::npos)
        error ("load: the file holds objects of the enumeration class '%s' that are not members", cls_nm.c_str ());

      if (! extract_keyword (is, "member", names.xelem (i), true))
        error ("load: failed to load members of the enumeration class '%s'", cls_nm.c_str ());

      for (octave_idx_type j = 1; j < len; j++)
        {
          octave_value val;
          bool dummy;

          std::string nm = read_text_data (is, "", dummy, val, j, false);

          if (! is)
            error ("load: failed to load members of the enumeration class '%s'", cls_nm.c_str ());

          if (nm == "value")
            values(i) = val;
        }
    }

  return enum_from_names (cls, names, values);
}

// Binary format of a classdef object, after the type name "object": the
// class name, the dimensions, and for each element its object ID, a byte of
// flags (1: first occurrence of the object in the file, 2: custom saveobj
// return type), and for a first occurrence the number of saved properties
// followed by the properties as named elements.  A member of an enumeration
// class has the ID 0 and the flag 4, followed by the length of its name, its
// name, and the number of named elements that follow: one, its value, for a
// class derived from a built-in class, or else none.

bool
octave_classdef::save_binary (std::ostream& os, bool save_as_floats)
{
  std::string cname = class_name ();
  int32_t len = cname.length ();
  os.write (reinterpret_cast<char *> (&len), 4);
  os.write (cname.data (), len);

  const dim_vector dv = m_object.dims ();
  int32_t ndims = dv.ndims ();
  os.write (reinterpret_cast<char *> (&ndims), 4);
  for (int i = 0; i < ndims; i++)
    {
      int32_t dim = dv(i);
      os.write (reinterpret_cast<char *> (&dim), 4);
    }

  // A member of an enumeration class is saved by its name, never by its
  // properties, and with its value for a class derived from a built-in
  // class, so that loading can tell whether the class has changed it.  The
  // value is saved in full precision, or every member of a class derived
  // from double would look changed.

  if (is_enum_value ())
    {
      Array<octave::cdef_object> elems = object_elements (m_object);

      for (octave_idx_type i = 0; i < elems.numel (); i++)
        {
          const octave::cdef_object& elem = elems.xelem (i);
          octave_value val = elem.builtin_value ();
          std::string nm = elem.enum_member_name ();

          uint32_t id = 0;
          char flags = 4;
          int32_t nm_len = nm.length ();
          int32_t nf = (val.is_defined () ? 1 : 0);

          os.write (reinterpret_cast<char *> (&id), 4);
          os.write (&flags, 1);
          os.write (reinterpret_cast<char *> (&nm_len), 4);
          os.write (nm.data (), nm_len);
          os.write (reinterpret_cast<char *> (&nf), 4);

          if (val.is_defined ()
              && ! save_binary_data (os, val, "value", "", false, false))
            return ! os.fail ();
        }

      return true;
    }

  std::vector<bool> is_new (numel ());
  std::vector<std::tuple<octave_map, uint32_t, bool>> m = saveobj (is_new);

  for (octave_idx_type n = 0; static_cast<size_t> (n) < m.size (); n++)
    {
      uint32_t id = std::get<uint32_t> (m[n]);
      os.write (reinterpret_cast<char *> (&id), 4);

      char flags = (is_new[n] ? 1 : 0) | (std::get<bool> (m[n]) ? 2 : 0);
      os.write (&flags, 1);

      // A later occurrence of an object refers to its first one.
      if (! is_new[n])
        continue;

      const octave_map& props = std::get<octave_map> (m[n]);
      int32_t nf = props.nfields ();
      os.write (reinterpret_cast<char *> (&nf), 4);

      string_vector keys = props.fieldnames ();

      for (octave_idx_type i = 0; i < nf; i++)
        {
          std::string key = keys(i);

          if (! save_binary_data (os, props.contents (key)(0), key, "", false,
                                  save_as_floats))
            return ! os.fail ();
        }
    }

  return true;
}

bool
octave_classdef::load_binary (std::istream& is, bool swap,
                              octave::mach_info::float_format fmt)
{
  // The class name has been read by read_binary_data to create this object.

  int32_t ndims;
  if (! is.read (reinterpret_cast<char *> (&ndims), 4))
    return false;
  if (swap)
    swap_bytes<4> (&ndims);
  if (ndims < 2)
    return false;

  dim_vector dv;
  dv.resize (ndims);
  for (int i = 0; i < ndims; i++)
    {
      int32_t dim;
      if (! is.read (reinterpret_cast<char *> (&dim), 4))
        return false;
      if (swap)
        swap_bytes<4> (&dim);
      dv(i) = dim;
    }

  std::vector<std::tuple<octave_map, uint32_t, bool>> m (dv.numel ());

  for (octave_idx_type n = 0; n < dv.numel (); n++)
    {
      uint32_t id;
      char flags;
      if (! is.read (reinterpret_cast<char *> (&id), 4)
          || ! is.read (&flags, 1))
        return false;
      if (swap)
        swap_bytes<4> (&id);

      if (flags & 4)
        error ("load: the file holds members of class '%s', which is not an enumeration class", class_name ().c_str ());

      std::get<uint32_t> (m[n]) = id;
      std::get<bool> (m[n]) = (flags & 2);

      if (! (flags & 1))
        continue;

      int32_t nf;
      if (! is.read (reinterpret_cast<char *> (&nf), 4))
        return false;
      if (swap)
        swap_bytes<4> (&nf);
      if (nf < 0)
        return false;

      for (int32_t j = 0; j < nf; j++)
        {
          octave_value val;
          bool global;
          std::string doc;

          std::string nm = read_binary_data (is, swap, fmt, "", global, val,
                                             doc);
          if (! is)
            return false;

          std::get<octave_map> (m[n]).setfield (nm, val);
        }
    }

  loadobj (m, dv);

  return true;
}

octave_value
octave_classdef::load_enum_binary (std::istream& is, bool swap,
                                   octave::mach_info::float_format fmt,
                                   const octave::cdef_class& cls)
{
  std::string cls_nm = cls.get_name ();

  int32_t ndims;
  if (! is.read (reinterpret_cast<char *> (&ndims), 4))
    error ("load: failed to load members of the enumeration class '%s'", cls_nm.c_str ());
  if (swap)
    swap_bytes<4> (&ndims);
  if (ndims < 2)
    error ("load: failed to load members of the enumeration class '%s'", cls_nm.c_str ());

  dim_vector dv;
  dv.resize (ndims);
  for (int i = 0; i < ndims; i++)
    {
      int32_t dim;
      if (! is.read (reinterpret_cast<char *> (&dim), 4))
        error ("load: failed to load members of the enumeration class '%s'", cls_nm.c_str ());
      if (swap)
        swap_bytes<4> (&dim);
      dv(i) = dim;
    }

  // The saved values stay undefined for a class not derived from a built-in
  // class.

  Array<std::string> names (dv);
  Cell values (dv, octave_value ());

  for (octave_idx_type n = 0; n < dv.numel (); n++)
    {
      uint32_t id;
      char flags;
      if (! is.read (reinterpret_cast<char *> (&id), 4)
          || ! is.read (&flags, 1))
        error ("load: failed to load members of the enumeration class '%s'", cls_nm.c_str ());

      if (! (flags & 4))
        error ("load: the file holds objects of the enumeration class '%s' that are not members", cls_nm.c_str ());

      int32_t nm_len;
      if (! is.read (reinterpret_cast<char *> (&nm_len), 4))
        error ("load: failed to load members of the enumeration class '%s'", cls_nm.c_str ());
      if (swap)
        swap_bytes<4> (&nm_len);
      if (nm_len < 0)
        error ("load: failed to load members of the enumeration class '%s'", cls_nm.c_str ());

      std::string nm (nm_len, '\0');
      int32_t nf;
      if (! is.read (nm.data (), nm_len)
          || ! is.read (reinterpret_cast<char *> (&nf), 4))
        error ("load: failed to load members of the enumeration class '%s'", cls_nm.c_str ());
      if (swap)
        swap_bytes<4> (&nf);
      if (nf < 0)
        error ("load: failed to load members of the enumeration class '%s'", cls_nm.c_str ());

      names.xelem (n) = nm;

      for (int32_t j = 0; j < nf; j++)
        {
          octave_value val;
          bool global;
          std::string doc;

          std::string vnm = read_binary_data (is, swap, fmt, "", global, val,
                                              doc);
          if (! is)
            error ("load: failed to load members of the enumeration class '%s'", cls_nm.c_str ());

          if (vnm == "value")
            values(n) = val;
        }
    }

  return enum_from_names (cls, names, values);
}

static bool
in_class_method (const octave::cdef_class& cls)
{
  octave::cdef_class ctx = octave::get_class_context ();

  return (ctx.ok () && octave::is_superclass (ctx, cls));
}

int octave_classdef::s_t_id (-1);

const std::string octave_classdef::s_t_name ("object");

void
octave_classdef::register_type (octave::type_info& ti)
{
  s_t_id = ti.register_type (octave_classdef::s_t_name, "<unknown>",
                             octave_value (new octave_classdef ()));
}

octave_value_list
octave_classdef::subsref (const std::string& type,
                          const std::list<octave_value_list>& idx,
                          int nargout)
{
  std::size_t skip = 0;
  octave_value_list retval;

  octave::cdef_class cls = m_object.get_class ();

  if (! in_class_method (cls) && ! called_from_builtin ())
    {
      octave::cdef_method meth = cls.find_method ("subsref");

      if (meth.ok ())
        {
          octave_value_list args;

          args(1) = make_idx_args (type, idx, "subsref");

          m_count++;
          args(0) = octave_value (this);

          if (nargout <= 0)
            {
              // If the last index type is not '()', the final value of nargout is
              // unknown.  Try to get its value
              if (type.back () != '(')
                {
                  // See if method numArgumentsFromSubscript is defined
                  octave::cdef_method meth_nargout
                    = cls.find_method ("numArgumentsFromSubscript");

                  if (meth_nargout.ok ())
                    {
                      octave_value_list args_nargout (3);

                      args_nargout(0) = args(0);
                      args_nargout(1) = args(1);
                      // FIXME: Third argument should be one of the possible values of
                      //        the matlab.mixin.util.IndexingContext enumeration class.
                      args_nargout(2) = octave_value (Matrix ());
                      retval = meth_nargout.execute (args_nargout, 1, true,
                                                    "numArgumentsFromSubscript");

                      nargout = retval(0).strict_int_value
                        ("subsref: return value of 'numArgumentsFromSubscript' must be integer");
                    }
                  else
                    {
                      // Method numArgumentsFromSubscript undefined.  Attempt to set up
                      // a proper value for nargout at least in the simple case where the
                      // cs-list-type expression - i.e., {} or ().x, is the leading one.

                      // Set up a proper nargout for the subsref call by calling numel.
                      octave_value_list tmp;
                      int nout;
                      if (type[0] != '.')
                        tmp = idx.front ();

                      nout = xnumel (tmp);
                      // Take nout as nargout for subsref, unless the index expression
                      // is a whole sentence starting with the form id.member and id is
                      // one element (in that case, nargout remains 0).
                      if (type[0] != '.' || nout != 1 || nargout < 0)
                        nargout = nout;
                    }
                }
              else if (nargout < 0)
                nargout = 1;
            }

          retval = meth.execute (args, nargout, true, "subsref");

          // Since we're handling subsref, if the list has more than one element
          // and the caller to subsref accepts more that one output, return
          // the elements as a comma-separated list so that we can pass it to the
          // evaluator
          if (retval.length () > 1 && (nargout < 0 || nargout > 1))
            {
              if (nargout <= 0 || nargout >= retval.length ())
                // Take the whole list
                retval = octave_value (retval);
              else
                // Take nargout elements of the list
                retval = octave_value (retval.slice (0, nargout));
            }

          return retval;
        }
    }

  // At this point, the default subsref mechanism must be used.

  retval = m_object.subsref (type, idx, nargout, skip, octave::cdef_class ());

  if (type.length () > skip && idx.size () > skip)
    retval = retval(0).next_subsref (nargout, type, idx, skip);

  return retval;
}

octave_value
octave_classdef::subsref (const std::string& type,
                          const std::list<octave_value_list>& idx,
                          bool auto_add)
{
  std::size_t skip = 0;
  octave_value_list retval;

  // This variant of subsref is used to create temporary values when doing
  // assignment with multi-level indexing.  AFAIK this is only used for internal
  // purpose (not sure we should even implement this).

  octave::cdef_class cls = m_object.get_class ();

  if (! in_class_method (cls))
    {
      octave::cdef_method meth = cls.find_method ("subsref");

      if (meth.ok ())
        {
          octave_value_list args;

          args(1) = make_idx_args (type, idx, "subsref");

          m_count++;
          args(0) = octave_value (this);

          retval = meth.execute (args, 1, true, "subsref");

          return retval.length () > 0 ? retval(0) : octave_value ();
        }
    }

  retval = m_object.subsref (type, idx, 1, skip,
                             octave::cdef_class (), auto_add);

  if (type.length () > skip && idx.size () > skip)
    retval = retval(0).next_subsref (1, type, idx, skip);

  return retval.length () > 0 ? retval(0) : octave_value ();
}

octave_value
octave_classdef::subsasgn (const std::string& type,
                           const std::list<octave_value_list>& idx,
                           const octave_value& rhs)
{
  octave_value retval;

  octave::cdef_class cls = m_object.get_class ();

  if (! in_class_method (cls) && ! called_from_builtin ())
    {
      octave::cdef_method meth = cls.find_method ("subsasgn");

      if (meth.ok ())
        {
          octave_value_list args;

          args(1) = make_idx_args (type, idx, "subsasgn");

          m_count++;
          args(0) = octave_value (this);
          args(2) = rhs;

          octave_value_list retlist;

          retlist = meth.execute (args, 1, true, "subsasgn");

          if (retlist.empty ())
            error ("overloaded method 'subsasgn' did not return any value");

          retval = retlist(0);
        }
    }

  if (! retval.is_defined ())
    retval = m_object.subsasgn (type, idx, rhs);

  return retval;
}

octave_value
octave_classdef::undef_subsasgn (const std::string& type,
                                 const std::list<octave_value_list>& idx,
                                 const octave_value& rhs)
{
  if (type.length () == 1 && type[0] == '(')
    {
      m_object = m_object.make_array ();

      return subsasgn (type, idx, rhs);
    }
  else
    return octave_base_value::undef_subsasgn (type, idx, rhs);

  return octave_value ();
}

Matrix
octave_classdef::size ()
{
  octave::cdef_class cls = m_object.get_class ();

  if (! in_class_method (cls) && ! called_from_builtin ())
    {
      octave::cdef_method meth = cls.find_method ("size");

      if (meth.ok ())
        {
          m_count++;
          octave_value_list args (1, octave_value (this));

          octave_value_list lv = meth.execute (args, 1, true, "size");
          if (lv.length () <= 0
              || ! lv(0).is_matrix_type () || ! lv(0).dims ().isvector ())
            error ("%s.size: invalid return value", class_name ().c_str ());

          return lv(0).matrix_value ();
        }
    }

  return octave_base_value::size ();
}

octave_idx_type
octave_classdef::xnumel (const octave_value_list& idx)
{
  octave_idx_type retval = -1;

  // FIXME: This method is only used in subsref and subsasgn operations, to find
  // out the number of elements in the cs-list corresponding to the subsref
  // output or the subsasgn lvalue.
  // This method currently calls the classdef's numel method to do its task, but
  // this is incompatible with Matlab.  Matlab calls numArgumentsFromSubscript
  // for that purpose.  We cannot call numArgumentsFromSubscript here because that
  // method needs all the information about the indices of the subsref/subsasgn
  // operation (possibly multiple levels of indexing of different types)

  octave::cdef_class cls = m_object.get_class ();

  if (! in_class_method (cls) && ! called_from_builtin ())
    {
      octave::cdef_method meth = cls.find_method ("numel");

      if (meth.ok ())
        {
          octave_value_list args (idx.length () + 1, octave_value ());

          m_count++;
          args(0) = octave_value (this);

          for (octave_idx_type i = 0; i < idx.length (); i++)
            args(i+1) = idx(i);

          // Temporarily set lvalue list of current statement to NULL, to avoid
          // using that list for the execution of the method "numel"
          octave::interpreter& interp = octave::__get_interpreter__ ();
          octave::tree_evaluator& tw = interp.get_evaluator();

          octave::unwind_action act ([&tw] (const std::list<octave::octave_lvalue> *lvl)
          {
            tw.set_lvalue_list (lvl);
          }, tw.lvalue_list ());
          tw.set_lvalue_list (nullptr);

          octave_value_list lv = meth.execute (args, 1, true, "numel");
          if (lv.length () != 1 || ! lv(0).is_scalar_type ())
            error ("@%s/numel: invalid return value", cls.get_name ().c_str ());

          retval = lv(0).idx_type_value (true);

          return retval;
        }
    }

  retval = octave_base_value::xnumel (idx);

  return retval;
}

bool
octave_classdef::maybe_dispatch_isequal (const octave_value_list& args,
                                         bool nan_equal, bool& handled) const
{
  handled = false;

  octave::cdef_class cls = m_object.get_class ();

  if (in_class_method (cls) || called_from_builtin ())
    return false;

  std::string method_name = nan_equal ? "isequaln" : "isequal";
  octave::cdef_method meth = cls.find_method (method_name);

  if (! meth.ok ())
    return false;

  // For numeric and logical arguments the implicit enumeration method
  // would convert the members to values and call isequal or isequaln
  // again.  Let octave_value compare those values at the current depth.
  // Keep the method for comparisons by name and for user overloads.
  if (! cls.builtin_base ().empty ()
      && meth.get_function ().is_builtin_function ())
    {
      auto indices = std::views::iota (octave_idx_type (0), args.length ());
      auto by_value = [&args] (octave_idx_type k)
        { return args(k).isnumeric () || args(k).islogical (); };

      if (std::ranges::all_of (indices, by_value))
        return false;
    }

  handled = true;

  octave_value_list retlist
    = meth.execute (args, 1, true, method_name);
  if (retlist.empty ())
    error ("@%s/%s: invalid return value", class_name ().c_str (),
           method_name.c_str ());

  return retlist(0).is_true ();
}

// Read a stored property without checking its access restrictions.
// Propagate getter errors, including errors from the recursion limit.

static octave_value
property_value (const octave::cdef_class::stored_property& prop,
                const octave::cdef_object& obj)
{
  if (const auto *name = std::get_if<std::string> (&prop))
    return obj.get (*name);

  const auto& getter = std::get<octave::cdef_property> (prop);
  octave_value retval = getter.get_value (obj, false);

  if (retval.is_undefined ())
    error ("get method of property '%s' of class '%s' returned no value",
           getter.get_name ().c_str (), obj.class_name ().c_str ());

  return retval;
}

bool
octave_classdef::isequal (const octave_value_list& others, bool nan_equal,
                          int max_recursion_depth) const
{
  octave::cdef_class cls = m_object.get_class ();

  if (! cls.ok ())
    return false;

  octave_idx_type n_others = others.length ();

  // A scalar object and a one-element object array can have the same
  // dimensions but different internal representations.  Normalize every
  // operand to an array of scalar objects so the comparison below handles
  // both forms and can recognize references to the same handle object.
  auto object_elements = [] (const octave::cdef_object& obj)
    {
      return obj.is_array ()
             ? obj.array_value ()
             : Array<octave::cdef_object> (dim_vector (1, 1), obj);
    };

  std::vector<Array<octave::cdef_object>> other_elements;
  other_elements.reserve (n_others);

  for (octave_idx_type k = 0; k < n_others; k++)
    {
      if (! others(k).is_classdef_object ())
        return false;

      octave::cdef_object other_object
        = others(k).classdef_object_value ()->get_object ();
      octave::cdef_class other_cls = other_object.get_class ();

      if (! other_cls.ok () || cls != other_cls
          || m_object.dims () != other_object.dims ())
        return false;

      other_elements.push_back (object_elements (other_object));
    }

  const Array<octave::cdef_object> elements = object_elements (m_object);

  // Compare the stored instance properties, by the value that the get method
  // of a property returns if it has one, as Matlab does.  Skip Dependent,
  // Abstract, and Constant properties.  Nested comparisons may invoke equality
  // overloads.  Cache this list so scalar-object comparisons do not repeatedly
  // walk the class ancestry.
  // The local cls value holds a counted reference to the class representation,
  // so re-entrant user code cannot destroy the referenced vector.
  const std::vector<octave::cdef_class::stored_property>& properties
    = cls.get_stored_properties ();

  // Reuse one list for the property values of all remaining operands.
  octave_value_list values (n_others);

  const bool is_enumeration = cls.is_enumeration ();

  for (octave_idx_type i = 0; i < elements.numel (); i++)
    {
      const octave::cdef_object& element = elements(i);

      // Read element i from each array through a const reference.  Using
      // the writable Array index operator would copy shared array storage.
      const auto peers = std::views::transform
        (other_elements, [i] (const auto& array) -> const auto&
         { return array(i); });

      auto same_object = [&element] (const auto& other)
        { return element.is (other); };

      // Each class, property, method, and package has a single metaclass
      // object, and these objects refer to each other.  Compare them by
      // identity instead of by their properties.
      if (element.is_meta_object ())
        {
          if (! std::ranges::all_of (peers, same_object))
            return false;

          continue;
        }

      // A member of an enumeration class is identified by its name, not by
      // its properties, because two members can hold equal property values.
      if (is_enumeration)
        {
          const std::string name = element.enum_member_name ();

          for (const auto& other : peers)
            if (other.enum_member_name () != name)
              return false;

          // An object has no member name until its constructor returns.
          // Compare the properties of such objects instead.
          if (! name.empty ())
            continue;
        }

      // Skip property comparisons only when every corresponding element
      // refers to the same handle.  Otherwise, nested equality overloads
      // must receive every property value in the original operand order,
      // including values from repeated handles.
      // A cycle closes when the same ordered tuple of handles is already
      // being compared by the same function.  Keep only active comparisons
      // so that returning or throwing never leaves a cached result behind.
      struct handle_comparison
      {
        const octave::cdef_object& first;
        decltype (peers) rest;
        bool nan_equal;
        const handle_comparison *previous;

        bool in_progress () const
        {
          for (auto p = previous; p; p = p->previous)
            if (nan_equal == p->nan_equal && first.is (p->first)
                && std::ranges::equal (rest, p->rest, &octave::cdef_object::is))
              return true;

          return false;
        }
      };

      static thread_local const handle_comparison *active = nullptr;
      const handle_comparison current {element, peers, nan_equal, active};
      octave::unwind_protect_var restore_active (active);
      if (element.is_handle_object ())
        {
          if (std::ranges::all_of (peers, same_object)
              || current.in_progress ())
            continue;

          active = &current;
        }

      for (const auto& prop : properties)
        {
          octave_value value = property_value (prop, element);
          octave_idx_type k = 0;

          for (const auto& other : peers)
            values(k++) = property_value (prop, other);

          if (! value.isequal (values, nan_equal, max_recursion_depth))
            return false;
        }
    }

  return true;
}

octave_value
octave_classdef::reshape (const dim_vector& new_dims) const
{
  octave_value retval;

  octave::cdef_class cls = m_object.get_class ();

  if (! in_class_method (cls) && ! called_from_builtin ())
    {
      octave::cdef_method meth = cls.find_method ("reshape");

      if (meth.ok ())
        {
          octave_value_list args;

          args(0) = octave::to_ov (m_object.clone ());
          args(1) = new_dims.as_array ();

          octave_value_list retlist;

          retlist = meth.execute (args, 1, true, "reshape");

          if (retlist.empty ())
            error ("overloaded method 'reshape' did not return any value");

          retval = retlist(0);
        }
    }

  if (! retval.is_defined ())
    retval = m_object.reshape (new_dims);

  return retval;
}

void
octave_classdef::print (std::ostream& os, bool)
{
  print_raw (os);
}

// Return the dimensions that the size function gives for OBJ, which are those
// of its own size method if the class defines one.  Matlab shows these when it
// displays an object.

static dim_vector
size_dims (const octave::cdef_object& obj)
{
  octave_value ov = octave::to_ov (obj);

  Matrix sz = ov.size ();

  if (sz.numel () < 2)
    return obj.dims ();

  dim_vector dv = dim_vector::alloc (sz.numel ());

  for (octave_idx_type i = 0; i < dv.ndims (); i++)
    dv(i) = sz(i);

  return dv;
}

// The members of an enumeration class are shown by their names, as in
// Matlab: the class goes with the name of the variable, and disp shows only
// the names, row by row, each in a column as wide as the longest name plus
// four.

static bool
is_enum_object (const octave::cdef_object& obj)
{
  octave::cdef_class cls = obj.get_class ();

  return cls.ok () && cls.is_enumeration ();
}

bool
octave_classdef::is_enum_value () const
{
  return is_enum_object (m_object);
}

bool
octave_classdef::print_name_tag (std::ostream& os,
                                 const std::string& name) const
{
  // A class with its own disp method shows what that method shows.

  if (! is_enum_object (m_object)
      || m_object.get_class ().find_method ("disp").ok ())
    return octave_base_value::print_name_tag (os, name);

  indent (os);
  os << name << " =";
  newline (os);
  if (! Vcompact_format)
    newline (os);

  increment_indent_level ();
  indent (os);

  dim_vector dv = m_object.dims ();

  if (dv.numel () == 0)
    os << dv.str () << " empty " << class_name () << " enumeration.";
  else if (dv.numel () == 1)
    os << class_name () << " enumeration";
  else
    os << dv.str () << " " << class_name () << " enumeration array";

  newline (os);
  if (! Vcompact_format && dv.numel () > 0)
    newline (os);

  decrement_indent_level ();

  return true;
}

// The rows of names that display shows for the NR-by-NC page of the members
// in ARR that starts at OFFSET, each name in a column of WIDTH plus four.

static std::vector<std::string>
enum_name_rows (const Array<octave::cdef_object>& arr, octave_idx_type nr,
                octave_idx_type nc, octave_idx_type offset, std::size_t width)
{
  std::vector<std::string> rows;

  for (octave_idx_type i = 0; i < nr; i++)
    {
      std::string line;

      for (octave_idx_type j = 0; j < nc; j++)
        {
          std::string nm = arr.xelem (offset + i + j*nr).enum_member_name ();

          line += nm;

          if (j < nc - 1)
            line += std::string (width + 4 - nm.size (), ' ');
        }

      rows.push_back (line);
    }

  return rows;
}

void
octave_classdef::print_raw (std::ostream& os, bool) const
{
  octave::cdef_class cls = m_object.get_class ();

  if (is_enum_object (m_object))
    {
      // An array of more than two dimensions is shown page by page, each
      // page tagged as Octave tags the pages of a numeric array.

      Array<octave::cdef_object> arr = m_object.array_value ();

      dim_vector dv = arr.dims ();

      octave_idx_type nr = dv(0);
      octave_idx_type nc = dv(1);
      octave_idx_type page_size = nr * nc;
      octave_idx_type npages = (page_size > 0 ? arr.numel () / page_size : 0);

      std::size_t width = 0;

      for (octave_idx_type i = 0; i < arr.numel (); i++)
        width = std::max (width, arr.xelem (i).enum_member_name ().size ());

      for (octave_idx_type p = 0; p < npages; p++)
        {
          if (dv.ndims () > 2)
            {
              std::string tag = "ans(:,:";

              octave_idx_type rest = p;

              for (int k = 2; k < dv.ndims (); k++)
                {
                  tag += ',' + std::to_string (rest % dv(k) + 1);
                  rest /= dv(k);
                }

              indent (os);
              os << tag << ") =";
              newline (os);
              if (! Vcompact_format)
                newline (os);
            }

          increment_indent_level ();
          increment_indent_level ();

          for (const auto& line : enum_name_rows (arr, nr, nc, p * page_size,
                                                  width))
            {
              indent (os);
              os << line;
              newline (os);
            }

          decrement_indent_level ();
          decrement_indent_level ();

          if (dv.ndims () > 2 && p < npages - 1 && ! Vcompact_format)
            newline (os);
        }

      return;
    }

  if (cls.ok ())
    {
      bool is_array = m_object.is_array ();

      std::map<octave::property_key, octave::cdef_property> property_map
        = cls.get_property_map (octave::cdef_class::member_mode::all_visible);

      // STL vector of references of properties to print
      std::vector<std::reference_wrapper<const octave::cdef_property>> props_to_print;

      std::size_t max_len = 0;
      std::size_t num_props = 0;
      for (const auto& pname_prop : property_map)
        {
          const octave::cdef_property& prop = pname_prop.second;

          const std::string nm = prop.get_name ();

          octave_value acc = prop.get ("GetAccess");

          if (! acc.is_string () || acc.string_value () != "public")
            continue;

          octave_value hid = prop.get ("Hidden");

          if (hid.bool_value ())
            continue;

          num_props++;
          props_to_print.push_back (prop);

          std::size_t sz = nm.size ();

          if (sz > max_len)
            max_len = sz;
        }

      // As in Matlab, the header gives the size that the size function
      // returns, and only when that is not 1x1.

      increment_indent_level ();

      indent (os);

      dim_vector dv = size_dims (m_object);

      if (dv.numel () == 1 && dv.ndims () == 2)
        os << class_name ();
      else
        {
          if (dv.ndims () > 4)
            os << dv.ndims () << "-D";
          else
            os << dv.str ();

          os << " " << class_name () << " array";
        }

      if (num_props == 0)
      {
        os << " with no properties.";
        newline (os);
      }
      else
      {
        os << " with properties:";
        newline (os);
        if (! Vcompact_format)
          newline (os);
      }

      increment_indent_level ();

      for (const octave::cdef_property& prop : props_to_print)
        {
          const std::string nm = prop.get_name ();

          indent (os);

          if (is_array)
            os << "  " << nm;
          else
            {
              os << std::setw (max_len+2) << nm << ": ";

              octave_value val = prop.get_value (m_object, false);

              val.short_disp (os);
            }

          newline (os);
        }

      decrement_indent_level ();
      decrement_indent_level ();
    }
}

void
octave_classdef::short_disp (std::ostream& os) const
{
  // A single enumeration member is shown by its name, as in Matlab.

  if (is_enum_object (m_object) && m_object.dims ().numel () == 1)
    {
      os << m_object.array_value ()(0).enum_member_name ();
      return;
    }

  // As in Matlab, give the size that the size function returns.

  os << "[" << size_dims (m_object).str () << " " << class_name () << "]";
}

//! The values of a member, or of an array of members, of an enumeration
//! class derived from a built-in class, as an array of that class, or an
//! undefined value for any other object.
octave_value
octave_classdef::builtin_value () const
{
  builtin_type_t btyp = builtin_type ();

  if (btyp == btyp_unknown)
    return octave_value ();

  if (! m_object.is_array ())
    return m_object.builtin_value ();

  Array<octave::cdef_object> arr = m_object.array_value ();

  octave_idx_type n = arr.numel ();

  switch (btyp)
    {
#define BUILTIN_VALUE_ARRAY(BTYP, NDA, FCN)                             \
    case BTYP:                                                          \
      {                                                                 \
        NDA val (arr.dims ());                                          \
                                                                        \
        for (octave_idx_type i = 0; i < n; i++)                         \
          val.xelem (i) = arr.xelem (i).builtin_value ().FCN ();        \
                                                                        \
        return octave_value (val);                                      \
      }

      BUILTIN_VALUE_ARRAY (btyp_double, NDArray, double_value)
      BUILTIN_VALUE_ARRAY (btyp_float, FloatNDArray, float_value)
      BUILTIN_VALUE_ARRAY (btyp_int8, int8NDArray, int8_scalar_value)
      BUILTIN_VALUE_ARRAY (btyp_int16, int16NDArray, int16_scalar_value)
      BUILTIN_VALUE_ARRAY (btyp_int32, int32NDArray, int32_scalar_value)
      BUILTIN_VALUE_ARRAY (btyp_int64, int64NDArray, int64_scalar_value)
      BUILTIN_VALUE_ARRAY (btyp_uint8, uint8NDArray, uint8_scalar_value)
      BUILTIN_VALUE_ARRAY (btyp_uint16, uint16NDArray, uint16_scalar_value)
      BUILTIN_VALUE_ARRAY (btyp_uint32, uint32NDArray, uint32_scalar_value)
      BUILTIN_VALUE_ARRAY (btyp_uint64, uint64NDArray, uint64_scalar_value)
      BUILTIN_VALUE_ARRAY (btyp_bool, boolNDArray, bool_value)

#undef BUILTIN_VALUE_ARRAY

    default:
      return octave_value ();
    }
}

builtin_type_t
octave_classdef::builtin_type () const
{
  if (! m_object.ok ())
    return btyp_unknown;

  std::string base = m_object.get_class ().builtin_base ();

  if (base.empty ())
    return btyp_unknown;

  for (int i = 0; i < btyp_num_types; i++)
    if (btyp_class_name[i] == base)
      return static_cast<builtin_type_t> (i);

  return btyp_unknown;
}

//! The truth value of an object, as in Matlab: what the logical method of its
//! class returns for it, or without one the value of an object whose class
//! derives from a built-in class.  It is an error for any other object.
bool
octave_classdef::is_true () const
{
  octave::cdef_method meth = m_object.get_class ().find_method ("logical");

  if (meth.ok ())
    {
      if (meth.check_access ())
        {
          octave_value_list retval
            = meth.execute (ovl (octave::to_ov (m_object)), 1, true, "logical");

          if (retval.length () > 0 && retval(0).islogical ()
              && ! retval(0).isobject ())
            return retval(0).is_true ();
        }
    }
  else
    {
      octave_value val = builtin_value ();

      if (val.is_defined ())
        return val.is_true ();
    }

  err_invalid_conversion (class_name () + " object", "logical value");
}

octave_value
octave_classdef::all (int dim) const
{
  octave_value val = builtin_value ();

  return val.is_defined () ? val.all (dim) : octave_base_value::all (dim);
}

octave_value
octave_classdef::any (int dim) const
{
  octave_value val = builtin_value ();

  return val.is_defined () ? val.any (dim) : octave_base_value::any (dim);
}

#define FORWARD_TO_BUILTIN_VALUE_ARG(TYPE, FCN)                         \
  TYPE                                                                  \
  octave_classdef::FCN (bool flag) const                                \
  {                                                                     \
    octave_value val = builtin_value ();                                \
                                                                        \
    return (val.is_defined () ? val.FCN (flag)                          \
            : octave_base_value::FCN (flag));                           \
  }

FORWARD_TO_BUILTIN_VALUE_ARG (double, double_value)
FORWARD_TO_BUILTIN_VALUE_ARG (float, float_value)
FORWARD_TO_BUILTIN_VALUE_ARG (Matrix, matrix_value)
FORWARD_TO_BUILTIN_VALUE_ARG (FloatMatrix, float_matrix_value)
FORWARD_TO_BUILTIN_VALUE_ARG (NDArray, array_value)
FORWARD_TO_BUILTIN_VALUE_ARG (FloatNDArray, float_array_value)
FORWARD_TO_BUILTIN_VALUE_ARG (Complex, complex_value)
FORWARD_TO_BUILTIN_VALUE_ARG (FloatComplex, float_complex_value)
FORWARD_TO_BUILTIN_VALUE_ARG (ComplexMatrix, complex_matrix_value)
FORWARD_TO_BUILTIN_VALUE_ARG (FloatComplexMatrix, float_complex_matrix_value)
FORWARD_TO_BUILTIN_VALUE_ARG (ComplexNDArray, complex_array_value)
FORWARD_TO_BUILTIN_VALUE_ARG (FloatComplexNDArray, float_complex_array_value)
FORWARD_TO_BUILTIN_VALUE_ARG (bool, bool_value)
FORWARD_TO_BUILTIN_VALUE_ARG (boolMatrix, bool_matrix_value)
FORWARD_TO_BUILTIN_VALUE_ARG (boolNDArray, bool_array_value)
FORWARD_TO_BUILTIN_VALUE_ARG (octave::idx_vector, index_vector)

#undef FORWARD_TO_BUILTIN_VALUE_ARG

#define FORWARD_TO_BUILTIN_VALUE(TYPE, FCN)                             \
  TYPE                                                                  \
  octave_classdef::FCN () const                                         \
  {                                                                     \
    octave_value val = builtin_value ();                                \
                                                                        \
    return val.is_defined () ? val.FCN () : octave_base_value::FCN ();  \
  }

FORWARD_TO_BUILTIN_VALUE (octave_idx_type, nnz)
FORWARD_TO_BUILTIN_VALUE (octave_int8, int8_scalar_value)
FORWARD_TO_BUILTIN_VALUE (octave_int16, int16_scalar_value)
FORWARD_TO_BUILTIN_VALUE (octave_int32, int32_scalar_value)
FORWARD_TO_BUILTIN_VALUE (octave_int64, int64_scalar_value)
FORWARD_TO_BUILTIN_VALUE (octave_uint8, uint8_scalar_value)
FORWARD_TO_BUILTIN_VALUE (octave_uint16, uint16_scalar_value)
FORWARD_TO_BUILTIN_VALUE (octave_uint32, uint32_scalar_value)
FORWARD_TO_BUILTIN_VALUE (octave_uint64, uint64_scalar_value)
FORWARD_TO_BUILTIN_VALUE (int8NDArray, int8_array_value)
FORWARD_TO_BUILTIN_VALUE (int16NDArray, int16_array_value)
FORWARD_TO_BUILTIN_VALUE (int32NDArray, int32_array_value)
FORWARD_TO_BUILTIN_VALUE (int64NDArray, int64_array_value)
FORWARD_TO_BUILTIN_VALUE (uint8NDArray, uint8_array_value)
FORWARD_TO_BUILTIN_VALUE (uint16NDArray, uint16_array_value)
FORWARD_TO_BUILTIN_VALUE (uint32NDArray, uint32_array_value)
FORWARD_TO_BUILTIN_VALUE (uint64NDArray, uint64_array_value)
FORWARD_TO_BUILTIN_VALUE (octave_value, as_double)
FORWARD_TO_BUILTIN_VALUE (octave_value, as_single)
FORWARD_TO_BUILTIN_VALUE (octave_value, as_int8)
FORWARD_TO_BUILTIN_VALUE (octave_value, as_int16)
FORWARD_TO_BUILTIN_VALUE (octave_value, as_int32)
FORWARD_TO_BUILTIN_VALUE (octave_value, as_int64)
FORWARD_TO_BUILTIN_VALUE (octave_value, as_uint8)
FORWARD_TO_BUILTIN_VALUE (octave_value, as_uint16)
FORWARD_TO_BUILTIN_VALUE (octave_value, as_uint32)
FORWARD_TO_BUILTIN_VALUE (octave_value, as_uint64)

#undef FORWARD_TO_BUILTIN_VALUE

octave_value
octave_classdef::map (unary_mapper_t umap) const
{
  octave_value val = builtin_value ();

  return val.is_defined () ? val.map (umap) : octave_base_value::map (umap);
}

octave_value
builtin_value_or_self (const octave_value& val)
{
  if (val.is_classdef_object ())
    {
      octave_value bval = val.classdef_object_value ()->builtin_value ();

      if (bval.is_defined ())
        return bval;
    }

  return val;
}

octave_value
octave_classdef::sort (octave_idx_type dim, sortmode mode) const
{
  Array<octave_idx_type> sidx;

  return sort (sidx, dim, mode);
}

//! The values by which members of an enumeration class sort: for a class
//! derived from a built-in class their values, and otherwise the position of
//! each member in the definition of the class.  Undefined for an object of
//! any other class.
octave_value
octave_classdef::sort_key () const
{
  octave_value val = builtin_value ();

  if (val.is_defined ())
    return val;

  octave::cdef_class cls = m_object.get_class ();

  if (! (cls.ok () && cls.is_enumeration ()))
    return octave_value ();

  std::map<std::string, double> pos;
  double k = 1;
  for (const auto& nm : cls.enum_member_names ())
    pos.emplace (nm, k++);

  Array<octave::cdef_object> arr
    = (m_object.is_array () ? m_object.array_value ()
       : Array<octave::cdef_object> (dim_vector (1, 1), m_object));

  NDArray key (arr.dims ());
  for (octave_idx_type i = 0; i < arr.numel (); i++)
    key(i) = pos[arr.xelem (i).enum_member_name ()];

  return octave_value (key);
}

//! Sort a member, or an array of members, of an enumeration class along
//! dimension @p dim, returning the members in that order and their positions
//! in @p sidx.  Members of a class derived from a built-in class sort by
//! value, and other members in the order in which their class defines them.
octave_value
octave_classdef::sort (Array<octave_idx_type>& sidx, octave_idx_type dim,
                       sortmode mode) const
{
  octave_value val = sort_key ();

  if (val.is_undefined ())
    return octave_base_value::sort (sidx, dim, mode);

  val.sort (sidx, dim, mode);

  if (! m_object.is_array ())
    return octave_value (new octave_classdef (m_object));

  // Element I of the result is the element of the same position along every
  // other dimension and at position SIDX(I) along DIM.

  Array<octave::cdef_object> arr = m_object.array_value ();

  const dim_vector& dv = arr.dims ();

  octave_idx_type stride = 1;
  for (octave_idx_type k = 0; k < dim && k < dv.ndims (); k++)
    stride *= dv(k);

  octave_idx_type len = (dim < dv.ndims () ? dv(dim) : 1);

  Array<octave::cdef_object> out (dv);

  for (octave_idx_type i = 0; i < arr.numel (); i++)
    {
      octave_idx_type pos = (i / stride) % len;

      out.xelem (i) = arr.xelem (i + (sidx.xelem (i) - pos) * stride);
    }

  return octave::to_ov (octave::cdef_object (out, m_object.get_class ()));
}

//! Members of an enumeration class not derived from a built-in class have no
//! order of their own: sort and sortrows use the order of the definition, but
//! issorted, like the relational operators, is not defined for them.
static void
err_enum_unordered (const octave::cdef_object& obj, const char *who)
{
  octave::cdef_class cls = obj.get_class ();

  if (cls.ok () && cls.is_enumeration ())
    error ("%s: not defined for members of the enumeration class '%s'", who,
           cls.get_name ().c_str ());
}

sortmode
octave_classdef::issorted (sortmode mode) const
{
  octave_value val = builtin_value ();

  if (val.is_defined ())
    return val.issorted (mode);

  err_enum_unordered (m_object, "issorted");

  return octave_base_value::issorted (mode);
}

//! The order of the rows of an array of members of an enumeration class, as
//! for sort.
Array<octave_idx_type>
octave_classdef::sort_rows_idx (sortmode mode) const
{
  octave_value val = sort_key ();

  return (val.is_defined () ? val.sort_rows_idx (mode)
          : octave_base_value::sort_rows_idx (mode));
}

sortmode
octave_classdef::is_sorted_rows (sortmode mode) const
{
  octave_value val = builtin_value ();

  if (val.is_defined ())
    return val.is_sorted_rows (mode);

  err_enum_unordered (m_object, "issorted");

  return octave_base_value::is_sorted_rows (mode);
}

bool
octave_classdef::is_instance_of (const std::string& cls_name) const
{
  // The built-in class that an enumeration class derives from is not
  // registered.

  if (m_object.ok ())
    {
      std::string base = m_object.get_class ().builtin_base ();

      if (! base.empty () && cls_name == base)
        return true;
    }

  octave::cdef_class cls = octave::lookup_class (cls_name, false, false);

  if (cls.ok ())
    return is_superclass (cls, m_object.get_class ());

  return false;
}

octave_value
octave_classdef::superclass_ref (const std::string& meth,
                                 const std::string& cls)
{
  return octave_value (new octave_classdef_superclass_ref (meth, cls));
}

octave_value
octave_classdef::metaclass_query (const std::string& cls)
{
  return octave::to_ov (octave::lookup_class (cls));
}

bool
octave_classdef_meta::is_classdef_method (const std::string& cname) const
{
  bool retval = false;

  if (m_object.is_method ())
    {
      if (cname.empty ())
        retval = true;
      else
        {
          octave::cdef_method meth (m_object);

          return meth.is_defined_in_class (cname);
        }
    }

  return retval;
}

bool
octave_classdef_meta::is_classdef_constructor (const std::string& cname) const
{
  bool retval = false;

  if (m_object.is_class ())
    {
      if (cname.empty ())
        retval = true;
      else
        {
          octave::cdef_class cls (m_object);

          if (cls.get_name () == cname)
            retval = true;
        }
    }
  else if (m_object.is_method ())
    {
      octave::cdef_method meth (m_object);

      if (meth.is_constructor ())
        {
          std::string meth_name = meth.get_name ();

          // Only consider METH to be a constructor if the dispatch
          // class CNAME is the same as or derived from the class of
          // METH.

          if (cname == meth_name)
            retval = true;
          else
            {
              octave::cdef_class meth_cls = octave::lookup_class (meth_name, false, false);
              octave::cdef_class dispatch_cls = octave::lookup_class (cname, false, false);

              retval = octave::is_superclass (meth_cls, dispatch_cls);
            }
        }
    }

  return retval;
}

std::string
octave_classdef_meta::doc_string (const std::string& meth_name) const
{
  if (m_object.is_class ())
    {
      octave::cdef_class cls (m_object);

      if (meth_name.empty ())
        return cls.doc_string ();

      octave::cdef_method cdef_meth = cls.find_method (meth_name);

      if (cdef_meth.ok ())
        return cdef_meth.get_doc_string ();
    }

  return "";
}

std::string
octave_classdef_meta::file_name () const
{
  if (m_object.is_class ())
    {
      octave::cdef_class cls (m_object);

      return cls.file_name ();
    }
  else if (m_object.is_method ())
    {
      octave::cdef_method meth (m_object);

      octave_value ov_fcn = meth.get_function ();

      // A method defined in a file of its own is read from that file only
      // when it is first called.  Until then the class holds just its
      // signature, so find the file without reading it.

      if (meth.is_external () && octave::is_dummy_method (ov_fcn))
        {
          std::string cls_name = meth.get_defining_class ().get_name ();
          std::string pack_name;

          std::size_t pos = cls_name.rfind ('.');

          if (pos != std::string::npos)
            {
              pack_name = cls_name.substr (0, pos);
              cls_name = cls_name.substr (pos + 1);
            }

          octave::load_path& lp = octave::__get_load_path__ ();

          std::string dir_name;

          return lp.find_method (cls_name, meth.get_name (), dir_name,
                                 pack_name);
        }

      octave_function *fcn = ov_fcn.function_value (true);

      if (fcn)
        return fcn->fcn_file_name ();
    }

  return "";
}

octave_value_list
octave_classdef_superclass_ref::execute (octave::tree_evaluator& tw,
    int nargout,
    const octave_value_list& idx)
{
  octave_value_list retval;

  std::string meth_name;
  bool in_constructor;
  octave::cdef_class ctx;

  ctx = octave::get_class_context (meth_name, in_constructor);

  if (! ctx.ok ())
    error ("superclass calls can only occur in methods or constructors");

  std::string mname = m_method_name;
  std::string cname = m_class_name;

  // CLS is the superclass.  The lookup_class function handles
  // pkg.class names.  The built-in class that an enumeration class derives
  // from is not registered.

  bool builtin_super = (cname == ctx.builtin_base ());

  octave::cdef_class cls
    = (builtin_super
       ? octave::__get_cdef_manager__ ().builtin_superclass (cname)
       : octave::lookup_class (cname));

  if (in_constructor && builtin_super)
    {
      // Calling the constructor of the built-in class sets the value of the
      // object.

      if (! is_constructed_object (tw, mname))
        error ("cannot call superclass constructor with variable '%s'",
               mname.c_str ());

      octave_value sym = tw.varval (mname);

      ctx.set_member_value (octave::to_cdef_ref (sym), idx);

      retval(0) = sym;
    }
  else if (in_constructor)
    {
      if (! is_direct_superclass (cls, ctx))
        error ("'%s' is not a direct superclass of '%s'",
               cname.c_str (), ctx.get_name ().c_str ());

      if (! is_constructed_object (tw, mname))
        error ("cannot call superclass constructor with variable '%s'",
               mname.c_str ());

      octave_value sym = tw.varval (mname);

      cls.run_constructor (octave::to_cdef_ref (sym), idx);

      retval(0) = sym;
    }
  else
    {
      std::size_t pos = mname.find ('.');

      octave::cdef_object obj;

      if (pos != std::string::npos)
        {
          // We are looking at obj.meth.

          std::string oname = m_method_name.substr (0, pos);
          mname = mname.substr (pos + 1);

          octave_value tval = tw.varval (oname);

          // FIXME: Can we only call superclass methods on the current
          // object?  If so, and we are looking at something like
          //
          //   function meth (obj, ...)
          //     obj.meth@superclass (...)
          //
          // Do we need to verify that the object that was passed to
          // meth is the same as the object we find when looking up
          // obj in the expression obj.meth?  If so, what is the right
          // way to perform that check?

          if (tval.is_classdef_object ())
            {
              octave_classdef *cdobj = tval.classdef_object_value ();

              obj = cdobj->get_object ();
            }
        }

      if (mname != meth_name)
        error ("method name mismatch ('%s' != '%s')",
               mname.c_str (), meth_name.c_str ());

      if (! is_strict_superclass (cls, ctx))
        error ("'%s' is not a superclass of '%s'",
               cname.c_str (), ctx.get_name ().c_str ());

      // I see 2 possible implementations here:
      // 1) use cdef_object::subsref with a different class
      //    context; this avoids duplicating code, but
      //    assumes the object is always the first argument
      // 2) lookup the method manually and call
      //    cdef_method::execute; this duplicates part of
      //    logic in cdef_object::subsref, but avoid the
      //    assumption of 1)
      // Not being sure about the assumption of 1), I
      // go with option 2) for the time being.

      octave::cdef_method meth = cls.find_method (meth_name, false);

      if (! meth.ok ())
        error ("no method '%s' found in superclass '%s'",
               meth_name.c_str (), cname.c_str ());

      retval = (obj.ok ()
                ? meth.execute (obj, idx, nargout, true, meth_name)
                : meth.execute (idx, nargout, true, meth_name));
    }

  return retval;
}

bool
octave_classdef_superclass_ref::is_constructed_object (octave::tree_evaluator& tw,
    const std::string& nm)
{
  octave_function *of = tw.current_function ();

  if (of->is_classdef_constructor ())
    {
      octave_user_function *uf = of->user_function_value (true);

      if (uf)
        {
          octave::tree_parameter_list *ret_list = uf->return_list ();

          if (ret_list && ret_list->size () >= 1)
            return (ret_list->front ()->name () == nm);
        }
    }

  return false;
}

OCTAVE_BEGIN_NAMESPACE(octave)

DEFUN (__meta_get_package__, args, ,
       doc: /* -*- texinfo -*-
@deftypefn {} {@var{pkg} =} __meta_get_package__ (@var{pkg_name})
Undocumented internal function.
@end deftypefn */)
{
  if (args.length () != 1)
    print_usage ();

  std::string cname = args(0).xstring_value ("PKG_NAME must be a string");

  return to_ov (lookup_package (cname));
}

DEFUN (metaclass, args, ,
       doc: /* -*- texinfo -*-
@deftypefn {} {@var{metaclass_obj} =} metaclass (obj)
Return the meta.class object corresponding to the class of @var{obj}.
@end deftypefn */)
{
  if (args.length () != 1)
    print_usage ();

  cdef_object obj = to_cdef (args(0));

  return to_ov (obj.get_class ());
}

// FIXME: What about dynamic properties if obj is a scalar, or the
// properties of the class of obj if obj is an array?  Probably there
// should be a function to do this job so that the DEFUN is just a
// simple wrapper.

DEFUN (properties, args, nargout,
       doc: /* -*- texinfo -*-
@deftypefn  {} {} properties (@var{obj})
@deftypefnx {} {} properties (@var{class_name})
@deftypefnx {} {@var{proplist} =} properties (@dots{})
Display or return the public properties for the classdef object @var{obj} or
the named class @var{class_name}.

If an output value is requested, return the list of property names in a cell
array.

Programming Note: Property names are returned if the @code{GetAccess} attribute
is public and if the @code{Hidden} attribute is false.
@seealso{methods}
@end deftypefn */)
{
  if (args.length () != 1)
    print_usage ();

  octave_value arg = args(0);

  std::string class_name;

  if (arg.isobject ())
    class_name = arg.class_name ();
  else if (arg.is_string ())
    class_name = arg.string_value ();
  else
    err_wrong_type_arg ("properties", arg);

  cdef_class cls;

  cls = lookup_class (class_name, false, true);

  if (! cls.ok ())
    error ("invalid class: %s", class_name.c_str ());

  std::map<octave::property_key, cdef_property> property_map =
    cls.get_property_map (cdef_class::member_mode::all_visible);

  std::list<std::string> property_names;

  for (const auto& pname_prop : property_map)
    {
      const cdef_property& prop = pname_prop.second;

      octave_value acc = prop.get ("GetAccess");

      if (! acc.is_string () || acc.string_value () != "public")
        continue;

      octave_value hid = prop.get ("Hidden");

      if (hid.bool_value ())
        continue;

      property_names.push_back (prop.get_name ());
    }

  if (nargout > 0)
    return octave_value (Cell (string_vector (property_names)));

  if (property_names.empty ())
    octave_stdout << "No properties for class " << class_name << ".\n";
  else
    octave_stdout << "properties for class " << class_name << ":\n\n";

  for (const auto& nm : property_names)
    octave_stdout << "  " << nm << "\n";

  octave_stdout << std::endl;

  return octave_value ();
}

/*
%!assert (properties ("inputParser"),
%!        {"CaseSensitive"; "FunctionName"; "KeepUnmatched"; "PartialMatching";
%!         "StructExpand"; "Parameters"; "Results"; "Unmatched";
%!         "UsingDefaults"});
*/

DEFUN (enumeration, args, nargout,
       doc: /* -*- texinfo -*-
@deftypefn  {} {} enumeration @var{class_name}
@deftypefnx {} {} enumeration (@var{obj})
@deftypefnx {} {[@var{m}, @var{s}] =} enumeration (@dots{})
Display or return the members of the enumeration class @var{class_name}, or
of the class of the object @var{obj}.

With no output, list the names of the members.  Otherwise return the members
in a column array @var{m} and their names in a column cell array @var{s}, both
in the order in which the class defines them.  Members defined in an
@code{enumeration} block with the @code{Hidden} attribute are left out.

In a class derived from a built-in class, a name whose value equals that of a
member defined before it is an alias of that member.  The list leaves the
alias out, while @var{s} includes its name and @var{m} the member it refers
to.

For a class that is not an enumeration class, display a message saying so,
or return an empty @var{m} and an empty column cell array @var{s}.
@seealso{isenum, properties, methods}
@end deftypefn */)
{
  if (args.length () != 1)
    print_usage ();

  octave_value arg = args(0);

  std::string class_name;

  if (arg.is_string ())
    class_name = arg.string_value ();
  else
    class_name = arg.class_name ();

  cdef_class cls = lookup_class (class_name, false, true);

  if (! cls.ok () || ! cls.is_enumeration ())
    {
      if (nargout > 0)
        return ovl (Matrix (), Cell (0, 0));

      // A classdef class, a built-in class, or an old-style class with a
      // constructor in an @-folder.

      bool is_class = cls.ok ();

      for (int i = 0; i < btyp_num_types && ! is_class; i++)
        is_class = (class_name == btyp_class_name[i]);

      if (! is_class)
        {
          load_path& lp = __get_load_path__ ();

          is_class = ! lp.find_method (class_name, class_name).empty ();
        }

      if (is_class)
        octave_stdout << "No enumerations for class " << class_name << ".\n\n";
      else
        octave_stdout << "No class '" << class_name << "'.\n";

      return ovl ();
    }

  // Members of an enumeration block with the Hidden attribute are left out.

  std::vector<std::string> names;

  for (const auto& nm : cls.enum_member_names ())
    if (! cls.is_hidden_enum_member (nm))
      names.push_back (nm);

  octave_idx_type n = names.size ();

  if (n == 0)
    {
      if (nargout > 0)
        return ovl (Matrix (), Cell (0, 0));

      octave_stdout << "No enumerations for class " << class_name << ".\n\n";

      return ovl ();
    }

  if (nargout == 0)
    {
      octave_stdout << "enumerations for class " << class_name << ":\n\n";

      // An alias, a member of a class derived from a built-in class with the
      // value of a member defined earlier, is left out.

      bool has_aliases = ! cls.builtin_base ().empty ();

      for (const auto& nm : names)
        if (! has_aliases || cls.enum_member (nm).enum_member_name () == nm)
          octave_stdout << "  " << nm << "\n";

      octave_stdout << std::endl;

      return ovl ();
    }

  Array<cdef_object> arr (dim_vector (n, 1));

  Cell nms (n, 1);

  for (octave_idx_type i = 0; i < n; i++)
    {
      arr(i) = cls.enum_member (names[i]);
      nms(i) = names[i];
    }

  octave_value m = (n == 1 ? to_ov (arr(0)) : to_ov (cdef_object (arr, cls)));

  return ovl (m, nms);
}

/*
%!test
%! [m, s] = enumeration ("double");
%! assert (m, []);
%! assert (s, cell (0, 0));

%!error <Invalid call> enumeration ()
%!error <Invalid call> enumeration ("double", 1)
*/

DEFUN (isenum, args, ,
       doc: /* -*- texinfo -*-
@deftypefn {} {@var{tf} =} isenum (@var{x})
Return true if @var{x} is a member, or an array of members, of an enumeration
class.

An empty array of an enumeration class counts as well.
@seealso{enumeration, isobject}
@end deftypefn */)
{
  if (args.length () != 1)
    print_usage ();

  octave_value arg = args(0);

  if (! arg.is_classdef_object ())
    return ovl (false);

  cdef_class cls = to_cdef (arg).get_class ();

  return ovl (cls.ok () && cls.is_enumeration ());
}

/*
%!assert (isenum (5), false)
%!assert (isenum ("Red"), false)
%!assert (isenum (inputParser ()), false)

%!error <Invalid call> isenum ()
%!error <Invalid call> isenum (1, 2)
*/

// FIXME: Need to implement the -full option.

DEFMETHOD (__methods__, interp, args, ,
           doc: /* -*- texinfo -*-
@deftypefn  {} {[@var{mtds}, @var{found}, @var{from_handle}] =} __methods__ (@var{obj})
@deftypefnx {} {[@var{mtds}, @var{found}, @var{from_handle}] =} __methods__ ("classname")
Implement @code{methods} for Octave class objects and classnames.

@var{from_handle} is true for each method in @var{mtds} that is inherited from
the @code{handle} class.
@seealso{methods}
@end deftypefn */)
{
  // Input validation has already been done in methods.m.
  octave_value arg = args(0);

  std::string class_name;

  if (arg.isobject ())
    class_name = arg.class_name ();
  else if (arg.is_string ())
    class_name = arg.string_value ();
  else
    err_wrong_type_arg ("__methods__", arg);

  string_vector sv;
  bool found = false;
  boolNDArray from_handle;

  if (interpreter::is_built_in_class (class_name))
    {
      symbol_table& symtab = interp.get_symbol_table ();

      std::set<std::string> method_names = symtab.built_in_methods (class_name);

      sv = string_vector (method_names);
      found = ! sv.empty ();
    }
  else
    {
      cdef_class cls = lookup_class (class_name, false, true);

      if (cls.ok ())
        {
          // Find methods for classdef objects.
          std::map<std::string, cdef_method> method_map
            = cls.get_method_map (cdef_class::member_mode::all, true);

          std::list<std::string> method_names;
          std::list<bool> handle_methods;

          for (const auto& nm_mthd : method_map)
            {
              const cdef_method& method = nm_mthd.second;

              octave_value acc = method.get ("Access");

              if (! acc.is_string () || acc.string_value () != "public")
                continue;

              octave_value hid = method.get ("Hidden");

              if (hid.bool_value ())
                continue;

              method_names.push_back (nm_mthd.first);

              // methods prints the methods inherited from "handle" apart from
              // the others, as Matlab does, but returns them all.
              handle_methods.push_back (method.get_defining_class ().get_name ()
                                        == "handle");
            }

          sv = string_vector (method_names);
          from_handle = boolNDArray (dim_vector (sv.numel (), 1));
          std::ranges::copy (handle_methods, from_handle.rwdata ());
          found = true;
        }
      else
        {
          // Find methods for legacy @CLASS objects.
          load_path& lp = interp.get_load_path ();

          sv = string_vector (lp.methods (class_name));
          found = ! sv.empty ();
        }
    }

  Cell mtds (sv);

  if (from_handle.dims () != mtds.dims ())
    from_handle = boolNDArray (mtds.dims (), false);

  return ovl (mtds, found, from_handle);
}

/*
// BIST tests are in file methods.m
%!assert (1)
*/

OCTAVE_END_NAMESPACE(octave)
