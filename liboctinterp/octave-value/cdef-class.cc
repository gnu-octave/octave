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
#include <vector>

#include "mappers.h"
#include "oct-string.h"
#include "unwind-prot.h"

#include "cdef-class.h"
#include "cdef-manager.h"
#include "cdef-method.h"
#include "cdef-package.h"
#include "cdef-property.h"
#include "cdef-utils.h"
#include "errwarn.h"
#include "interpreter-private.h"
#include "interpreter.h"
#include "load-path.h"
#include "ov-builtin.h"
#include "ov-classdef.h"
#include "ov-fcn-handle.h"
#include "ov-usr-fcn.h"
#include "parse.h"
#include "pt-assign.h"
#include "pt-classdef.h"
#include "pt-eval.h"
#include "pt-idx.h"
#include "pt-misc.h"
#include "pt-stmt.h"
#include "pt-walk.h"

#define OCTAVE_CDEF_CLASS_DEBUG 0
#if OCTAVE_CDEF_CLASS_DEBUG
#  include <iostream>
#endif

OCTAVE_BEGIN_NAMESPACE(octave)

// True for the implicit method empty, which is the only method installed by
// cdef_class::install_implicit_empty as a built-in function.

static bool
is_implicit_empty (const cdef_method& meth)
{
  return (meth.get_name () == "empty"
          && meth.get_function ().is_builtin_function ());
}

static octave_value
make_fcn_handle (const octave_value& fcn, const std::string& meth_name,
                 const std::string& class_name)
{
  octave_value retval;

  if (fcn.is_defined ())
    {
      // FCN_HANDLE: METHOD
      octave_fcn_handle *fh
        = new octave_fcn_handle (fcn, class_name, meth_name);

      retval = octave_value (fh);
    }

  return retval;
}

//! Initialize class attributes and inherit superclass methods.
//!
//! Local declarations are installed after this constructor returns.  A local
//! method may resolve an inherited ambiguity, so check_method_conflicts() must
//! run after all declarations have been installed.  Properties remain in
//! their defining classes and are collected when needed.
//!
//! make_meta_class() performs the final conflict check and marks the class
//! abstract if any effective method or property remains abstract.
cdef_class::cdef_class_rep::cdef_class_rep
 (std::string name,
  cdef_class_opt_properties opt_args)
  : cdef_meta_object_rep (), m_member_count (0), m_handle_class (false),
    m_meta (false)
{
  set_class (__get_cdef_manager__ ().meta_class ());

  // "put" handles type validation
  put ("Abstract", opt_args.abstract);
  put ("AllowedSubclasses", opt_args.allowed_subclasses);
  put ("Aliases", opt_args.aliases);
  put ("ConstructOnLoad", opt_args.construct_on_load);
  put ("ContainingPackage", Matrix ());
  put ("Description", opt_args.description);
  put ("DetailedDescription", opt_args.detailed_description);
  put ("Enumeration", opt_args.enumeration);
  put ("Hidden", opt_args.hidden);
  put ("InferiorClasses", opt_args.inferior_classes);
  put ("Name", name);
  put ("Namespace", opt_args.namespace_class);
  put ("RestrictsSubclassing", opt_args.restricts_subclassing);
  put ("Sealed", opt_args.sealed);

  // Sets the superclass list.
  //
  // First, we make sure that no inheritance cycles can occur.  As an
  // example, `foo < bar` and `bar < foo` cannot be possible.
  //
  // Each individual classdef flattens all the superclass method tables
  // into a single table held by the classdef's internal representation
  // itself.  Conflicts are recorded until local methods are installed.
  //
  // Another property that is checked is whether the current class is a
  // handle class.  If at least one superclass is a handle class, then
  // two cases can occur:
  //
  // (1) Success: All the non-handle superclasses are marked
  //     HandleCompatible.  The classdef is a valid handle class.
  //
  // (2) Failure: At least one of the non-handle superclasses is not
  //     HandleCompatible.  The classdef is not valid.

  m_handle_class = false;
  bool handle_compatible_sclasses = true;
  auto superclass_list =
    opt_args.superclass_list.classdef_object_value ()->get_object ();

  std::vector<cdef_object> sclass_all_properties;
  std::vector<std::string> sclass_names = {name};

  if (superclass_list.ok ())
    {
      for (octave_idx_type i = 0; i < superclass_list.numel (); i++)
        {
          std::string curr_sclass_name =
            superclass_list(i).get ("Name").string_value ();
          auto s_it = std::find (sclass_names.begin (), sclass_names.end (),
                                 curr_sclass_name);
          if (s_it != sclass_names.end ())
            error ("invalid superclass list: class '%s' is duplicated or inherits from itself", curr_sclass_name.c_str ());

          sclass_names.push_back (curr_sclass_name);

          auto superclass = cdef_class (superclass_list (i));
          m_implicit_ctor_list.push_back (superclass);

          if (superclass.is_handle_class ())
            m_handle_class = true;
          else
            handle_compatible_sclasses = handle_compatible_sclasses
                                         && superclass.get_handle_compatible ();

          if (superclass.get_sealed ())
            error ("inheriting from sealed class: classdef %s is Sealed, and cannot be inherited from", superclass.get_name ().c_str ());

          superclass.get_rep ()->check_method_conflicts ();

          // Look into the superclass method maps.  A method reached through
          // two superclasses is one method when both have the same
          // DefiningClass (diamond inheritance), and an override beats the
          // method it overrides, as in Matlab.  Any other conflict is deferred
          // until local overrides are installed.
          auto superclass_m_map = superclass.get_method_map ();

          for (const auto& pair : superclass_m_map)
            {
              // Private superclass methods are not inherited.
              octave_value acc = pair.second.get ("Access");

              if (acc.is_string () && acc.string_value () == "private")
                continue;

              auto it = m_method_map.find (pair.first);

              if (it == m_method_map.end ())
                {
                  m_method_map.insert (pair);
                  continue;
                }

              // The implicit method empty of a superclass never conflicts: one
              // written for a superclass takes precedence, and otherwise the
              // class gets its own.
              if (is_implicit_empty (pair.second)
                  || is_implicit_empty (it->second))
                {
                  if (is_implicit_empty (it->second))
                    it->second = pair.second;

                  continue;
                }

              cdef_class cls_new = pair.second.get_defining_class ();
              cdef_class cls_old = it->second.get_defining_class ();

              if (is_strict_superclass (cls_old, cls_new))
                it->second = pair.second;
              else if (cls_new != cls_old
                       && ! is_strict_superclass (cls_new, cls_old))
                m_method_conflicts.try_emplace (pair.first, cls_old.get_name (),
                                                cls_new.get_name ());
            }
        }
    }

  // Because we've processed the superclasses, we can now see if the
  // class is handle compatible
  if (m_handle_class)
    {
      if (! handle_compatible_sclasses)
        error ("non handle-compatible class: cannot mix handle and non-HandleCompatible classes");

      put ("HandleCompatible", true);
    }
  else
    put ("HandleCompatible", opt_args.handle_compatible);

  put ("SuperclassList", opt_args.superclass_list);
}

void
cdef_class::cdef_class_rep::put (const std::string& pname,
                                 const octave_value& val)
{
  try
    {
      if (pname == "Abstract")
        {
          auto coerced = val.bool_value ();
          m_map.assign (pname, coerced);
        }
      else if (pname == "Aliases")
        {
          // TODO: Need a way to coerce a string array
          m_map.assign (pname, val);
        }
      else if (pname == "AllowedSubclasses")
        {
          m_map.assign (pname, val);
        }
      else if (pname == "ConstructOnLoad")
        {
          auto coerced = val.bool_value ();
          m_map.assign (pname, coerced);
        }
      else if (pname == "ContainingPackage")
        {
          // TODO: rename to Namespace"
          // Can be a meta.package object or empty
          m_map.assign (pname, val);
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
      else if (pname == "Enumeration")
        {
          auto coerced = val.bool_value ();
          m_map.assign (pname, coerced);
        }
      else if (pname == "EnumerationMemberList")
        {
          m_map.assign (pname, val);
        }
      else if (pname == "Events" || pname == "EventList")
        {
          // TODO: check for meta.event
          m_map.assign (pname, val);
        }
      else if (pname == "HandleCompatible")
        {
          auto coerced = val.bool_value ();
          m_map.assign (pname, coerced);
        }
      else if (pname == "Hidden")
        {
          auto coerced = val.bool_value ();
          m_map.assign (pname, coerced);
        }
      else if (pname == "InferiorClasses")
        {
          if (val.iscell ())
            {
              Cell classes = val.cell_value ();
              Array<cdef_object> objects (dim_vector (classes.numel (), 1));

              for (octave_idx_type i = 0; i < classes.numel (); i++)
                {
                  if (! classes(i).is_classdef_object ()
                      || classes(i).class_name () != "meta.class"
                      || classes(i).numel () != 1)
                    error ("InferiorClasses must contain scalar meta.class objects");

                  objects(i) = to_cdef (classes(i));
                }

              m_map.assign
                (pname, to_ov (cdef_object
                              (objects, __get_cdef_manager__ ().meta_class ())));
            }
          else
            {
              cdef_object objects = to_cdef (val);

              // The class of an empty list is not yet available during
              // bootstrap, before meta.class itself has been created.
              if (objects.get_class ().ok ()
                  && objects.class_name () != "meta.class")
                error ("InferiorClasses must be a meta.class array");

              m_map.assign (pname, val);
            }
        }
      else if (pname == "Name")
        {
          auto coerced = val.string_value ();
          m_map.assign (pname, coerced);
        }
      else if (pname == "Namespace")
        {
          m_map.assign (pname, val);
        }
      else if (pname == "RestrictsSubclassing")
        {
          auto coerced = val.bool_value ();
          m_map.assign (pname, coerced);
        }
      else if (pname == "Sealed")
        {
          auto coerced = val.bool_value ();
          m_map.assign (pname, coerced);
        }
      else if (pname == "SuperClasses"
               || pname == "SuperclassList" || pname == "SuperClassList")
        {
          val.classdef_object_value ();

          m_map.assign ("SuperclassList", val);
        }
      else
        {
          error ("unknown property '%s' of meta.class", pname.c_str ());
        }
    }
  catch (const execution_exception& ee)
    {
      error ("put: setting '%s' on meta.class failed with error: %s",
             pname.c_str (), ee.message ().c_str ());
    }
}

octave_value
cdef_class::cdef_class_rep::get (const std::string& pname) const
{
  try
    {
      if (pname == "Abstract"              || pname == "Aliases"              ||
          pname == "AllowedSubclasses"     || pname == "ConstructOnLoad"      ||
          pname == "ContainingPackage"     || pname == "Description"          ||
          pname == "DetailedDescription"   || pname == "Enumeration"          ||
          pname == "EventList"             ||
          pname == "HandleCompatible"      || pname == "Hidden"               ||
          pname == "InferiorClasses"       || pname == "Name"                 ||
          pname == "Namespace"             || pname == "RestrictsSubclassing" ||
          pname == "Sealed"                || pname == "SuperClasses"         ||
          pname == "SuperclassList"        || pname == "SuperClassList")
        {
          return cdef_object_scalar::get (pname);
        }
      else if (pname == "EnumerationMemberList")
        {
          return enum_member_list ();
        }
      else if (pname == "Methods" || pname == "MethodList")
        {
          return to_ov (get_methods (true));
        }
      else if (pname == "Properties" || pname == "PropertyList")
        {
          return to_ov (get_properties ());
        }
      else
        {
          error ("unknown property '%s' of meta.class", pname.c_str ());
        }
    }
  catch (const execution_exception& ee)
    {
      error ("get: getting '%s' on meta.class failed with error: %s",
             pname.c_str (), ee.message ().c_str ());
    }
}

cdef_method
cdef_class::cdef_class_rep::find_method (const std::string& nm, bool local) const
{
  auto it = m_method_map.find (nm);

  if (it == m_method_map.end ())
    {
      // Private methods of a superclass are deliberately absent from this map
      // because they are not inherited.  They must nevertheless remain callable
      // from the methods of the class that declares them, even when the object
      // is an instance of a derived class, so fall back to the class context.
      // Callers outside that class never reach this path with a matching
      // context, so the methods stay private.
      //
      // Only a class that has superclasses can have such a method to recover.
      // Checking that first avoids unnecessary context lookups.

      octave_value sclist = get ("SuperclassList");

      if (! sclist.isempty ())
        {
          cdef_class ctx = get_class_context ();

          if (ctx.ok ())
            {
              cdef_class self = const_cast<cdef_class_rep *> (this)->wrap ();

              if (is_strict_superclass (ctx, self))
                {
                  cdef_method meth = ctx.find_method (nm, true);

                  if (meth.ok ())
                    {
                      octave_value acc = meth.get ("Access");

                      if (acc.is_string () && acc.string_value () == "private")
                        return meth;
                    }
                }
            }
        }

      return cdef_method ();
    }

  cdef_method meth = it->second;

  if (local && meth.get_defining_class ().get_name () != get_name ())
    return cdef_method ();

  return meth;
}

class ctor_analyzer : public tree_walker
{
public:

  ctor_analyzer () = delete;

  ctor_analyzer (const std::string& ctor, const std::string& obj)
    : tree_walker (), m_who (ctor), m_obj_name (obj) { }

  OCTAVE_DISABLE_COPY_MOVE (ctor_analyzer)

  ~ctor_analyzer () = default;

  void visit_statement (tree_statement& t)
  {
    if (t.is_expression ())
      t.expression ()->accept (*this);
  }

  void visit_simple_assignment (tree_simple_assignment& t)
  {
    t.right_hand_side ()->accept (*this);
  }

  void visit_multi_assignment (tree_multi_assignment& t)
  {
    t.right_hand_side ()->accept (*this);
  }

  void visit_index_expression (tree_index_expression& t)
  {
    t.expression ()->accept (*this);
  }

  std::list<cdef_class> get_constructor_list () const
  { return m_ctor_list; }

  // NO-OP

  void visit_anon_fcn_handle (tree_anon_fcn_handle&) { }
  void visit_argument_list (tree_argument_list&) { }
  void visit_binary_expression (tree_binary_expression&) { }
  void visit_break_command (tree_break_command&) { }
  void visit_colon_expression (tree_colon_expression&) { }
  void visit_continue_command (tree_continue_command&) { }
  void visit_decl_command (tree_decl_command&) { }
  void visit_decl_init_list (tree_decl_init_list&) { }
  void visit_decl_elt (tree_decl_elt&) { }
  void visit_simple_for_command (tree_simple_for_command&) { }
  void visit_complex_for_command (tree_complex_for_command&) { }
  void visit_octave_user_script (octave_user_script&) { }
  void visit_octave_user_function (octave_user_function&) { }
  void visit_function_def (tree_function_def&) { }
  void visit_identifier (tree_identifier&) { }
  void visit_if_clause (tree_if_clause&) { }
  void visit_if_command (tree_if_command&) { }
  void visit_if_command_list (tree_if_command_list&) { }
  void visit_switch_case (tree_switch_case&) { }
  void visit_switch_case_list (tree_switch_case_list&) { }
  void visit_switch_command (tree_switch_command&) { }
  void visit_matrix (tree_matrix&) { }
  void visit_cell (tree_cell&) { }
  void visit_no_op_command (tree_no_op_command&) { }
  void visit_constant (tree_constant&) { }
  void visit_fcn_handle (tree_fcn_handle&) { }
  void visit_parameter_list (tree_parameter_list&) { }
  void visit_postfix_expression (tree_postfix_expression&) { }
  void visit_prefix_expression (tree_prefix_expression&) { }
  void visit_return_command (tree_return_command&) { }
  void visit_try_catch_command (tree_try_catch_command&) { }
  void visit_unwind_protect_command (tree_unwind_protect_command&) { }
  void visit_while_command (tree_while_command&) { }
  void visit_do_until_command (tree_do_until_command&) { }

  void visit_superclass_ref (tree_superclass_ref& t)
  {
    if (t.method_name () == m_obj_name)
      {
        std::string class_name = t.class_name ();

        cdef_class cls = lookup_class (class_name, false);

        if (cls.ok ())
          m_ctor_list.push_back (cls);
      }
  }

private:

  // The name of the constructor being analyzed.
  std::string m_who;

  // The name of the first output argument of the constructor.
  std::string m_obj_name;

  // The list of superclass constructors that are explicitly called.
  std::list<cdef_class> m_ctor_list;
};

void
cdef_class::cdef_class_rep::install_method (const cdef_method& meth)
{
  std::string mname = meth.get_name ();

  auto it = m_method_map.find (mname);

  //  Check if a method with the same name already exists before
  //  installing a new one.
  //  Overriding a method is okay; otherwise error.
  if (it != m_method_map.end ())
    {
      const std::string& other_class_name = it->second.get_defining_class ().get_name ();

      if (other_class_name == get_name ())
        {
          if (it->second.is_external () && meth.is_external ())
            return;

          std::string class_file = file_name ();
          error ("duplicate method '%s' in class '%s' in file '%s'",
                 mname.c_str (), get_name ().c_str (), class_file.c_str ());
        }
    }

  // Check that it does not conflict with the names of the properties declared
  // in this class.  A method may share its name with an inherited property,
  // as in Matlab: dot syntax reaches the property and function-call syntax
  // the method.
  //
  // There is one case where the method and the property names can match (see
  // bug #67361): If the classdef is defined within a class folder and the
  // method is externally defined, and the method signature is not in the
  // classdef file, then the method and a property can have the same name.
  //
  // The implicit method empty also coexists with a property of that name,
  // as in Matlab.
  if (m_property_map.contains (mname) && ! meth.is_external ()
      && ! is_implicit_empty (meth))
    {
      error ("property and method are both named '%s' in class '%s' in file '%s'",
             mname.c_str (), get_name ().c_str (), file_name ().c_str ());
    }

  if (! meth.get_function ().function_value (true))
    error ("invalid method: no underlying function");

  if (mname.size () > 4)
    {
      std::string prefix = mname.substr (0, 4);

      if (prefix == "get." || prefix == "set.")
        {
          std::string prop_name = mname.substr (4);

          auto pit = m_property_map.find (prop_name);
          if (pit == m_property_map.end ())
            error ("class '%s': %s method '%s' has no corresponding property",
                   get_name ().c_str (), prefix == "get." ? "get" : "set",
                   prop_name.c_str ());

          if (prefix == "get.")
            pit->second.put ("GetMethod",
                             make_fcn_handle (meth.get_function (), mname,
                                              get_name ()));
          else
            pit->second.put ("SetMethod",
                             make_fcn_handle (meth.get_function (), mname,
                                              get_name ()));

          return;
        }
    }

  m_method_map[mname] = meth;
  m_method_conflicts.erase (mname);

  m_member_count++;

  if (meth.get("Abstract").bool_value ())
    put ("Abstract", true);

  if (meth.is_constructor ())
    {
      // Analyze the constructor code to determine what superclass
      // constructors are called explicitly.

      octave_value ov_fcn = meth.get_function ();

      if (ov_fcn.is_defined ())
        {
          octave_user_function *uf = ov_fcn.user_function_value (true);

          if (uf)
            {
              tree_parameter_list *ret_list = uf->return_list ();
              tree_statement_list *body = uf->body ();

              if (! ret_list || ret_list->size () < 1)
                error ("%s: invalid constructor output arguments",
                       meth.get_name ().c_str ());

              std::string m_obj_name = ret_list->front ()->name ();
              ctor_analyzer a (meth.get_name (), m_obj_name);

              body->accept (a);

              std::list<cdef_class> explicit_ctor_list
                = a.get_constructor_list ();

              for (const auto& cdef_cls : explicit_ctor_list)
                  m_implicit_ctor_list.remove (cdef_cls);
            }
        }
    }
}

void
cdef_class::cdef_class_rep::check_method_conflicts () const
{
  if (! m_method_conflicts.empty ())
    {
      const auto& [name, classes] = *m_method_conflicts.begin ();
      error ("method %s: conflicting definitions in classes '%s' and '%s'",
             name.c_str (), classes.first.c_str (), classes.second.c_str ());
    }
}

cdef_object
cdef_class::cdef_class_rep::get_methods (bool include_ctor) const
{
  auto method_map = get_method_map (member_mode::all, include_ctor);

  Array<cdef_object> arr (dim_vector (method_map.size (), 1));
  octave_idx_type idx = 0;

  for (const auto& meth : method_map)
    arr(idx++) = meth.second;

  return cdef_object (arr, __get_cdef_manager__ ().meta_method ());
}

std::map<std::string, cdef_method>
cdef_class::cdef_class_rep::get_method_map (member_mode mode,
                                            bool include_ctor) const
{
  std::map<std::string, cdef_method> retval = m_method_map;
  std::string this_name = get_name ();

  if (include_ctor && m_implicit_ctor.ok ())
    retval.emplace (m_implicit_ctor.get_name (), m_implicit_ctor);

  if (mode == member_mode::declared)
    std::erase_if (retval, [this_name](const auto& pair) {
      return pair.second.get_defining_class ().get_name () != this_name;
    });
  else if (mode == member_mode::all_visible)
    std::erase_if (retval, [](const auto& pair) {
      octave_value acc = pair.second.get ("Access");
      octave_value hid = pair.second.get ("Hidden");

      return (! acc.is_string () || acc.string_value () != "public"
              || hid.bool_value ());
    });

  if (! include_ctor)
    std::erase_if (retval, [](const auto& pair) {
      return pair.second.is_constructor ();
    });

  return retval;
}

cdef_object
cdef_class::cdef_class_rep::get_superclass_list () const
{
  octave_value val = get ("SuperclassList");

  return val.classdef_object_value ()->get_object ();
}

// The precedence of an inherited declaration for a property name that several
// declarations share.  A concrete property that is not private implements an
// abstract one, and a private property implements no other: an object keeps
// its value beside the others, as in Matlab.

static int
name_precedence (const cdef_property& prop)
{
  if (prop.get ("Abstract").bool_value ())
    return 1;

  return (prop.is_private () ? 0 : 2);
}

cdef_property
cdef_class::cdef_class_rep::find_property (const std::string& nm) const
{
  auto it = m_property_map.find (nm);

  if (it != m_property_map.end ())
    {
      cdef_property prop = it->second;

      if (prop.ok ())
        return prop;
    }

  // Look into superclasses.  Two superclasses may reach one declaration
  // through a common superclass, a concrete property implements an abstract
  // one of the same name, and a private property gives way to any other.  Two
  // concrete definitions of the same name that are not private were rejected
  // when the class was defined, see check_property_conflicts.

  auto super_classes = get_superclass_list ();
  cdef_property retval;

  for (int i = 0; i < super_classes.numel (); i++)
    {
      cdef_property prop = cdef_class (super_classes(i)).find_property (nm);

      if (prop.ok ()
          && (! retval.ok ()
              || name_precedence (prop) > name_precedence (retval)))
        retval = prop;
    }

  return retval;
}

void
cdef_class::cdef_class_rep::check_property_conflicts () const
{
  auto super_classes = get_superclass_list ();

  // A single superclass was checked when it was defined.
  if (super_classes.numel () < 2)
    return;

  // The declarations of each name that this class does not declare itself.
  // The same declaration reached through two superclasses is one property.
  std::map<std::string, std::vector<cdef_property>> inherited;

  for (int i = 0; i < super_classes.numel (); i++)
    {
      cdef_class cls (super_classes(i));

      for (const auto& [key, prop] : cls.get_property_map (member_mode::all))
        {
          if (m_property_map.contains (key.second))
            continue;

          std::vector<cdef_property>& decls = inherited[key.second];
          cdef_class def_cls = prop.get_defining_class ();

          auto same_cls = [&def_cls] (const cdef_property& p)
          {
            return p.get_defining_class () == def_cls;
          };

          if (std::ranges::none_of (decls, same_cls))
            decls.push_back (prop);
        }
    }

  // Two concrete properties that are not private conflict.  A concrete
  // property that is not private implements any abstract ones, and an object
  // keeps the value of each private property beside the others, as in Matlab.
  for (const auto& [name, decls] : inherited)
    {
      if (decls.size () < 2)
        continue;

      std::vector<std::string> visible;

      for (const auto& prop : decls)
        if (name_precedence (prop) == 2)
          visible.push_back (prop.get_defining_class ().get_name ());

      if (visible.size () >= 2)
        error ("property %s: conflicting definitions in classes '%s' and '%s'",
               name.c_str (), visible[0].c_str (), visible[1].c_str ());
    }
}

void
cdef_class::cdef_class_rep::install_property (const cdef_property& prop)
{
  std::string prop_name = prop.get_name ();

  // Check that property name doesn't conflict with classdef name (bug #55767)
  if (prop_name == get_name ())
    error ("invalid property: A property cannot have the same name as the classdef it is in");

  // Check that no method declared in this class has the same name.  The
  // method map also holds the inherited public and protected methods, which a
  // property may share its name with, as in Matlab.
  auto meth_it = m_method_map.find (prop_name);

  if (meth_it != m_method_map.end ()
      && meth_it->second.get_defining_class ().get_name () == get_name ())
    {
      std::string class_file = file_name ();
      error ("property and method are both named '%s' in class '%s' in file '%s'",
             prop_name.c_str (), get_name ().c_str (), class_file.c_str ());
    }

  // Check if a property with the same name already exists before installing a
  // new one.  Unlike methods, properties of superclasses are not flattened
  // into the current class's property map, so we have to use a specialized
  // method to investigate for property conflicts.  A property of a superclass
  // may be declared again if it is abstract, or if it is private, and an
  // object then keeps both values, as in Matlab.
  auto prop_match = find_property (prop_name);
  const bool declared_here = m_property_map.contains (prop_name);

  if (prop_match.ok ()
      && (declared_here || name_precedence (prop_match) == 2))
    {
      std::string class_file = file_name ();

      error ("duplicate property '%s' in class '%s' in file '%s'",
             prop_name.c_str (), get_name ().c_str (), class_file.c_str ());
    }

  // A private property does not implement an abstract one, as in Matlab.
  if (prop_match.ok () && ! declared_here
      && prop_match.get ("Abstract").bool_value ()
      && prop.is_private () && ! prop.get ("Abstract").bool_value ())
    {
      cdef_class super_cls = prop_match.get_defining_class ();

      error ("property '%s' in class '%s' in file '%s': a private property cannot implement the abstract property of superclass '%s'",
             prop_name.c_str (), get_name ().c_str (), file_name ().c_str (),
             super_cls.get_name ().c_str ());
    }

  // If the current property is marked Abstract, then the whole class is marked
  // Abstract.  Only subclasses can be concrete from this point forward.
  if (prop.get ("Abstract").bool_value ())
    put ("Abstract", true);

  m_property_map[prop_name] = prop;

  // Register the insertion rank of this property
  m_property_rank_map[prop.get_name ()] = m_member_count;

  m_member_count++;

  m_stored_properties.clear ();
  m_stored_properties_valid = false;

  // FIXME: If property sets ever become mutable after class construction,
  // also invalidate cached inherited-property views in subclasses.  Objects
  // with dynamic properties may instead need to bypass this cache because
  // Matlab specifies that they compare unequal.
}

cdef_object
cdef_class::cdef_class_rep::get_properties () const
{
  auto property_map = get_property_map (member_mode::all);

  // A private property of a superclass is not listed, as in Matlab.
  std::erase_if (property_map, [] (const auto& key_prop) {
    return key_prop.first.second != key_prop.second.get_name ();
  });

  Array<cdef_object> arr (dim_vector (property_map.size (), 1));
  octave_idx_type idx = 0;

  for (const auto& nm_prop : property_map)
    arr(idx++) = nm_prop.second;

  return cdef_object (arr, __get_cdef_manager__ ().meta_property ());
}

std::map<property_key, cdef_property>
cdef_class::cdef_class_rep::get_property_map (member_mode mode) const
{
  std::map<property_key, cdef_property> props;
  std::set<std::string> names;
  std::set<const cdef_class_rep *> visited;
  unsigned int next_rank = 0;

  find_properties (props, names, visited, next_rank, mode, this);

  return props;
}

const std::vector<cdef_class::stored_property>&
cdef_class::cdef_class_rep::get_stored_properties () const
{
  if (! m_stored_properties_valid)
    {
      m_stored_properties.clear ();

      for (const auto& [key, prop] : get_property_map (member_mode::all))
        {
          // The key qualifies private superclass properties by class name.
          // initialize_object creates no slot for a Dependent or Abstract
          // property.  A Constant property has a slot, but its value belongs
          // to the class rather than to the instance.
          if (! prop.get ("Dependent").bool_value ()
              && ! prop.get ("Abstract").bool_value ()
              && ! prop.get ("Constant").bool_value ())
            {
              octave_value get_method = prop.get ("GetMethod");

              if (get_method.is_function () || get_method.is_function_handle ())
                m_stored_properties.emplace_back (prop);
              else
                m_stored_properties.emplace_back (key.second);
            }
        }

      m_stored_properties_valid = true;
    }

  return m_stored_properties;
}

void
cdef_class::cdef_class_rep::set_qualified_names ()
{
  m_qualified_names.clear ();

  for (const auto& [key, prop] : get_property_map (member_mode::all))
    if (key.second != prop.get_name ())
      m_qualified_names[prop.get_name ()].insert
        (prop.get_defining_class ().get_name ());
}

void
cdef_class::cdef_class_rep::find_properties
  (std::map<property_key, cdef_property>& props,
   std::set<std::string>& names,
   std::set<const cdef_class_rep *>& visited,
   unsigned int& next_rank, member_mode mode,
   const cdef_class_rep *root) const
{
  if (! visited.insert (this).second)
    return;

  const unsigned int offset = next_rank;

  for (const auto& it : m_property_map)
    {
      const std::string nm = it.second.get_name ();

      if (mode == member_mode::all_visible)
        {
          octave_value acc = it.second.get ("GetAccess");
          octave_value hid = it.second.get ("Hidden");

          if ((acc.is_string () && acc.string_value () == "private")
              || hid.bool_value ())
            continue;
        }

      const unsigned int rank = offset + m_property_rank_map.at (nm);

      // A private property of a superclass is kept under its name qualified
      // by the name of its defining class, as in Matlab, so that it never
      // meets another property of the same name.
      if (this != root && it.second.is_private ()
          && ! it.second.get ("Abstract").bool_value ())
        {
          std::string qual_name = get_name () + '.' + nm;

          if (names.insert (qual_name).second)
            props[std::make_pair (rank, qual_name)] = it.second;
        }
      else if (names.insert (nm).second)
        props[std::make_pair (rank, nm)] = it.second;
      else if (! it.second.get ("Abstract").bool_value ())
        {
          // A concrete property implements an abstract one of the same name
          // found earlier through another superclass.
          auto prev = std::ranges::find_if (props, [&nm] (const auto& kp) {
            return kp.first.second == nm;
          });

          if (prev != props.end ()
              && prev->second.get ("Abstract").bool_value ())
            prev->second = it.second;
        }

      next_rank = std::max (next_rank, rank + 1);
    }

  if (mode == member_mode::declared)
    return;

  auto super_classes = get_superclass_list ();

  for (int i = 0; i < super_classes.numel (); i++)
    {
      cdef_class cls = lookup_class (super_classes(i));

      cls.get_rep ()->find_properties (props, names, visited, next_rank, mode,
                                       root);
    }
}

void
cdef_class::cdef_class_rep::find_names (std::set<std::string>& names,
                                        bool all)
{
  for (const auto& cls_fnmap : m_method_map)
    {
      if (! cls_fnmap.second.is_constructor ())
        {
          std::string nm = cls_fnmap.second.get_name ();

          if (! all)
            {
              octave_value acc = cls_fnmap.second.get ("Access");

              if (! acc.is_string()
                  || acc.string_value () != "public")
                continue;
            }

          names.insert (nm);
        }
    }

  for (const auto& pname_prop : m_property_map)
    {
      std::string nm = pname_prop.second.get_name ();

      if (! all)
        {
          octave_value acc = pname_prop.second.get ("GetAccess");

          if (! acc.is_string()
              || acc.string_value () != "public")
            continue;
        }

      names.insert (nm);
    }

  // Look into superclasses

  auto super_classes = get_superclass_list ();

  for (int i = 0; i < super_classes.numel (); i++)
    {
      cdef_class cls = lookup_class (super_classes(i));

      cls.get_rep ()->find_names (names, all);
    }
}

string_vector
cdef_class::cdef_class_rep::get_names ()
{
  std::set<std::string> names;

  find_names (names, false);

  string_vector v (names);

  return v.sort (true);
}

void
cdef_class::cdef_class_rep::delete_object (const cdef_object& obj)
{
  cdef_method dtor = find_method ("delete");

  // FIXME: would it be better to tell find_method above to not find
  // overloaded functions?

  if (dtor.ok () && dtor.is_defined_in_class (get_name ()))
    dtor.execute (obj, octave_value_list (), 0, true, "destructor");

  // FIXME: should we destroy corresponding properties here?

  // Call "delete" in super classes

  auto super_classes = get_superclass_list ();

  for (int i = 0; i < super_classes.numel (); i++)
    {
      cdef_class cls = lookup_class (super_classes(i));

      if (cls.get_name () != "handle")
        cls.delete_object (obj);
    }
}

octave_value_list
cdef_class::cdef_class_rep::meta_subsref (const std::string& type,
    const std::list<octave_value_list>& idx,
    int nargout)
{
  std::size_t skip = 1;

  octave_value_list retval;

  switch (type[0])
    {
    case '(':
      // Constructor call

#if OCTAVE_CDEF_CLASS_DEBUG
      std::cerr << "constructor" << std::endl;
#endif

      retval = construct_object (idx.front (), nargout);
      break;

    case '.':
      {
        // Static method, constant (or property?)

#if OCTAVE_CDEF_CLASS_DEBUG
        std::cerr << "static method/property" << std::endl;
#endif

        if (idx.front ().length () != 1)
          error ("invalid meta.class indexing");

        std::string nm = idx.front ()(0).xstring_value ("invalid meta.class indexing, expected a method or property name");

        if (has_enum_member (nm))
          {
            retval(0) = to_ov (enum_member (nm));
            break;
          }

        cdef_method meth = find_method (nm);

        // A constant property named empty takes precedence over the
        // implicit method of that name, as in Matlab.
        if (meth.ok () && is_implicit_empty (meth))
          {
            cdef_property prop = find_property (nm);

            if (prop.ok () && prop.is_constant ())
              meth = cdef_method ();
          }

        if (meth.ok ())
          {
            if (! meth.is_static ())
              error ("method '%s' is not static", nm.c_str ());

            octave_value_list args;

            if (type.length () > 1 && idx.size () > 1 && type[1] == '(')
              {
                args = *(++(idx.begin ()));
                skip++;
              }

            retval = meth.execute (args, (type.length () > skip
                                          ? 1 : nargout), true,
                                   "meta.class");
          }
        else
          {
            cdef_property prop = find_property (nm);

            if (! prop.ok ())
              error ("no such method or property '%s'", nm.c_str ());

            if (! prop.is_constant ())
              error ("property '%s' is not constant", nm.c_str ());

            retval(0) = prop.get_value (true, "meta.class");
          }
      }
      break;

    default:
      error ("invalid meta.class indexing");
      break;
    }

  if (type.length () > skip && idx.size () > skip && ! retval.empty ())
    retval = retval(0).next_subsref (nargout, type, idx, skip);

  return retval;
}

void
cdef_class::cdef_class_rep::meta_release ()
{
  cdef_manager& cdm = __get_cdef_manager__ ();

  cdm.unregister_class (wrap ());
}

void
cdef_class::cdef_class_rep::initialize_object (cdef_object& obj)
{
  // Populate the object with default property values

  auto super_classes = get_superclass_list ();

  for (int i = 0; i < super_classes.numel (); i++)
    cdef_class (super_classes(i)).initialize_object (obj);

  // An abstract property has no value of its own.  A concrete property of the
  // same name, here or in another superclass, supplies it.
  for (const auto& pname_prop : m_property_map)
    {
      if (! pname_prop.second.get ("Dependent").bool_value ()
          && ! pname_prop.second.get ("Abstract").bool_value ())
        {
          // A property with a declared class, size or validators has its
          // default value validated when the first object is made, as in
          // Matlab.
          octave_value pvalue = pname_prop.second.get_validated_default ();

          std::string vname = pname_prop.second.value_name (obj);

          if (pvalue.is_defined ())
            obj.put (vname, pvalue);
          else
            obj.put (vname, octave_value (Matrix ()));
        }
    }

  obj.mark_for_construction (wrap ());
}

octave_value_list
cdef_class::cdef_class_rep::run_constructor (cdef_object& obj,
    const octave_value_list& args,
    const int nargout,
    bool default_initialize)
{
  octave_value_list retval;

  if (! default_initialize)
    {
      octave_value_list empty_args;

      for (auto supcls : m_implicit_ctor_list)
        {
          supcls.run_constructor (obj, empty_args);
        }

      std::string cls_name = get_name ();
      std::string ctor_name = get_base_name (cls_name);

      cdef_method ctor = find_method (ctor_name);

      if (ctor.ok ())
        {
          octave_value_list ctor_args (args);

          ctor_args.prepend (to_ov (obj));
          retval = ctor.execute (ctor_args, nargout, true, "constructor");

          if (retval.length () < 1)
            error ("%s: invalid number of output arguments for classdef constructor",
                   ctor_name.c_str ());

          obj = to_cdef (retval(0));
        }
    }

  obj.mark_as_constructed (wrap ());

  if (retval.empty ())
    retval.resize (1);

  retval(0) = to_ov (obj);

  return retval;
}

octave_value
cdef_class::cdef_class_rep::get_method (const std::string& name) const
{
  auto p = m_method_map.find (name);

  if (p == m_method_map.end ())
    return octave_value ();

  return p->second.get_function ();
}

octave_value
cdef_class::cdef_class_rep::get_method (int line) const
{
  octave_value closest_match;
  int closest_match_end_line = std::numeric_limits<int>::max ();
  // Since we have a dynamic cast, performance could be an issue if this is
  // called from a critical path.  If performance is an issue, we can cache
  // an ordered version of the method map
  for (auto i = m_method_map.cbegin (); i != m_method_map.cend (); ++i)
    {
      const octave_value& fcn = i->second.get_function ();
      octave_user_code *user_code = fcn.user_code_value (true);

      // Line numbers refer to this classdef file.  Inherited methods and
      // methods defined in separate files have unrelated source positions.
      if (! user_code || user_code->fcn_file_name () != file_name ())
        continue;

      octave_user_function *pfcn
        = dynamic_cast<octave_user_function *> (user_code);

      if (! pfcn)
        continue;

      octave::filepos end_pos = pfcn->end_pos ();

      int end_line = end_pos.line ();

      if (line <= end_line && end_line <= closest_match_end_line
          && pfcn->is_defined () && pfcn->is_user_code ())
        {
          closest_match = fcn;
          closest_match_end_line = end_line;
        }
    }

  // repeat the same for set and get methods of properties
  for (auto i = m_property_map.cbegin (); i != m_property_map.cend (); ++i)
    {
      const octave_value& get_meth = i->second.get ("GetMethod");
      if (get_meth.is_function_handle ())
        {
          octave_user_function *pfcn
            = get_meth.user_function_value ();

          if (! pfcn)
            continue;

          octave::filepos end_pos = pfcn->end_pos ();

          int end_line = end_pos.line ();

          if (line <= end_line && end_line <= closest_match_end_line
              && pfcn->is_defined () && pfcn->is_user_code ())
            {
              closest_match = get_meth;
              closest_match_end_line = end_line;
            }
        }

      const octave_value& set_meth = i->second.get ("SetMethod");
      if (set_meth.is_function_handle ())
        {
          octave_user_function *pfcn
            = set_meth.user_function_value ();

          if (! pfcn)
            continue;

          octave::filepos end_pos = pfcn->end_pos ();

          int end_line = end_pos.line ();

          if (line <= end_line && end_line <= closest_match_end_line
              && pfcn->is_defined () && pfcn->is_user_code ())
            {
              closest_match = set_meth;
              closest_match_end_line = end_line;
            }
        }
    }

  return closest_match;
}

octave_value
cdef_class::cdef_class_rep::construct (const octave_value_list& args,
                                       const bool default_initialize)
{
  octave_value_list retval = construct_object (args, 1, default_initialize);

  return retval(0);
}

octave_value_list
cdef_class::cdef_class_rep::construct_object (const octave_value_list& args,
                                              const int nargout,
                                              const bool default_initialize)
{
  check_method_conflicts ();

  // Calling an enumeration class creates no object: it converts the name of
  // a member, or a cell array of names, to the members.  Only the creation of
  // the members calls the constructor, through make_object.

  if (! m_enumeration)
    return make_object (args, nargout, default_initialize);

  // A member, or an array of members, of the class is itself.

  if (args.length () == 1 && args(0).is_classdef_object ()
      && to_cdef (args(0)).get_class () == wrap ())
    return ovl (args(0));

  // A number is the member with that value, once the built-in class that
  // the class derives from has converted it.

  if (args.length () == 1 && ! m_builtin_base.empty ()
      && (args(0).isnumeric () || args(0).islogical ()))
    {
      interpreter& interp = __get_interpreter__ ();

      octave_value vals = interp.feval (m_builtin_base, args(0), 1)(0);

      Array<cdef_object> arr (vals.dims ());

      for (octave_idx_type i = 0; i < arr.numel (); i++)
        {
          cdef_object obj = enum_member_by_value (vals.fast_elem_extract (i));

          if (! obj.ok ())
            error ("input does not correspond to a member of the enumeration class '%s'", get_name ().c_str ());

          arr.xelem (i) = obj;
        }

      if (arr.numel () == 1)
        return ovl (to_ov (arr.xelem (0)));

      return ovl (to_ov (cdef_object (arr, wrap ())));
    }

  if (args.length () == 1 && ((args(0).is_string () && args(0).rows () == 1)
                              || args(0).iscellstr ()))
    {
      Array<std::string> names = (args(0).is_string ()
                                  ? Array<std::string> (dim_vector (1, 1),
                                                        args(0).string_value ())
                                  : args(0).cellstr_value ());

      Array<cdef_object> arr (names.dims ());

      for (octave_idx_type i = 0; i < names.numel (); i++)
        {
          const std::string& nm = names.xelem (i);

          if (! has_enum_member (nm))
            error ("'%s' is not a member of the enumeration class '%s'", nm.c_str (), get_name ().c_str ());

          arr.xelem (i) = enum_member (nm);
        }

      if (arr.numel () == 1)
        return ovl (to_ov (arr.xelem (0)));

      return ovl (to_ov (cdef_object (arr, wrap ())));
    }

  error ("input does not correspond to a member of the enumeration class '%s'", get_name ().c_str ());
}

//! Create an object of this class and run its constructor.
octave_value_list
cdef_class::cdef_class_rep::make_object (const octave_value_list& args,
                                         const int nargout,
                                         const bool default_initialize)
{
  if (is_abstract ())
    error ("cannot instantiate object for abstract class '%s'",
           get_name ().c_str ());

  cdef_object obj;
  octave_value_list retval (std::max (nargout, 1));

  if (is_handle_class ())
    obj = adopt (new handle_cdef_object ());
  else
    obj = adopt (new value_cdef_object ());
  obj.set_class (wrap ());

  initialize_object (obj);

  retval = run_constructor (obj, args, nargout, default_initialize);

  return retval;
}

//! Return the enumeration member named @p nm, or an invalid object if the
//! class has no such member.  As in Matlab, the first use of any member
//! creates all of them, in the order of their definition.
cdef_object
cdef_class::cdef_class_rep::enum_member (const std::string& nm)
{
  if (! has_enum_member (nm))
    return cdef_object ();

  // While the members are being defined, a member used in the arguments of
  // another one is created alone, and all members are created on first use
  // once the class is complete.

  if (! m_enum_all_created && ! m_enum_creating_all && ! m_enum_defining)
    {
      unwind_protect_var<bool> restore_var (m_enum_creating_all, true);

      for (const auto& name : m_enum_names)
        if (m_enum_members.find (name) == m_enum_members.end ())
          create_enum_member (name);

      m_enum_all_created = true;
    }

  auto it = m_enum_members.find (nm);

  if (it != m_enum_members.end ())
    return it->second;

  // While all members are being created, the constructor of one member may
  // use another member that does not exist yet.  So may the arguments of a
  // member while the members are being defined.

  return create_enum_member (nm);
}

// True if the scalar values A and B are the value of the same member: equal,
// or both NaN, as in Matlab.

static bool
same_member_value (const octave_value& a, const octave_value& b)
{
  if (a.is_equal (b))
    return true;

  return (a.isfloat () && b.isfloat ()
          && math::isnan (a.double_value ()) && math::isnan (b.double_value ()));
}

//! Create the enumeration member named @p nm by calling the constructor with
//! the member's arguments, and keep it.
cdef_object
cdef_class::cdef_class_rep::create_enum_member (const std::string& nm)
{
  if (m_enum_in_progress.find (nm) != m_enum_in_progress.end ())
    error ("enumeration member '%s' of class '%s' cannot be used in its own definition", nm.c_str (), get_name ().c_str ());

  m_enum_in_progress.insert (nm);

  unwind_action erase_in_progress
    ([this, nm] () { m_enum_in_progress.erase (nm); });

  octave_value_list result;

  try
    {
      // A member of a class derived from a built-in class has one value.
      // Without a constructor, it is the member's argument, converted by the
      // built-in class.  A constructor sets it through obj@int32 (...).

      bool has_ctor = find_method (get_base_name (get_name ())).ok ();

      if (m_builtin_base.empty () || has_ctor)
        result = make_object (m_enum_args[nm], 1);
      else
        {
          result = make_object (octave_value_list (), 1);

          cdef_object tmp = to_cdef (result(0));

          set_member_value (tmp, m_enum_args[nm]);
        }
    }
  catch (execution_exception& ee)
    {
      error (ee, "in definition of enumeration member '%s' in class '%s': %s",
             nm.c_str (), get_name ().c_str (), ee.message ().c_str ());
    }

  cdef_object obj = to_cdef (result(0));

  // The constructor must create the member: a single object of the class,
  // not an existing member, which would then be renamed.

  if (obj.is_array () || obj.get_class () != wrap ())
    error ("in definition of enumeration member '%s' in class '%s': the constructor must return a single object of the class", nm.c_str (), get_name ().c_str ());

  if (obj.is_enum_member ())
    error ("in definition of enumeration member '%s' in class '%s': the constructor returned the existing member '%s'", nm.c_str (), get_name ().c_str (), obj.enum_member_name ().c_str ());

  if (! m_builtin_base.empty () && obj.builtin_value ().is_undefined ())
    error ("in definition of enumeration member '%s' in class '%s': no value provided: an enumeration class derived from a built-in class needs one value for each member", nm.c_str (), get_name ().c_str ());

  // A member whose value equals that of a member defined earlier is the same
  // member, under another name.

  if (! m_builtin_base.empty ())
    {
      octave_value val = obj.builtin_value ();

      for (const auto& name : m_enum_names)
        {
          auto it = m_enum_members.find (name);

          if (it != m_enum_members.end ()
              && same_member_value (it->second.builtin_value (), val))
            {
              m_enum_members[nm] = it->second;

              return it->second;
            }
        }
    }

  obj.set_enum_member_name (nm);

  m_enum_members[nm] = obj;

  return obj;
}

//! The references to this class held by its own members: its methods and
//! properties, and the members of an enumeration class.  A member refers to
//! its class, and that reference counts as the class's own only while the
//! class alone holds the member.  A member held elsewhere keeps the class
//! alive, as any object of a class does.
octave_idx_type
cdef_class::cdef_class_rep::static_count () const
{
  octave_idx_type n = m_member_count;

  // The members, each once, with the number of names that refer to it.

  std::vector<std::pair<const cdef_object *, octave_idx_type>> members;

  for (const auto& name_member : m_enum_members)
    {
      const cdef_object& obj = name_member.second;

      auto it = std::find_if (members.begin (), members.end (),
                              [&obj] (const auto& p)
                              { return p.first->is (obj); });

      if (it == members.end ())
        members.push_back ({&obj, 1});
      else
        it->second++;
    }

  for (const auto& [obj, n_names] : members)
    if (obj->use_count () == n_names)
      n++;

  return n;
}

//! Return the member of this enumeration class derived from a built-in class
//! whose value is @p val, the first one defined, or an invalid object if
//! there is none.  NaN is the value of a member whose value is NaN.
cdef_object
cdef_class::cdef_class_rep::enum_member_by_value (const octave_value& val)
{
  for (const auto& nm : m_enum_names)
    {
      cdef_object obj = enum_member (nm);

      if (same_member_value (obj.builtin_value (), val))
        return obj;
    }

  return cdef_object ();
}

//! Set the value of @p obj, an object of this enumeration class derived from
//! a built-in class, to @p args converted by the built-in class.
void
cdef_class::cdef_class_rep::set_member_value (cdef_object& obj,
                                              const octave_value_list& args)
{
  if (obj.builtin_value ().is_defined ())
    error ("the constructor of the built-in class '%s' can be called only once", m_builtin_base.c_str ());

  if (args.length () == 0)
    error ("no value provided: an enumeration class derived from a built-in class needs one value for each member");

  if (args.length () > 1)
    error ("too many input arguments: a member of an enumeration class derived from a built-in class has one value");

  interpreter& interp = __get_interpreter__ ();

  octave_value val = interp.feval (m_builtin_base, args, 1)(0);

  if (val.numel () != 1)
    error ("the value of a member of an enumeration class must be a scalar");

  if (val.iscomplex ())
    error ("the value of a member of an enumeration class must be real");

  obj.set_builtin_value (val);
}

//! The EnumerationMemberList of this class: a column of meta.EnumeratedValue
//! objects, one for each member of an enumeration class in the order of
//! definition, and empty for any other class.  It is made when asked for, so
//! that the class does not hold objects that refer to it.
octave_value
cdef_class::cdef_class_rep::enum_member_list () const
{
  cdef_manager& cdm = __get_cdef_manager__ ();

  const cdef_class& ev_cls = cdm.meta_enumerated_value ();

  octave_idx_type n = (m_enumeration ? m_enum_names.size () : 0);

  cdef_class cls = const_cast<cdef_class_rep *> (this)->wrap ();

  Array<cdef_object> arr (dim_vector (n, 1));

  for (octave_idx_type i = 0; i < n; i++)
    {
      cdef_object ev = adopt (new handle_cdef_object ());

      ev.set_class (ev_cls);
      ev.put ("Name", m_enum_names[i]);
      ev.put ("Description", "");
      ev.put ("DetailedDescription", "");
      ev.put ("Hidden", is_hidden_enum_member (m_enum_names[i]));
      ev.put ("DefiningClass", to_ov (cls));

      arr(i) = ev;
    }

  return to_ov (cdef_object (arr, ev_cls));
}

//! Construct an object to fill a gap when an object array grows.
//!
//! Ordinary classes use their zero-argument constructor.  Built-in metaclasses
//! instead receive internal placeholder metadata belonging to the active
//! interpreter.  This does not permit public construction of abstract classes.
cdef_object
cdef_class::cdef_class_rep::construct_array_element ()
{
  // An array of enumeration members grows with the first member, as in
  // Matlab.

  if (m_enumeration)
    {
      if (m_enum_names.empty ())
        error ("enumeration class '%s' has no members", get_name ().c_str ());

      return enum_member (m_enum_names.front ());
    }

  if (! is_meta_class ())
    return to_cdef (construct (octave_value_list ()));

  const cdef_class this_cls = wrap ();
  cdef_manager& cdm = __get_cdef_manager__ ();

  // Filler metadata must belong to the active interpreter, just like the
  // array's class.  Do not keep these objects in process-wide static caches.
  if (this_cls == cdm.meta_class ())
    return cdef_class ("");
  else if (this_cls == cdm.meta_property ())
    return cdef_property (cdef_class (""), "");
  else if (this_cls == cdm.meta_method ())
    return cdef_method (cdef_class (""), octave_value (), "");
  else if (this_cls == cdm.meta_package ())
    return cdef_package ("");
  else
    error ("expecting meta class, property, method, or package in cdef_class::cdef_class_rep::construct_array_element - please report this bug");
}

// The size of the array created by the implicit method empty, given as for
// zeros: no argument, a scalar N for N-by-N, a row vector, or one scalar
// for each dimension, where an empty argument counts as 0.  Negative sizes
// count as 0, and at least one dimension must be 0.

static dim_vector
empty_dims (const octave_value_list& args)
{
  int nargin = args.length ();

  if (nargin == 0 || (nargin == 1 && args(0).isempty ()))
    return dim_vector (0, 0);

  std::vector<double> sz;

  for (int i = 0; i < nargin; i++)
    {
      const octave_value& arg = args(i);

      if (arg.isempty ())
        sz.push_back (0);
      else if (! (arg.isnumeric () || arg.islogical ()))
        error ("empty: value must be numeric or logical");
      else if (arg.iscomplex ())
        error ("empty: size inputs must be real");
      else if (nargin == 1)
        {
          if (arg.ndims () > 2 || (arg.rows () != 1 && arg.columns () != 1))
            error ("empty: size must be a vector");

          NDArray val = arg.array_value ();

          for (octave_idx_type k = 0; k < val.numel (); k++)
            sz.push_back (val(k));

          if (sz.size () == 1)
            sz.push_back (sz[0]);
        }
      else if (arg.numel () != 1)
        error ("empty: size inputs must be scalars");
      else
        sz.push_back (arg.double_value ());
    }

  dim_vector dims;
  dims.resize (static_cast<int> (sz.size ()));

  bool any_zero = false;

  for (std::size_t k = 0; k < sz.size (); k++)
    {
      double d = sz[k];

      if (math::isnan (d) || math::isinf (d))
        error ("empty: NaN and Inf are not allowed");

      if (d < 0)
        d = 0;
      else if (d != math::fix (d))
        error ("empty: size inputs must be integers");

      dims(k) = static_cast<octave_idx_type> (d);

      if (d == 0)
        any_zero = true;
    }

  if (! any_zero)
    error ("empty: at least one dimension must be zero");

  dims.chop_trailing_singletons ();

  return dims;
}

// The implicit static method empty.  One function serves every class: each
// class has its own octave_builtin object, whose dispatch class is the name
// of the class, and a built-in function runs in a stack frame of its own.

static octave_value_list
class_empty (interpreter& interp, const octave_value_list& args, int)
{
  octave_function *fcn = interp.get_evaluator ().current_function ();

  cdef_class cls = lookup_class (fcn->dispatch_class ());

  if (cls.is_abstract ())
    error ("cannot instantiate object for abstract class '%s'",
           cls.get_name ().c_str ());

  dim_vector dims = empty_dims (args);

  return ovl (to_ov (cdef_object (Array<cdef_object> (dims), cls)));
}

void
cdef_class::install_implicit_empty (cdef_class& cls)
{
  // A method written by the user, in the class or in a superclass, takes
  // precedence.  An implicit one inherited from a superclass would create
  // an array of the superclass, so each class gets its own.
  cdef_method meth = cls.find_method ("empty");

  if (meth.ok () && ! is_implicit_empty (meth))
    return;

  octave_builtin *fcn = new octave_builtin (class_empty, "empty");
  fcn->stash_dispatch_class (cls.get_name ());

  cls.install_method (cdef_method (cls, octave_value (fcn), "empty",
                                   cdef_method_opt_properties {
                                     .hidden = true,
                                     .static_bool = true
                                   }));
}

// The default methods of an enumeration class.  Each compares or converts
// enumeration members by their names, so that a member equals its own name
// given as text, as in Matlab.

// An operand of these methods: the names of its elements, and the class of
// its members, which is invalid for text.

struct enum_operand
{
  Cell names;

  cdef_class cls;

  bool is_text () const { return ! cls.ok (); }
};

// Convert V, an array of members of an enumeration class, a character row
// vector, or a cell array of character vectors, to an operand.  Return false
// for any other value.

static bool
get_enum_operand (const octave_value& v, enum_operand& op)
{
  if (v.is_classdef_object ())
    {
      cdef_object obj = to_cdef (v);

      cdef_class cls = obj.get_class ();

      if (! cls.ok () || ! cls.is_enumeration ())
        return false;

      Array<cdef_object> arr = obj.array_value ();

      Cell names (arr.dims ());

      for (octave_idx_type i = 0; i < arr.numel (); i++)
        {
          if (! arr.xelem (i).is_enum_member ())
            return false;

          names.xelem (i) = arr.xelem (i).enum_member_name ();
        }

      op.names = names;
      op.cls = cls;

      return true;
    }

  if (v.is_string () && v.rows () <= 1)
    {
      op.names = Cell (octave_value (v.string_value ()));
      op.cls = cdef_class ();

      return true;
    }

  if (v.iscellstr ())
    {
      op.names = v.cell_value ();
      op.cls = cdef_class ();

      return true;
    }

  return false;
}

// Replace each array of members in ARGS by a cell array of their names.
// Return true if any argument was text to begin with.

static bool
enum_args_to_names (octave_value_list& args, int nargs)
{
  bool any_text = false;

  for (int i = 0; i < nargs && i < args.length (); i++)
    {
      enum_operand op;

      if (! get_enum_operand (args(i), op))
        continue;

      if (op.is_text ())
        any_text = true;
      else
        args(i) = op.names;
    }

  return any_text;
}

// Return the member, or the array of members, of CLS named in NAMES.

static octave_value
enum_members_value (cdef_class& cls, const Array<std::string>& names)
{
  if (names.numel () == 1)
    return to_ov (cls.enum_member (names(0)));

  Array<cdef_object> arr (names.dims ());

  for (octave_idx_type i = 0; i < names.numel (); i++)
    arr.xelem (i) = cls.enum_member (names.xelem (i));

  return to_ov (cdef_object (arr, cls));
}

// A member equals itself and its own name.  It equals nothing else: neither
// a member of another class, nor any value that is neither a member nor text,
// as in Matlab.

static octave_value_list
enum_compare (const octave_value_list& args, const char *name, const char *op,
              bool if_equal)
{
  if (args.length () != 2)
    error ("%s: invalid number of arguments", name);

  enum_operand a, b;

  bool a_ok = get_enum_operand (args(0), a);
  bool b_ok = get_enum_operand (args(1), b);

  bool comparable = (a_ok && b_ok
                     && (a.is_text () || b.is_text () || a.cls == b.cls));

  dim_vector a_dv = (a_ok ? a.names.dims () : args(0).dims ());
  dim_vector b_dv = (b_ok ? b.names.dims () : args(1).dims ());

  const bool a_scalar = (a_dv.numel () == 1);
  const bool b_scalar = (b_dv.numel () == 1);

  dim_vector dv;

  if (a_scalar)
    dv = b_dv;
  else if (b_scalar || a_dv == b_dv)
    dv = a_dv;
  else
    err_nonconformant (op, a_dv, b_dv);

  boolNDArray retval (dv, ! if_equal);

  if (comparable)
    for (octave_idx_type i = 0; i < dv.numel (); i++)
      {
        bool equal = (a.names.xelem (a_scalar ? 0 : i).string_value ()
                      == b.names.xelem (b_scalar ? 0 : i).string_value ());

        retval.xelem (i) = (equal == if_equal);
      }

  return ovl (retval);
}

static octave_value_list
enum_eq (const octave_value_list& args, int)
{
  return enum_compare (args, "eq", "==", true);
}

static octave_value_list
enum_ne (const octave_value_list& args, int)
{
  return enum_compare (args, "ne", "!=", false);
}

// True if every argument names the same members, in arrays of the same
// size.  Text counts as the names of members, and members of two different
// classes are never equal.

static octave_value_list
enum_isequal_fcn (const octave_value_list& args, const char *name)
{
  if (args.length () < 2)
    error ("%s: invalid number of arguments", name);

  enum_operand first;

  if (! get_enum_operand (args(0), first))
    return ovl (false);

  // The class of the members among the arguments, whichever argument comes
  // first with members.

  cdef_class cls = first.cls;

  for (int k = 1; k < args.length (); k++)
    {
      enum_operand other;

      if (! get_enum_operand (args(k), other)
          || other.names.dims () != first.names.dims ())
        return ovl (false);

      if (! other.is_text ())
        {
          if (! cls.ok ())
            cls = other.cls;
          else if (cls != other.cls)
            return ovl (false);
        }

      for (octave_idx_type i = 0; i < first.names.numel (); i++)
        if (first.names.xelem (i).string_value ()
            != other.names.xelem (i).string_value ())
          return ovl (false);
    }

  return ovl (true);
}

static octave_value_list
enum_isequal (const octave_value_list& args, int)
{
  return enum_isequal_fcn (args, "isequal");
}

static octave_value_list
enum_isequaln (const octave_value_list& args, int)
{
  return enum_isequal_fcn (args, "isequaln");
}

// A member converts to its name.  Any other array of members converts to its
// size and class, as in Matlab, where cellstr returns the names.

static octave_value_list
enum_char (const octave_value_list& args, int)
{
  enum_operand op;

  if (args.length () != 1 || ! get_enum_operand (args(0), op))
    error ("char: invalid argument");

  if (op.names.numel () == 1)
    return ovl (op.names(0));

  return ovl (op.names.dims ().str () + ' ' + args(0).class_name ());
}

static octave_value_list
enum_cellstr (const octave_value_list& args, int)
{
  enum_operand op;

  if (args.length () != 1 || ! get_enum_operand (args(0), op))
    error ("cellstr: invalid argument");

  return ovl (op.names);
}

// The strcmp family compares the names of members with text.  Two members
// are never equal, not even the same member.

static octave_value_list
enum_strcmp_fcn (const octave_value_list& args, int nargout,
                 const std::string& fcn, int nargs)
{
  octave_value_list fargs = args;

  bool any_text = enum_args_to_names (fargs, 2);

  // A call with the wrong number of arguments gets the usage error of the
  // function itself.

  if (! any_text && args.length () == nargs)
    return ovl (false);

  return feval (fcn, fargs, nargout);
}

static octave_value_list
enum_strcmp (const octave_value_list& args, int nargout)
{
  return enum_strcmp_fcn (args, nargout, "strcmp", 2);
}

static octave_value_list
enum_strcmpi (const octave_value_list& args, int nargout)
{
  return enum_strcmp_fcn (args, nargout, "strcmpi", 2);
}

static octave_value_list
enum_strncmp (const octave_value_list& args, int nargout)
{
  return enum_strcmp_fcn (args, nargout, "strncmp", 3);
}

static octave_value_list
enum_strncmpi (const octave_value_list& args, int nargout)
{
  return enum_strcmp_fcn (args, nargout, "strncmpi", 3);
}

// ismember and the set functions.  Between members of one class they work
// on the positions of the members in the order of their definition, so that
// a sorted result follows that order and the index outputs are unchanged.
// With text, members are replaced by their names and the result is text.

static octave_value_list
enum_set_fcn (const octave_value_list& args, int nargout,
              const std::string& fcn, bool returns_members)
{
  if (args.length () < 2)
    error ("%s: invalid number of arguments", fcn.c_str ());

  enum_operand a, b;

  if (! get_enum_operand (args(0), a) || ! get_enum_operand (args(1), b))
    error ("%s: invalid arguments for enumeration members", fcn.c_str ());

  octave_value_list fargs = args;

  if (a.is_text () || b.is_text ())
    {
      enum_args_to_names (fargs, 2);

      return feval (fcn, fargs, nargout);
    }

  if (a.cls != b.cls)
    error ("%s: members of different enumeration classes", fcn.c_str ());

  cdef_class cls = a.cls;

  const std::vector<std::string>& names = cls.enum_member_names ();

  std::map<std::string, double> position;

  for (std::size_t i = 0; i < names.size (); i++)
    position[names[i]] = i + 1;

  for (int k = 0; k < 2; k++)
    {
      const Cell& op_names = (k == 0 ? a.names : b.names);

      NDArray pos (op_names.dims ());

      for (octave_idx_type i = 0; i < op_names.numel (); i++)
        pos.xelem (i) = position[op_names.xelem (i).string_value ()];

      fargs(k) = pos;
    }

  octave_value_list retval = feval (fcn, fargs, std::max (nargout, 1));

  if (returns_members)
    {
      NDArray pos = retval(0).array_value ();

      Array<std::string> result (pos.dims ());

      for (octave_idx_type i = 0; i < pos.numel (); i++)
        result.xelem (i) = names[static_cast<std::size_t> (pos.xelem (i)) - 1];

      retval(0) = enum_members_value (cls, result);
    }

  return retval;
}

static octave_value_list
enum_ismember (const octave_value_list& args, int nargout)
{
  return enum_set_fcn (args, nargout, "ismember", false);
}

static octave_value_list
enum_intersect (const octave_value_list& args, int nargout)
{
  return enum_set_fcn (args, nargout, "intersect", true);
}

static octave_value_list
enum_union (const octave_value_list& args, int nargout)
{
  return enum_set_fcn (args, nargout, "union", true);
}

static octave_value_list
enum_setdiff (const octave_value_list& args, int nargout)
{
  return enum_set_fcn (args, nargout, "setdiff", true);
}

static octave_value_list
enum_setxor (const octave_value_list& args, int nargout)
{
  return enum_set_fcn (args, nargout, "setxor", true);
}

// The default methods of an enumeration class derived from a built-in class.
// Members compare by value with numbers and with the members of their class,
// and by name with text, as above.  The set functions order them by value.

// The class of the first argument in ARGS that is a member, or an array of
// members, of an enumeration class derived from a built-in class.

static cdef_class
builtin_enum_class (const octave_value_list& args)
{
  for (octave_idx_type i = 0; i < args.length (); i++)
    {
      if (args(i).is_classdef_object ())
        {
          cdef_class cls = to_cdef (args(i)).get_class ();

          if (cls.ok () && ! cls.builtin_base ().empty ())
            return cls;
        }
    }

  return cdef_class ();
}

// True if V is a member, or an array of members, of CLS, or a number.

static bool
is_enum_value_operand (const octave_value& v, const cdef_class& cls)
{
  if (v.is_classdef_object ())
    return to_cdef (v).get_class () == cls;

  return v.isnumeric () || v.islogical ();
}

// Replace each member, or array of members, in ARGS by its values.  An
// object whose value its constructor has not set yet has none to give.

static octave_value_list
enum_args_to_values (const octave_value_list& args)
{
  octave_value_list retval = args;

  for (octave_idx_type i = 0; i < args.length (); i++)
    {
      octave_value val = builtin_value_or_self (args(i));

      if (val.is_classdef_object ())
        {
          cdef_class cls = to_cdef (val).get_class ();

          if (cls.ok () && ! cls.builtin_base ().empty ())
            error ("the value of an object of the enumeration class '%s' is not set yet", cls.get_name ().c_str ());
        }

      retval(i) = val;
    }

  return retval;
}

static octave_value_list
builtin_enum_compare (const octave_value_list& args, const char *name,
                      const char *op, bool if_equal)
{
  cdef_class cls = builtin_enum_class (args);

  if (args.length () == 2 && is_enum_value_operand (args(0), cls)
      && is_enum_value_operand (args(1), cls))
    {
      octave_value_list vals = enum_args_to_values (args);

      return ovl (binary_op (if_equal ? octave_value::op_eq
                                      : octave_value::op_ne,
                             vals(0), vals(1)));
    }

  return enum_compare (args, name, op, if_equal);
}

static octave_value_list
builtin_enum_eq (const octave_value_list& args, int)
{
  return builtin_enum_compare (args, "eq", "==", true);
}

static octave_value_list
builtin_enum_ne (const octave_value_list& args, int)
{
  return builtin_enum_compare (args, "ne", "!=", false);
}

static octave_value_list
builtin_enum_isequal_fcn (const octave_value_list& args,
                          const std::string& fcn)
{
  cdef_class cls = builtin_enum_class (args);

  bool by_value = (args.length () >= 2);

  for (octave_idx_type i = 0; i < args.length () && by_value; i++)
    by_value = is_enum_value_operand (args(i), cls);

  if (by_value)
    return feval (fcn, enum_args_to_values (args), 1);

  return enum_isequal_fcn (args, fcn.c_str ());
}

static octave_value_list
builtin_enum_isequal (const octave_value_list& args, int)
{
  return builtin_enum_isequal_fcn (args, "isequal");
}

static octave_value_list
builtin_enum_isequaln (const octave_value_list& args, int)
{
  return builtin_enum_isequal_fcn (args, "isequaln");
}

static octave_value_list
builtin_enum_ismember (const octave_value_list& args, int nargout)
{
  cdef_class cls = builtin_enum_class (args);

  if (args.length () >= 2 && is_enum_value_operand (args(0), cls)
      && is_enum_value_operand (args(1), cls))
    return feval ("ismember", enum_args_to_values (args), nargout);

  return enum_ismember (args, nargout);
}

// The set functions take numbers that are the values of members, and return
// members, sorted by value unless asked otherwise.

static octave_value_list
builtin_enum_set_fcn (const octave_value_list& args, int nargout,
                      const std::string& fcn)
{
  cdef_class cls = builtin_enum_class (args);

  if (args.length () < 2 || ! is_enum_value_operand (args(0), cls)
      || ! is_enum_value_operand (args(1), cls))
    return enum_set_fcn (args, nargout, fcn, true);

  octave_value_list fargs = args;

  for (int k = 0; k < 2; k++)
    {
      octave_value members = (args(k).is_classdef_object ()
                              ? args(k) : cls.construct (ovl (args(k))));

      fargs(k) = members.classdef_object_value ()->builtin_value ();
    }

  octave_value_list retval = feval (fcn, fargs, std::max (nargout, 1));

  retval(0) = cls.construct (ovl (retval(0)));

  return retval;
}

static octave_value_list
builtin_enum_intersect (const octave_value_list& args, int nargout)
{
  return builtin_enum_set_fcn (args, nargout, "intersect");
}

static octave_value_list
builtin_enum_union (const octave_value_list& args, int nargout)
{
  return builtin_enum_set_fcn (args, nargout, "union");
}

static octave_value_list
builtin_enum_setdiff (const octave_value_list& args, int nargout)
{
  return builtin_enum_set_fcn (args, nargout, "setdiff");
}

static octave_value_list
builtin_enum_setxor (const octave_value_list& args, int nargout)
{
  return builtin_enum_set_fcn (args, nargout, "setxor");
}

// mode returns members: its most frequent values, and the cell array of all
// values that are as frequent.

// True if V, the first argument of a call, is a member, or an array of
// members, of CLS: the members that the call is about, rather than an
// argument such as a dimension.

static bool
is_enum_data (const octave_value& v, const cdef_class& cls)
{
  return v.is_classdef_object () && to_cdef (v).get_class () == cls;
}

static octave_value_list
builtin_enum_mode (const octave_value_list& args, int nargout)
{
  cdef_class cls = builtin_enum_class (args);

  if (args.length () == 0 || ! is_enum_data (args(0), cls))
    return feval ("mode", enum_args_to_values (args), nargout);

  octave_value_list retval
    = feval ("mode", enum_args_to_values (args), std::max (nargout, 1));

  retval(0) = cls.construct (ovl (retval(0)));

  if (retval.length () > 2)
    {
      Cell c = retval(2).cell_value ();

      for (octave_idx_type i = 0; i < c.numel (); i++)
        c.xelem (i) = cls.construct (ovl (c.xelem (i)));

      retval(2) = c;
    }

  return retval;
}

// The median of an odd number of members is one of them, so it is a member.
// That of an even number is the mean of two values, a value of the built-in
// class, as in Matlab.

static octave_value_list
builtin_enum_median (const octave_value_list& args, int nargout)
{
  cdef_class cls = builtin_enum_class (args);

  octave_value_list vals = enum_args_to_values (args);

  octave_value_list retval = feval ("median", vals, std::max (nargout, 1));

  if (! is_enum_data (args(0), cls))
    return retval;

  // The median of each slice is a member when it is taken from an odd number
  // of values: those along the dimensions that median works on, less any NaN
  // left out with "omitnan".  An output type asks for a value of that type.

  const octave_value& data = vals(0);

  octave_value dim_arg;
  bool omit_nan = false;

  for (octave_idx_type i = 1; i < args.length (); i++)
    {
      if (args(i).is_string ())
        {
          std::string opt = args(i).string_value ();

          if (string::strcmpi (opt, "default") || string::strcmpi (opt, "double")
              || string::strcmpi (opt, "native"))
            return retval;

          if (string::strcmpi (opt, "omitnan"))
            omit_nan = true;
          else if (string::strcmpi (opt, "all"))
            dim_arg = opt;
        }
      else if (dim_arg.is_undefined ())
        dim_arg = args(i);
    }

  octave_value used = (omit_nan
                       ? unary_op (octave_value::op_not,
                                   feval ("isnan", data, 1)(0))
                       : octave_value (boolNDArray (data.dims (), true)));

  octave_value_list sum_args (used);

  if (dim_arg.is_defined ())
    sum_args.append (dim_arg);

  NDArray counts = feval ("sum", sum_args, 1)(0).array_value ();

  for (octave_idx_type i = 0; i < counts.numel (); i++)
    if (std::fmod (counts.xelem (i), 2) != 1)
      return retval;

  retval(0) = cls.construct (ovl (retval(0)));

  return retval;
}

// The bit functions take the values of members, as the methods of the
// built-in class do in Matlab.

#define BUILTIN_ENUM_VALUE_FCN(NAME)                                    \
  static octave_value_list                                              \
  builtin_enum_ ## NAME (const octave_value_list& args, int nargout)    \
  {                                                                     \
    return feval (#NAME, enum_args_to_values (args), nargout);          \
  }

BUILTIN_ENUM_VALUE_FCN (bitand)
BUILTIN_ENUM_VALUE_FCN (bitor)
BUILTIN_ENUM_VALUE_FCN (bitxor)
BUILTIN_ENUM_VALUE_FCN (bitshift)
BUILTIN_ENUM_VALUE_FCN (bitcmp)
BUILTIN_ENUM_VALUE_FCN (bitset)

#undef BUILTIN_ENUM_VALUE_FCN

// Install the default methods in the enumeration class CLS, except those
// the class defines or inherits.  A class derived from a built-in class
// compares and orders its members by value.

static void
install_enum_methods (cdef_class& cls)
{
  using method_list
    = std::vector<std::pair<const char *, octave_builtin::fcn>>;

  static const method_list common_methods {
    {"char", enum_char},
    {"cellstr", enum_cellstr},
    {"strcmp", enum_strcmp},
    {"strcmpi", enum_strcmpi},
    {"strncmp", enum_strncmp},
    {"strncmpi", enum_strncmpi}
  };

  static const method_list plain_methods {
    {"eq", enum_eq},
    {"ne", enum_ne},
    {"isequal", enum_isequal},
    {"isequaln", enum_isequaln},
    {"ismember", enum_ismember},
    {"intersect", enum_intersect},
    {"union", enum_union},
    {"setdiff", enum_setdiff},
    {"setxor", enum_setxor}
  };

  static const method_list builtin_methods {
    {"eq", builtin_enum_eq},
    {"ne", builtin_enum_ne},
    {"isequal", builtin_enum_isequal},
    {"isequaln", builtin_enum_isequaln},
    {"ismember", builtin_enum_ismember},
    {"intersect", builtin_enum_intersect},
    {"union", builtin_enum_union},
    {"setdiff", builtin_enum_setdiff},
    {"setxor", builtin_enum_setxor},
    {"mode", builtin_enum_mode},
    {"median", builtin_enum_median},
    {"bitand", builtin_enum_bitand},
    {"bitor", builtin_enum_bitor},
    {"bitxor", builtin_enum_bitxor},
    {"bitshift", builtin_enum_bitshift},
    {"bitcmp", builtin_enum_bitcmp},
    {"bitset", builtin_enum_bitset}
  };

  method_list methods = common_methods;

  const method_list& kind_methods
    = (cls.builtin_base ().empty () ? plain_methods : builtin_methods);

  methods.insert (methods.end (), kind_methods.begin (), kind_methods.end ());

  for (const auto& [name, f] : methods)
    {
      // A method of the class, or one that it inherits from a superclass
      // other than handle, takes precedence over the default.

      cdef_method meth = cls.find_method (name);

      if (meth.ok () && meth.get_defining_class ().get_name () != "handle")
        continue;

      octave_builtin *fcn = new octave_builtin (f, name);
      fcn->stash_dispatch_class (cls.get_name ());

      cls.install_method (cdef_method (cls, octave_value (fcn), name));
    }
}

octave_value
cdef_class::make_meta_class (interpreter& interp,
                             tree_classdef *t, bool is_at_folder)
{
  // Class creation

  std::string class_name = t->ident ()->name ();
  std::string full_class_name = class_name;
  if (! t->package_name ().empty ())
    full_class_name = t->package_name () + '.' + full_class_name;

  cdef_manager& cdm = __get_cdef_manager__ ();

  // A default value that names the class looks the class up while it is
  // being defined.  Return the constructor of the class under construction
  // instead of defining the class a second time.  It must be the same
  // constructor function: deleting another one would unregister the class.

  octave_value ctor = cdm.constructor_being_defined (full_class_name);

  if (ctor.is_defined ())
    return ctor;

  // Push a dummy scope frame on the call stack that corresponds to the scope
  // that was used when parsing classdef object.  Without this, we may pick up
  // stray values from the current scope when evaluating expressions found in
  // things like attribute lists.

  tree_evaluator& tw = interp.get_evaluator ();

  tw.push_dummy_scope (full_class_name);
  unwind_action pop_scope (&tree_evaluator::pop_scope, &tw);

  // Search the superclass list.  If a superclass is not loaded, load the
  // superclass before proceeding with initialization of the object.

  std::vector<cdef_object> growable_superclass_list;

  std::string builtin_base;

  if (t->superclass_list ())
    {
      for (auto& scls : (*t->superclass_list ()))
        {
          std::string sclass_name = (scls)->class_name ();

#if OCTAVE_CDEF_CLASS_DEBUG
          std::cerr << "superclass: " << sclass_name << std::endl;
#endif

          // A numeric or logical class can be the superclass of an
          // enumeration class.  Its members then have a value of that class.

          cdef_class sclass = cdm.builtin_superclass (sclass_name);

          if (sclass.ok ())
            {
              tree_classdef_body *body = t->body ();

              if (! body || body->enum_list ().empty ())
                error ("'%s' cannot subclass the built-in class '%s' because only an enumeration class can", full_class_name.c_str (), sclass_name.c_str ());

              if (! builtin_base.empty ())
                error ("'%s' cannot subclass both '%s' and '%s' because a class can derive from only one built-in class", full_class_name.c_str (), builtin_base.c_str (), sclass_name.c_str ());

              builtin_base = sclass_name;
            }
          else if (sclass_name == "char")
            error ("'%s' cannot inherit from '%s', because it is sealed",
                   full_class_name.c_str (), sclass_name.c_str ());
          else
            sclass = lookup_class (sclass_name);

          if (sclass.get ("Sealed").bool_value ())
            error ("'%s' cannot inherit from '%s', because it is sealed",
                   full_class_name.c_str (), sclass_name.c_str ());

          if (sclass.is_enumeration ())
            error ("'%s' cannot subclass '%s' because '%s' is an enumeration class", full_class_name.c_str (), sclass_name.c_str (), sclass_name.c_str ());

          growable_superclass_list.push_back (sclass);
        }
    }

  Array<cdef_object> superclass_list
    (growable_superclass_list, dim_vector (growable_superclass_list.size (), 1));
  auto superclasses
    = to_ov (cdef_object (superclass_list,
                          __get_cdef_manager__ ().meta_class ()));

  // Docstring of a class is separated into the
  // Description and DetailedDescription properties

  const std::string doc_string = t->doc_string ();
  std::string description = "";
  std::string detailed_description = "";

  size_t pos = doc_string.find ('\n');
  if (pos != std::string::npos)
    {
      description = doc_string.substr (0, pos);

      // Strip the whitespace in front of the description string
      // Weirdly, the whitespace isn't stripped from the detailed_description
      // string
      const std::string whitespaces = " \t\n\r\f\v";
      size_t start = description.find_first_not_of (whitespaces);
      if (start != std::string::npos)
        description.erase (0, start);

      detailed_description = doc_string.substr (pos + 1);
    }

  // Classdef Attributes

  cdef_class_opt_properties opt_args;
  std::map<std::string, octave_value> amap = {
    {"Abstract", opt_args.abstract},
    {"AllowedSubclasses", opt_args.allowed_subclasses},
    {"ConstructOnLoad", opt_args.construct_on_load},
    {"Description", description},
    {"DetailedDescription", detailed_description},
    {"HandleCompatible", opt_args.handle_compatible},
    {"Hidden", opt_args.hidden},
    {"InferiorClasses", opt_args.inferior_classes},
    {"Sealed", opt_args.sealed},
  };

  if (t->attribute_list ())
    {
      for (const auto& attr : (*t->attribute_list ()))
        {
          std::string aname = attr->ident ()->name ();
          auto it = amap.find (aname);

          if (it == amap.end ())
            error ("invalid attribute: attribute %s cannot be assigned in a classdef block", aname.c_str ());

          it->second = compute_attribute_value (tw, attr);
        }
    }

  opt_args = cdef_class_opt_properties {
    .abstract = amap["Abstract"],
    .allowed_subclasses = amap["AllowedSubclasses"],
    .construct_on_load = amap["ConstructOnLoad"],
    .description = amap["Description"],
    .detailed_description = amap["DetailedDescription"],
    .handle_compatible = amap["HandleCompatible"],
    .hidden = amap["Hidden"],
    .inferior_classes = amap["InferiorClasses"],
    .sealed = amap["Sealed"],
    .superclass_list = superclasses,
  };

  cdef_class retval = cdef_class (full_class_name, opt_args);

  retval.set_builtin_base (builtin_base);

  cdm.register_class (retval);

  ctor = retval.get_constructor_function ();

  cdm.begin_definition (full_class_name, ctor);
  unwind_action end_definition
    ([&cdm, &full_class_name] () { cdm.end_definition (full_class_name); });

  bool complete = false;
  unwind_action unregister_incomplete
    ([&complete, &cdm, &retval, &interp, &full_class_name] ()
     {
       if (! complete)
         {
           cdm.unregister_class (retval);

           // Default values not evaluated refer to the parse tree, which is
           // about to be deleted.
           for (auto& [key, prop] : retval.get_property_map ())
             prop.get_rep ()->set_default_expression (nullptr);

           // A lookup during the definition may have stored the incomplete
           // class.
           interp.get_symbol_table ().clear_function_definitions
             (full_class_name);
         }
     });

  retval.file_name (t->file_name ());
  retval.doc_string (doc_string);

  // Package owning this class
  if (! t->package_name ().empty ())
    {
      cdef_package pack = cdm.find_package (t->package_name ());

      if (pack.ok ())
        retval.put ("ContainingPackage", to_ov (pack));
    }

  tree_classdef_body *b = t->body ();

  if (b)
    {
      // Property blocks.  Their default values are evaluated below, once the
      // methods of the class are installed.

      std::list<tree_classdef_properties_block *> pb_list
        = b->property_list ();

      for (auto& pb_p : pb_list)
        {
          cdef_property::make_property (retval, tw, pb_p);
        }

      // Method blocks
      //
      // Methods in a classdef can be defined in three ways:
      //   1) Method signature and body in classdef file,
      //   2) Only method signature in classdef file, body is defined in an
      //      external file in a class (@) folder,
      //   3) Method signature and body defined in an external class folder.
      //      Signature is not needed in the classdef file, the method is just
      //      treated as a default (no attribute) method.
      //
      // Cases (1) and (2) are parsed first.

      std::list<tree_classdef_methods_block *> mb_list = b->method_list ();

      std::vector<cdef_method> mths;
      for (auto& mb_p : mb_list)
        {
          auto blk_mths = cdef_method::make_method (retval, tw, mb_p);
          if (! is_at_folder)
            for (const auto& meth : blk_mths)
              if (meth.is_external () && ! meth.get ("Abstract").bool_value ())
                error ("external methods are only allowed in @-folders");
          mths.insert (mths.end (), blk_mths.begin (), blk_mths.end ());
        }

      if (is_at_folder)
        {
          // Look for all external methods visible on octave path at the
          // time of loading of the class.
          //
          // FIXME: This is an "extension" to Matlab behavior, which only
          // looks in the @-folder containing the original classdef file.
          // However, this is easier to implement it that way at the moment.
          load_path& lp = interp.get_load_path ();

          // The load path keeps the methods of a class in a namespace under
          // the namespace, by the class name alone.
          std::list<std::string> external_methods
            = lp.methods (class_name, t->package_name ());

          for (const auto& mth_name : external_methods)
            {
              if (mth_name != class_name)
                {
                  // Search if the method signature was already defined
                  auto match_it = std::ranges::find_if (mths, [mth_name](cdef_method mth) {
                    return mth_name == mth.get_name ();
                  });

                  if (match_it != mths.end ())
                    {
                      if (match_it->get_function ().user_function_value ()->body ())
                        error ("invalid method: external method %s cannot be named the same as a classdef method", mth_name.c_str ());
                    }
                  else
                    {
                      // Create a dummy method that is used until the actual
                      // method is loaded.
                      octave_user_function *fcn = new octave_user_function ();
                      fcn->stash_function_name (mth_name);

                      cdef_method meth = cdef_method (retval,
                                                      octave_value (fcn),
                                                      mth_name);

                      mths.push_back (meth);
                    }
                }
            }
        }

        for (auto mth : mths)
          retval.install_method (mth);

    }

  retval.get_rep ()->check_method_conflicts ();
  retval.get_rep ()->check_property_conflicts ();
  retval.get_rep ()->set_qualified_names ();

  // The value of a member of a class derived from a built-in class is its
  // only data.

  if (! builtin_base.empty ()
      && ! retval.get_property_map (member_mode::all).empty ())
    error ("'%s' cannot define or inherit properties because it is an enumeration class derived from the built-in class '%s'", full_class_name.c_str (), builtin_base.c_str ());

  // A class that declares no constructor has an implicit one, public and
  // taking no arguments, which MethodList and methods() list as Matlab does.
  if (! retval.find_method (class_name, true).ok ())
    retval.get_rep ()->set_implicit_constructor (cdef_method (retval,
                                                              octave_value (),
                                                              class_name));

  // Abstractness depends on the effective members after local overrides.
  // An explicitly abstract superclass may have a concrete subclass, but
  // inherited abstract members must all have implementations.
  for (const auto& [name, method] : retval.get_method_map ())
    if (method.get ("Abstract").bool_value ())
      retval.put ("Abstract", true);

  for (const auto& [key, property] :
       retval.get_property_map (member_mode::all))
    if (property.get ("Abstract").bool_value ())
      retval.put ("Abstract", true);

  // Every class has a hidden static method empty, as in Matlab.
  install_implicit_empty (retval);

  // Evaluate the default values now that every property and method of the
  // class exists, constant properties first, each block in the order of its
  // declaration.  A default value that refers to a constant property not
  // evaluated yet evaluates that property first.

  if (b)
    {
      std::map<std::string, cdef_property> props;

      for (const auto& [key, prop] : retval.get_property_map ())
        props[key.second] = prop;

      for (bool constant : {true, false})
        for (auto& pb_p : b->property_list ())
          {
            if (! pb_p->element_list ())
              continue;

            for (auto& prop_p : *pb_p->element_list ())
              {
                auto it = props.find (prop_p->ident ()->name ());

                if (it == props.end () || it->second.is_constant () != constant)
                  continue;

                try
                  {
                    it->second.evaluate_default ();
                  }
                catch (const execution_exception& ee)
                  {
                    error ("invalid default value for property '%s' "
                           "in class '%s': %s", it->first.c_str (),
                           full_class_name.c_str (), ee.message ().c_str ());
                  }
              }
          }

      // Enumeration members, in the order of their definition.  Their
      // arguments are evaluated now, while the parse tree exists, and all
      // members are created from them when one is first used.  A member that
      // the arguments of another member use is created then, alone.

      retval.set_enum_defining (true);

      unwind_action end_enum_definition
        ([&retval] () { retval.set_enum_defining (false); });

      for (auto& eb_p : b->enum_list ())
        {
          retval.mark_as_enumeration ();

          bool hidden = false;

          if (eb_p->attribute_list ())
            {
              for (auto& attr_p : *eb_p->attribute_list ())
                {
                  std::string aname = attr_p->ident ()->name ();

                  if (aname != "Hidden")
                    error ("invalid attribute: attribute %s cannot be assigned in an enumeration block", aname.c_str ());

                  hidden = compute_attribute_value (tw, attr_p).bool_value ();
                }
            }

          for (auto& en_p : *eb_p->enum_list ())
            {
              std::string nm = en_p->ident ()->name ();

              if (retval.has_enum_member (nm))
                error ("enumeration member '%s' defined more than once in class '%s'", nm.c_str (), full_class_name.c_str ());

              octave_value_list args;

              tree_argument_list *arg_list = en_p->arg_list ();

              if (arg_list)
                {
                  try
                    {
                      args = tw.convert_to_const_vector (arg_list);
                    }
                  catch (const execution_exception& ee)
                    {
                      error ("invalid arguments for enumeration member '%s' in class '%s': %s", nm.c_str (), full_class_name.c_str (), ee.message ().c_str ());
                    }
                }

              retval.add_enum_member (nm, args, hidden);
            }
        }

      retval.set_enum_defining (false);

      if (retval.is_enumeration ())
        {
          retval.put ("Enumeration", true);

          install_enum_methods (retval);
        }
    }

  complete = true;

  return ctor;
}

octave_value
cdef_class::get_method_function (const std::string& /* nm */)
{
  return octave_value (new octave_classdef_meta (*this));
}

OCTAVE_END_NAMESPACE(octave)
