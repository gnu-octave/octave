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

#if ! defined (octave_cdef_manager_h)
#define octave_cdef_manager_h 1

#include "octave-config.h"

#include <list>
#include <map>
#include <string>

#include "cdef-class.h"
#include "cdef-fwd.h"
#include "cdef-method.h"
#include "cdef-package.h"
#include "cdef-property.h"
#include "ov-builtin.h"

OCTAVE_BEGIN_NAMESPACE(octave)

class interpreter;

class OCTINTERP_API cdef_manager
{
public:

  OCTINTERP_API cdef_manager (interpreter& interp);

  OCTAVE_DISABLE_COPY_MOVE (cdef_manager)

  ~cdef_manager () = default;

  OCTINTERP_API cdef_class
  find_class (const std::string& name, bool error_if_not_found = true,
              bool load_if_not_found = true);

  OCTINTERP_API octave_value
  find_method_symbol (const std::string& method_name,
                      const std::string& class_name);

  OCTINTERP_API cdef_package
  find_package (const std::string& name, bool error_if_not_found = true,
                bool load_if_not_found = true);

  OCTINTERP_API octave_value
  find_package_symbol (const std::string& pack_name);

  void register_class (const cdef_class& cls)
  {
    m_all_classes[cls.get_name ()] = cls;
  }

  //! Remove only the registration for this class object, preserving any newer
  //! class registered under the same name.
  void unregister_class (const cdef_class& cls)
  {
    auto it = m_all_classes.find (cls.get_name ());
    if (it != m_all_classes.end () && it->second.is (cls))
      m_all_classes.erase (it);
  }

  //! Record the constructor function of a class whose definition starts, so
  //! that a lookup of the class from its own definition finds the class under
  //! construction instead of defining it again.
  void begin_definition (const std::string& name, const octave_value& ctor)
  {
    m_classes_being_defined[name] = ctor;
  }

  void end_definition (const std::string& name)
  {
    m_classes_being_defined.erase (name);
  }

  //! Return the constructor function of the class NAME if its definition is
  //! in progress, and an undefined value otherwise.
  octave_value constructor_being_defined (const std::string& name) const
  {
    auto it = m_classes_being_defined.find (name);

    return it == m_classes_being_defined.end () ? octave_value () : it->second;
  }

  //! Return the full names of the classes loaded so far.
  std::list<std::string> loaded_class_names () const
  {
    std::list<std::string> retval;

    for (const auto& [name, cls] : m_all_classes)
      retval.push_back (name);

    return retval;
  }

  void register_package (const cdef_package& pkg)
  {
    m_all_packages[pkg.get_name ()] = pkg;
  }

  void unregister_package (const cdef_package& pkg)
  {
    m_all_packages.erase (pkg.get_name ());
  }

  const cdef_class& meta_class () const { return m_meta_class; }
  const cdef_class& meta_property () const { return m_meta_property; }
  const cdef_class& meta_method () const { return m_meta_method; }
  const cdef_class& meta_package () const { return m_meta_package; }
  const cdef_class& meta_enumerated_value () const
  {
    return m_meta_enumerated_value;
  }

  const cdef_package& meta () const { return m_meta; }

  OCTINTERP_API cdef_class builtin_superclass (const std::string& name);

  OCTINTERP_API octave_value
  find_method (const std::string& class_name,
               const std::string& name) const;

  static octave_value_list
  handle_eq (const octave_value_list& args, int nargout);

private:

  friend class interpreter;

  //! Bootstrap this interpreter's built-in classdef types and metadata.
  //!
  //! @pre The owning interpreter has installed its context and error handlers.
  //! The interpreter calls this once, before loading user-defined classes.
  void initialize ();

  interpreter& m_interpreter;

  // All registered/loaded classes
  std::map<std::string, cdef_class> m_all_classes;

  std::vector<std::string> m_load_stack;

  // Constructor functions of the classes whose definition is in progress
  std::map<std::string, octave_value> m_classes_being_defined;

  // All registered/loaded packages
  std::map<std::string, cdef_package> m_all_packages;

  cdef_class m_meta_metadata;
  cdef_class m_meta_class;
  cdef_class m_meta_property;
  cdef_class m_meta_method;
  cdef_class m_meta_package;
  cdef_class m_meta_enumerated_value;
  cdef_package m_meta;

  // The classes that stand for built-in classes as superclasses, by name
  std::map<std::string, cdef_class> m_builtin_superclasses;

};

OCTAVE_END_NAMESPACE(octave)

#endif
