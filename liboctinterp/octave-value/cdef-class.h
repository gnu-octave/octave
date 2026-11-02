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

#if ! defined (octave_cdef_class_h)
#define octave_cdef_class_h 1

#include "octave-config.h"

#include <map>
#include <set>
#include <string>
#include <utility>
#include <variant>
#include <vector>

#include "oct-refcount.h"

#include "cdef-fwd.h"
#include "cdef-method.h"
#include "cdef-object.h"
#include "cdef-package.h"
#include "cdef-property.h"
#include "cdef-utils.h"
#include "error.h"
#include "ov-classdef.h"
#include "ov.h"
#include "ovl.h"

OCTAVE_BEGIN_NAMESPACE(octave)

class interpreter;
class tree_classdef;

// When we want to preserve the order in which properties were first defined,
// we index them with a std::pair key made of:
// - first, their rank in the property list;
// - and second, their name.
typedef std::pair<unsigned int, std::string> property_key;

//! Holds optional properties of an `meta.Class`.
struct cdef_class_opt_properties
{
  //! Underlying type: `logical`
  //!
  //! Classdef attribute.  Classdefs marked as abstract cannot be instantiated.
  //! The Abstract attribute can also be applied to methods and properties.  If
  //! an installed method or a property in a classdef is marked as abstract,
  //! then the whole classdef is abstract as well.
  //!
  octave_value abstract = false;

  //! Underlying type: `meta.Class`
  //!
  //! Classdef attribute.  The AllowedSubclasses attribute implements a
  //! whitelist for classdefs that can be subclasses of the aforementioned
  //! classdef.
  octave_value allowed_subclasses = to_ov (empty_meta_class ());

  //! Underlying type: `char`
  //!
  //! The names that can refer to the classdef.
  //!
  //! @todo Not implemented yet.
  octave_value aliases = "";

  //! Underlying type: `logical`
  //!
  //! Classdef attribute.  With this attribute set to True, the constructor of
  //! the classdef is called upon loading the classdef data from a save file
  //! (irrespective of save file format).
  octave_value construct_on_load = false;

  //! Underlying type: `char`
  //!
  //! The initial line of the classdef docstring, unless explicitly supplied.
  //!
  //! @note This metadata can be set as a classdef attribute independently of
  //! the source docstring used by help.
  octave_value description = "";

  //! Underlying type: `char`
  //!
  //! The rest of the classdef docstring (see `description`).
  //!
  //! @note An explicit attribute changes the metadata, preserving help text.
  octave_value detailed_description = "";

  //! @todo Not implemented yet.
  octave_value enumeration = false; // Not implemented

  //! @todo Not implemented yet.
  octave_value enumeration_member_list
      = to_ov (cdef_object (Array<cdef_object> ()));

  //! Underlying type: `meta.Event`
  //!
  //! @todo Not implemented yet.
  octave_value event_list = to_ov (cdef_object ());

  //! Underlying type: `logical`
  //!
  //! Classdef attribute.  Allows for a value class with this attribute and a
  //! handle class to be joint superclasses.  Without this attribute,
  //! subclassing from a value class and a handle class at the same time would
  //! lead to conflicting copy semantics.
  octave_value handle_compatible = false;

  //! Underlying type: `logical`
  //!
  //! Classdef attribute.  Used to hide the classdef from the `superclasses`
  //! function.
  octave_value hidden = false;

  //! Underlying type: `meta.Class`
  //!
  //! @todo Not implemented yet.
  octave_value inferior_classes = to_ov (empty_meta_class (dim_vector (0, 1)));

  //! Underlying type: `meta.Class`
  //!
  //! @todo Not implemented yet.
  octave_value namespace_class = to_ov (cdef_object ());

  //! Underlying type: `logical`
  //!
  //! The value of this property is true if either `Sealed = true` or
  //! `AllowedSubclasses` is not empty.
  //!
  //! @warning Setting this value to `true` upon classdef construction will not
  //! affect the behavior of the classdef.  It is meant to be a read-only
  //! property that is dependent upon the `Sealed` and the `AllowedSubclasses`
  //! attribute.
  //!
  //! @todo Not implemented yet.
  octave_value restricts_subclassing = false; // Not implemented

  //! Underlying type: `logical`
  //!
  //! Classdef attribute.  If a classdef is marked as sealed, then it cannot be
  //! subclassed by any classdef.
  octave_value sealed = false;

  //! Underlying type: `meta.Class`
  //!
  //! The list of classdefs that a classdef inherits from.
  octave_value superclass_list = to_ov (empty_meta_class (dim_vector (0, 1)));
};

//! Classdef class definition.
class OCTINTERP_API cdef_class : public cdef_meta_object
{
public:

  //! A stored property is read either by its slot name (qualified for
  //! private superclass slots) or through its defining property's getter.
  using stored_property = std::variant<std::string, cdef_property>;

  enum class member_mode
  {
    //! Only the members literally declared by this class.  For properties, it
    //! mirrors the contents of `m_property_map` and the superclass ancestry
    //! is not walked at all.  For methods, keeps only those whose
    //! DefiningClass is this class.
    declared,

    //! Every member visible externally from this class.  This is the set
    //! reported by `properties (obj)` and by `methods (obj)`.
    all_visible,

    //! Every member reachable from this class, declared or inherited,
    //! with no filtering whatsoever.
    all
  };

private:
  class cdef_class_rep : public cdef_meta_object_rep
  {
  public:
    OCTINTERP_API cdef_class_rep (std::string name, cdef_class_opt_properties);

    cdef_class_rep& operator = (const cdef_class_rep&) = delete;

    ~cdef_class_rep () = default;

    cdef_object_rep * copy () const { return new cdef_class_rep (*this); }

    OCTINTERP_API void put (const std::string& pname, const octave_value& val);

    OCTINTERP_API octave_value get (const std::string& pname) const;

    bool is_class () const { return true; }

    std::string get_name () const
    { return get ("Name").string_value (); }

    void set_name (const std::string& nm) { put ("Name", nm); }

    bool is_abstract () const { return get ("Abstract").bool_value (); }

    bool is_sealed () const { return get ("Sealed").bool_value (); }

    OCTINTERP_API cdef_method
    find_method (const std::string& nm, bool local = false) const;

    //! Install a method onto a classdef.
    //!
    //! If installing a `get.*` or a `set.*` method, install the property first.
    //! Otherwise, an error will be thrown.
    OCTINTERP_API void
    install_method (const cdef_method& meth);

    //! Record the implicit constructor of a class that declares none.
    //!
    //! It is listed with the methods of the class but never installed among
    //! them, since it has no function to run.
    void set_implicit_constructor (const cdef_method& ctor)
    {
      m_implicit_ctor = ctor;
      m_member_count++;
    }

    //! Report inherited method ambiguities that no local method has resolved.
    //!
    //! Call after installing local declarations, and before using this class
    //! as a superclass or constructing an instance.
    OCTINTERP_API void check_method_conflicts () const;

    OCTINTERP_API cdef_object
    get_methods (bool include_ctor = false) const;

    OCTINTERP_API std::map<std::string, cdef_method>
    get_method_map (member_mode mode = member_mode::all,
                    bool include_ctor = false) const;

    OCTINTERP_API cdef_property find_property (const std::string& nm) const;

    //! Report properties of the same name that two superclasses define
    //! differently.
    //!
    //! Call after installing local declarations, since a local property may
    //! implement abstract inherited ones.
    OCTINTERP_API void check_property_conflicts () const;

    OCTINTERP_API void install_property (const cdef_property& prop);

    OCTINTERP_API cdef_object get_properties () const;

    OCTINTERP_API std::map<property_key, cdef_property>
    get_property_map (member_mode mode = member_mode::declared) const;

    OCTINTERP_API const std::vector<stored_property>&
    get_stored_properties () const;

    //! Record the private properties of the superclasses, which an object of
    //! this class keeps under their names qualified by the name of their
    //! defining class.
    //!
    //! Call once every property of the class is installed.
    OCTINTERP_API void set_qualified_names ();

    //! TRUE if an object of this class keeps a private property of a
    //! superclass named @p nm.
    bool has_qualified_name (const std::string& nm) const
    {
      return m_qualified_names.contains (nm);
    }

    //! TRUE if an object of this class keeps the private property @p nm of
    //! the class named @p cls_name under its qualified name.
    bool is_qualified_name (const std::string& cls_name,
                            const std::string& nm) const
    {
      auto it = m_qualified_names.find (nm);

      return (it != m_qualified_names.end ()
              && it->second.contains (cls_name));
    }

    OCTINTERP_API string_vector get_names ();

    OCTINTERP_API cdef_object get_superclass_list () const;

    void set_directory (const std::string& dir) { m_directory = dir; }

    std::string get_directory () const { return m_directory; }

    OCTINTERP_API void delete_object (const cdef_object& obj);

    OCTINTERP_API octave_value_list
    meta_subsref (const std::string& type,
                  const std::list<octave_value_list>& idx, int nargout);

    OCTINTERP_API void meta_release ();

    bool meta_accepts_postfix_index (char type) const
    {
      return (type == '(' || type == '.');
    }

    OCTINTERP_API octave_value get_method (const std::string& name) const;

    OCTINTERP_API octave_value get_method (int line) const;

    OCTINTERP_API octave_value
    construct (const octave_value_list& args,
               const bool default_initialize = false);

    OCTINTERP_API octave_value_list
    construct_object (const octave_value_list& args, const int nargout = 1,
                      const bool default_initialize = false);

    OCTINTERP_API octave_value_list
    make_object (const octave_value_list& args, const int nargout = 1,
                 const bool default_initialize = false);

    OCTINTERP_API cdef_object construct_array_element ();

    OCTINTERP_API void initialize_object (cdef_object& obj);

    OCTINTERP_API octave_value_list
    run_constructor (cdef_object& obj, const octave_value_list& args,
                     const int nargout = 1, bool default_initialize = false);

    void mark_as_handle_class () { m_handle_class = true; }

    bool is_handle_class () const { return m_handle_class; }

    void mark_as_enumeration () { m_enumeration = true; }

    bool is_enumeration () const { return m_enumeration; }

    //! Add an enumeration member, with the arguments its constructor is
    //! called with when the member is first used.
    void add_enum_member (const std::string& nm, const octave_value_list& args,
                          bool hidden = false)
    {
      m_enum_names.push_back (nm);
      m_enum_args[nm] = args;

      if (hidden)
        m_enum_hidden.insert (nm);
    }

    bool is_hidden_enum_member (const std::string& nm) const
    {
      return m_enum_hidden.find (nm) != m_enum_hidden.end ();
    }

    bool has_enum_member (const std::string& nm) const
    {
      return m_enum_args.find (nm) != m_enum_args.end ();
    }

    //! The names of the enumeration members, in the order of their
    //! definition.
    const std::vector<std::string>& enum_member_names () const
    {
      return m_enum_names;
    }

    OCTINTERP_API cdef_object enum_member (const std::string& nm);

    OCTINTERP_API cdef_object create_enum_member (const std::string& nm);

    OCTINTERP_API cdef_object enum_member_by_value (const octave_value& val);

    OCTINTERP_API octave_value enum_member_list () const;

    //! Record that this enumeration class derives from the built-in class
    //! @p nm.
    void set_builtin_base (const std::string& nm) { m_builtin_base = nm; }

    //! The built-in class this enumeration class derives from, or an empty
    //! string.
    const std::string& builtin_base () const { return m_builtin_base; }

    OCTINTERP_API void set_member_value (cdef_object& obj,
                                         const octave_value_list& args);

    //! Mark the definition of the enumeration members as under way or
    //! finished.
    void set_enum_defining (bool flag) { m_enum_defining = flag; }

    OCTINTERP_API octave_idx_type static_count () const;

    void destroy ()
    {
      if (static_count ())
        {
          m_count++;
          cdef_class lock (this);

          m_member_count = 0;

          // Release the enumeration members first, while the methods that a
          // handle member's delete method may need still exist.  They are
          // moved out of the class first, so that the class no longer counts
          // them while they are released.

          std::map<std::string, cdef_object> members;
          members.swap (m_enum_members);
          members.clear ();

          m_enum_names.clear ();
          m_enum_args.clear ();
          m_enum_all_created = false;

          m_implicit_ctor = cdef_method ();
          m_method_map.clear ();
          m_property_map.clear ();
          m_property_rank_map.clear ();
          m_stored_properties.clear ();
          m_stored_properties_valid = false;
          m_qualified_names.clear ();
        }
      else
        delete this;
    }

    void mark_as_meta_class () { m_meta = true; }

    bool is_meta_class () const { return m_meta; }

    void file_name (const std::string& nm) { m_file_name = nm; }

    std::string file_name () const { return m_file_name; }

    //! Store the source help text independently of description attributes.
    void doc_string (const std::string& text) { m_doc_string = text; }

    //! Return the original source help text.
    std::string doc_string () const { return m_doc_string; }

  private:
    OCTINTERP_API void find_names (std::set<std::string>& names, bool all);

    //! Collect properties in declaration order, visiting each class once.
    //!
    //! Share @p names and @p visited across the traversal so local declarations
    //! take precedence and diamonds do not repeat inherited properties.
    //! @p next_rank places each superclass's properties after those already
    //! collected; @p mode controls visibility and whether to visit superclasses.
    //! @p root is the class whose properties are collected: the private
    //! properties of its superclasses are keyed by their names qualified by
    //! their defining class.
    void find_properties (std::map<property_key, cdef_property>& props,
                          std::set<std::string>& names,
                          std::set<const cdef_class_rep *>& visited,
                          unsigned int& next_rank, member_mode mode,
                          const cdef_class_rep *root) const;

    cdef_class wrap ()
    {
      m_count++;
      return cdef_class (this);
    }

    // The @-directory were this class is loaded from (not used yet).

    std::string m_directory;

    std::string m_file_name;

    //! Source help text, separate from Description and DetailedDescription.
    std::string m_doc_string;

    // The methods defined by this class.

    std::map<std::string, cdef_method> m_method_map;

    //! The implicit constructor, for a class that declares none.
    cdef_method m_implicit_ctor;

    //! Inherited ambiguities that a local method can resolve.
    std::map<std::string, std::pair<std::string, std::string>>
      m_method_conflicts;

    // The properties defined by this class.

    std::map<std::string, cdef_property> m_property_map;
    std::map<std::string, unsigned int> m_property_rank_map;

    // The non-Dependent, non-Abstract, non-Constant properties, including
    // inherited properties, that represent stored instance state.  The const
    // accessor get_stored_properties fills this cache lazily.

    mutable std::vector<stored_property> m_stored_properties;
    mutable bool m_stored_properties_valid = false;

    // The private properties of the superclasses, which an object of this
    // class keeps under qualified names such as "Base.p": the names of their
    // defining classes for each property name.

    std::map<std::string, std::set<std::string>> m_qualified_names;

    // The number of members in this class (methods, properties...)

    octave_idx_type m_member_count;

    // TRUE if this class is a handle class.  A class is a handle class when
    // the abstract "handle" class is one of its superclasses.

    bool m_handle_class;

    //! The list of super-class constructors that are called implicitly by the
    //! classdef engine when creating an object.  These constructors are not
    //! called explicitly by the class constructor.

    std::list<cdef_class> m_implicit_ctor_list;

    // TRUE if this class is a built-in meta class.

    bool m_meta;

    // TRUE if this class has an enumeration block.

    bool m_enumeration = false;

    // The names of the enumeration members in the order of their definition,
    // the arguments for their constructor, and the members created so far.
    // Each member is created when it is first used, and kept.

    std::vector<std::string> m_enum_names;

    std::map<std::string, octave_value_list> m_enum_args;

    std::map<std::string, cdef_object> m_enum_members;

    // The members of an enumeration block with the Hidden attribute, and the
    // members whose creation is under way, which cannot be used in their own
    // definition.

    std::set<std::string> m_enum_hidden;

    std::set<std::string> m_enum_in_progress;

    // TRUE once every member exists, and while the members are being
    // created.  Matlab creates all members when the first one is used.

    bool m_enum_all_created = false;

    bool m_enum_creating_all = false;

    // TRUE while the members of an enumeration class are being defined.  A
    // member used in the arguments of another member is then created alone.

    bool m_enum_defining = false;

    // The built-in class this enumeration class derives from, if any.

    std::string m_builtin_base;

    // Utility iterator typedefs.

    typedef std::map<std::string, cdef_method>::iterator method_iterator;
    typedef std::map<std::string, cdef_method>::const_iterator
        method_const_iterator;
    typedef std::map<property_key, cdef_property>::iterator property_iterator;
    typedef std::map<property_key, cdef_property>::const_iterator
        property_const_iterator;

    cdef_class_rep (const cdef_class_rep& c) = default;
  };

public:
  //! Create an invalid class object.
  cdef_class () : cdef_meta_object () { }

  //! Constructor that should be called for user-defined classdefs.
  //!
  //! Superclasses (if any) should be passed in this constructor.  Superclasses
  //! cannot be added after construction -- this is because proper installment
  //! of immediate methods and properties relies on the presence of superclass
  //! methods and properties to have already been installed.
  explicit cdef_class
    (octave_value name,
     cdef_class_opt_properties opt_args = cdef_class_opt_properties ())
    : cdef_meta_object (new cdef_class_rep (name.string_value (), opt_args))
  { }

  cdef_class (const cdef_class& cls) : cdef_meta_object (cls) { }

  cdef_class (const cdef_object& obj) : cdef_meta_object (obj)
  {
    // This should never happen...
    if (! is_class ())
      error ("internal error: invalid assignment from %s to meta.class object",
             class_name ().c_str ());
  }

  octave_value get (const std::string& pname) const
  {
    return get_rep ()->get (pname);
  }

  cdef_class& operator = (const cdef_class& cls)
  {
    cdef_object::operator = (cls);

    return *this;
  }

  ~cdef_class () = default;

  //! Find a method associated with the classdef.
  //!
  //! An empty `cdef_method` is returned if no method is found.
  OCTINTERP_API cdef_method find_method (const std::string& nm,
                                         bool local = false);

  //! Install a method on the class.  Installed methods can override superclass
  //! methods (with certain exceptions), but cannot conflict with another
  //! method installed in the same class.
  //!
  //! @note For 'get.*' methods, the property must be installed in the classdef
  //! prior to the method being installed.  Otherwise, an error is thrown.
  void install_method (const cdef_method& meth)
  {
    get_rep ()->install_method (meth);
  }

  cdef_object get_methods (bool include_ctor = false) const
  {
    return get_rep ()->get_methods (include_ctor);
  }

  std::map<std::string, cdef_method>
  get_method_map (member_mode mode = member_mode::all,
                  bool include_ctor = false) const
  {
    return get_rep ()->get_method_map (mode, include_ctor);
  }

  OCTINTERP_API cdef_property find_property (const std::string& nm);

  void install_property (const cdef_property& prop)
  {
    get_rep ()->install_property (prop);
  }

  cdef_object get_superclass_list () const
  {
    return get_rep ()->get_superclass_list ();
  }

  cdef_object get_properties () const
  {
    return get_rep ()->get_properties ();
  }

  std::map<property_key, cdef_property>
  get_property_map (member_mode mode = member_mode::declared) const
  {
    return get_rep ()->get_property_map (mode);
  }

  //! Return the cached list of stored instance properties.
  //!
  //! The list contains inherited and locally defined instance properties,
  //! but excludes Dependent, Abstract, and Constant properties.  It is built
  //! lazily because most callers do not need to enumerate this property set.
  //!
  //! @return A reference that remains valid for the lifetime of this class
  //!         representation or until another property is installed.

  const std::vector<stored_property>& get_stored_properties () const
  {
    return get_rep ()->get_stored_properties ();
  }

  bool has_qualified_name (const std::string& nm) const
  {
    return get_rep ()->has_qualified_name (nm);
  }

  bool is_qualified_name (const std::string& cls_name,
                          const std::string& nm) const
  {
    return get_rep ()->is_qualified_name (cls_name, nm);
  }

  string_vector get_names () { return get_rep ()->get_names (); }

  bool is_abstract () const { return get_rep ()->is_abstract (); }

  bool is_sealed () const { return get_rep ()->is_sealed (); }

  void set_directory (const std::string& dir)
  {
    get_rep ()->set_directory (dir);
  }

  std::string get_directory () const { return get_rep ()->get_directory (); }

  std::string get_name () const { return get_rep ()->get_name (); }

  bool is_builtin () const { return get_directory ().empty (); }

  void delete_object (const cdef_object& obj)
  {
    get_rep ()->delete_object (obj);
  }

  //! Analyze the tree_classdef tree and transform it to a cdef_class
  //!
  //! Evaluate attributes and install local members before checking inherited
  //! method conflicts and determining abstractness.  Remove the incomplete
  //! class registration if loading fails.
  //!
  //! Classdef attribute values can be given in the form of expressions.
  //! These expressions must be evaluated before assigning them as attribute
  //! values.  Evaluating them as they are parsed causes trouble with possible
  //! recursion in the parser so we do it here.  For example
  //!
  //! @code
  //! classdef recursion_class
  //!   methods (Access = ?recursion_class)
  //!   endmethods
  //! endclassdef
  //! @endcode
  //!
  //! will fail because each attempt to compute the metaclass of
  //! recursion_class will cause recursion_class to be parsed again.
  //!
  //! Default values of properties are evaluated last, once every member is
  //! installed.  A lookup of the class from a default value finds the class
  //! under construction.
  //!
  //! @return The constructor function of the class.

  static OCTINTERP_API octave_value make_meta_class (interpreter& interp,
                                                     tree_classdef *t,
                                                     bool is_at_folder = false);

  //! Install the implicit static method @c empty of class @p cls, which
  //! creates an empty array of the class, unless @p cls or one of its
  //! superclasses defines its own method of that name.

  static OCTINTERP_API void install_implicit_empty (cdef_class& cls);

  octave_value get_method (const std::string& nm) const
  {
    return get_rep ()->get_method (nm);
  }

  octave_value get_method (int ln) const { return get_rep ()->get_method (ln); }

  OCTINTERP_API octave_value get_method_function (const std::string& nm);

  octave_value get_constructor_function ()
  {
    return get_method_function (get_name ());
  }

  bool get_handle_compatible () const
  { return get_rep ()->get ("HandleCompatible").bool_value (); }

  bool get_sealed () const
  { return get_rep ()->get ("Sealed").bool_value (); }

  //! Wrapper for `construct_object` that returns only the constructed object.
  //! Ignores all other constructor return parameters.
  octave_value construct (const octave_value_list& args,
                          const bool default_initialize = false)
  {
    return get_rep ()->construct (args, default_initialize);
  }

  //! The proper method to call for object construction.
  //!
  //! @return The first index slot in the octave_value_list contains the
  //! constructed classdef object.  All the other slots contain (possible)
  //! extra constructor return outputs.
  octave_value_list construct_object (const octave_value_list& args,
                                      const int nargout = 1,
                                      const bool default_initialize = false)
  {
    return get_rep ()->construct_object (args, nargout, default_initialize);
  }

  void initialize_object (cdef_object& obj)
  {
    get_rep ()->initialize_object (obj);
  }

  //! Construct a filler for array growth, using the zero-argument constructor
  //! for ordinary classes or an internal placeholder for built-in metaclasses.
  cdef_object construct_array_element ()
  {
    return get_rep ()->construct_array_element ();
  }

  //! The method to call to run a classdef's constructor.
  //!
  //! @param <obj> The classdef object being constructed is passed by
  //! reference.  If a derived classdef is calling a superclass constructor,
  //! then the derived `cdef_object` is being passed in, and not a brand
  //! new superclass `cdef_object`.
  //!
  //! @return The first slot in the `octave_value_list` is a copy of the
  //! `cdef_object` being passed in.
  octave_value_list run_constructor (cdef_object& obj,
                                     const octave_value_list& args,
                                     int nargout = 1,
                                     bool default_initialize = false)
  {
    return get_rep ()->run_constructor (obj, args, nargout, default_initialize);
  }

  void mark_as_handle_class ()
  {
    get_rep ()->mark_as_handle_class ();
  }

  bool is_handle_class () const
  {
    return get_rep ()->is_handle_class ();
  }

  void mark_as_enumeration ()
  {
    get_rep ()->mark_as_enumeration ();
  }

  bool is_enumeration () const
  {
    return get_rep ()->is_enumeration ();
  }

  void add_enum_member (const std::string& nm, const octave_value_list& args,
                        bool hidden = false)
  {
    get_rep ()->add_enum_member (nm, args, hidden);
  }

  bool is_hidden_enum_member (const std::string& nm) const
  {
    return get_rep ()->is_hidden_enum_member (nm);
  }

  bool has_enum_member (const std::string& nm) const
  {
    return get_rep ()->has_enum_member (nm);
  }

  const std::vector<std::string>& enum_member_names () const
  {
    return get_rep ()->enum_member_names ();
  }

  cdef_object enum_member (const std::string& nm)
  {
    return get_rep ()->enum_member (nm);
  }

  cdef_object enum_member_by_value (const octave_value& val)
  {
    return get_rep ()->enum_member_by_value (val);
  }

  void set_enum_defining (bool flag)
  {
    get_rep ()->set_enum_defining (flag);
  }

  void set_builtin_base (const std::string& nm)
  {
    get_rep ()->set_builtin_base (nm);
  }

  const std::string& builtin_base () const
  {
    return get_rep ()->builtin_base ();
  }

  void set_member_value (cdef_object& obj, const octave_value_list& args)
  {
    get_rep ()->set_member_value (obj, args);
  }

  void mark_as_meta_class () { get_rep ()->mark_as_meta_class (); }

  bool is_meta_class () const { return get_rep ()->is_meta_class (); }

  void file_name (const std::string& nm) { get_rep ()->file_name (nm); }

  std::string file_name () const { return get_rep ()->file_name (); }

  //! Store the source help text independently of description attributes.
  void doc_string (const std::string& text) { get_rep ()->doc_string (text); }

  //! Return the original source help text.
  std::string doc_string () const { return get_rep ()->doc_string (); }

private:

  cdef_class (cdef_class_rep *rep) : cdef_meta_object (rep) { }

  void put (const std::string& pname, const octave_value& val)
  {
    get_rep ()->put (pname, val);
  }

  cdef_class_rep * get_rep ()
  {
    cdef_object_rep *r = cdef_object::get_rep ();

    if (! r->is_class ())
      error ("internal error: invalid meta.class object");

    return static_cast<cdef_class_rep *> (r);
  }

  const cdef_class_rep *get_rep () const
  {
    const cdef_object_rep *r = cdef_object::get_rep ();

    if (! r->is_class ())
      error ("internal error: invalid meta.class object");

    return static_cast<const cdef_class_rep *> (r);
  }

  friend OCTINTERP_API bool operator == (const cdef_class&, const cdef_class&);
  friend OCTINTERP_API bool operator != (const cdef_class&, const cdef_class&);
  friend OCTINTERP_API bool operator < (const cdef_class&, const cdef_class&);

  friend void install_classdef (octave::interpreter& interp);

  friend class cdef_manager;
};

inline bool
operator == (const cdef_class& clsa, const cdef_class& clsb)
{
  // FIXME: is this really the right way to check class equality?
  return (clsa.get_rep () == clsb.get_rep ());
}

inline bool
operator != (const cdef_class& clsa, const cdef_class& clsb)
{
  return ! (clsa == clsb);
}

// This is only to be able to use cdef_class as map keys.

inline bool
operator < (const cdef_class& clsa, const cdef_class& clsb)
{
  return clsa.get_rep () < clsb.get_rep ();
}

inline cdef_method
cdef_class::find_method (const std::string& nm, bool local)
{
  return get_rep ()->find_method (nm, local);
}

inline cdef_property
cdef_class::find_property (const std::string& nm)
{
  return get_rep ()->find_property (nm);
}

OCTAVE_END_NAMESPACE(octave)

#endif
