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

#if ! defined (octave_cdef_object_h)
#define octave_cdef_object_h 1

#include "octave-config.h"

#include <cstdint>
#include <map>
#include <string>

#include "oct-refcount.h"

#include "cdef-fwd.h"
#include "error.h"
#include "oct-map.h"
#include "ov.h"
#include "ovl.h"

OCTAVE_BEGIN_NAMESPACE(octave)

// This is mainly a bootstrap class to declare the expected interface.
// The actual base class is cdef_class_base, which is declared after
// cdef_object, such that it can contain cdef_object objects.

class OCTINTERP_API cdef_object_rep
{
public:

  friend class cdef_object;

  cdef_object_rep () : m_count (1) { }

  cdef_object_rep& operator = (const cdef_object_rep&) = delete;

  virtual ~cdef_object_rep () = default;

  virtual cdef_class get_class () const;

  virtual void set_class (const cdef_class&)
  {
    err_invalid_object ("set_class");
  }

  virtual cdef_object_rep * clone () const
  {
    err_invalid_object ("clone");
  }

  virtual cdef_object_rep * empty_clone () const
  {
    err_invalid_object ("empty_clone");
  }

  virtual cdef_object_rep * copy () const
  {
    err_invalid_object ("copy");
  }

  virtual cdef_object try_narrowing_conversion ();

  virtual cdef_object
  checkelem (octave_idx_type) const;

  virtual cdef_object
  checkelem (octave_idx_type i, octave_idx_type j) const;

  virtual cdef_object
  checkelem (octave_idx_type i, octave_idx_type j,
             octave_idx_type k) const;

  virtual cdef_object
  checkelem (const Array<octave_idx_type>& ra_idx) const;

  virtual cdef_object_rep * make_array () const
  {
    err_invalid_object ("make_array");
  }

  virtual bool is_array () const { return false; }

  virtual bool is_class () const { return false; }

  virtual bool is_handle_object () const { return false; }

  virtual bool is_meta_object () const { return false; }

  virtual bool is_method () const { return false; }

  virtual bool is_property () const { return false; }

  virtual bool is_package () const { return false; }

  virtual bool is_value_object () const { return false; }

  virtual Array<cdef_object> array_value () const
  {
    err_invalid_object ("array_value");
  }

  virtual void put (const std::string&, const octave_value&)
  { err_invalid_object ("put"); }

  virtual octave_value get (const std::string&) const
  {
    err_invalid_object ("get");
  }

  virtual void set_property (octave_idx_type, const std::string&,
                             const octave_value&)
  {
    err_invalid_object ("set_property");
  }

  virtual octave_value get_property (octave_idx_type, const std::string&) const
  {
    err_invalid_object ("get_property");
  }

  virtual void break_closure_cycles (const std::shared_ptr<stack_frame>&)
  {
    err_invalid_object ("break_closure_cycles");
  }

  virtual octave_value_list
  subsref (const std::string&, const std::list<octave_value_list>&,
           int, std::size_t&, const cdef_class&, bool)
  {
    err_invalid_object ("subsref");
  }

  virtual octave_value
  subsasgn (const std::string&, const std::list<octave_value_list>&,
            const octave_value&)
  {
    err_invalid_object ("subsasgn");
  }

  virtual octave_value reshape (const dim_vector&) const
  {
    err_invalid_object ("reshape");
  }

  virtual string_vector map_keys () const;

  virtual bool is_valid () const { return false; }

  //! The name of the enumeration member this object is, or an empty string
  //! for an object that is not a member of an enumeration class.
  virtual std::string enum_member_name () const { return ""; }

  virtual bool is_enum_member () const { return false; }

  virtual void set_enum_member_name (const std::string&)
  {
    err_invalid_object ("set_enum_member_name");
  }

  //! The built-in value of a member of an enumeration class derived from a
  //! built-in class, or an undefined value for any other object.
  virtual octave_value builtin_value () const { return octave_value (); }

  virtual void set_builtin_value (const octave_value&)
  {
    err_invalid_object ("set_builtin_value");
  }

  OCTINTERP_API std::string class_name () const;

  virtual void mark_for_construction (const cdef_class&)
  {
    err_invalid_object ("mark_for_construction");
  }

  virtual bool is_constructed_for (const cdef_class&) const
  {
    err_invalid_object ("is_constructed_for");
  }

  virtual bool is_partially_constructed_for (const cdef_class&) const
  {
    err_invalid_object ("is_partially_constructed_for");
  }

  virtual void mark_as_constructed ()
  {
    err_invalid_object ("mark_as_constructed");
  }

  virtual void mark_as_constructed (const cdef_class&)
  {
    err_invalid_object ("mark_as_constructed");
  }

  virtual octave_idx_type numel () const
  {
    err_invalid_object ("numel");
  }

  virtual bool is_constructed () const
  {
    err_invalid_object ("is_constructed");
  }

  virtual octave_idx_type static_count () const { return 0; }

  virtual void destroy () { delete this; }

  OCTINTERP_API void release (const cdef_object& obj);

  cdef_object wrap () const;

  virtual dim_vector dims () const { return dim_vector (); }

  virtual cdef_object_rep * permute (const Array<int>&, bool = false) const
  {
    err_invalid_object ("permute");
  }

  virtual cdef_object_rep * resize (const dim_vector&, bool = false) const
  {
    err_invalid_object ("resize");
  }

  virtual cdef_object_rep * transpose () const
  {
    err_invalid_object ("transpose");
  }

  virtual std::size_t byte_size () const
  {
    err_invalid_object ("byte_size");
  }

protected:

  static cdef_object adopt (cdef_object_rep *r);

  mutable refcount<octave_idx_type> m_count;

  // Restricted copying.

  cdef_object_rep (const cdef_object_rep&) : m_count (1) { }

private:

  OCTAVE_NORETURN void err_invalid_object (const char *who) const
  {
    error ("%s: invalid object", who);
  }
};

class OCTINTERP_API cdef_object
{
public:

  friend class cdef_object_rep;

  // FIXME: use a null object?
  cdef_object () : m_rep (new cdef_object_rep ()) { }

  cdef_object (const cdef_object& obj) : m_rep (obj.m_rep)
  { m_rep->m_count++; }

  OCTINTERP_API cdef_object (const Array<cdef_object>& arr);

  OCTINTERP_API cdef_object (const Array<cdef_object>& arr,
                             const cdef_class& cls);

  virtual ~cdef_object () { m_rep->release (*this); }

  cdef_object& operator = (const cdef_object& obj)
  {
    if (m_rep != obj.m_rep)
      {
        m_rep->release (*this);

        m_rep = obj.m_rep;
        m_rep->m_count++;
      }

    return *this;
  }

  OCTINTERP_API cdef_class get_class () const;

  void set_class (const cdef_class& cls) { m_rep->set_class (cls); }

  std::string class_name () const { return m_rep->class_name (); }

  cdef_object clone () const { return cdef_object (m_rep->clone ()); }

  cdef_object empty_clone () const
  {
    return cdef_object (m_rep->empty_clone ());
  }

  dim_vector dims () const { return m_rep->dims (); }

  cdef_object make_array () const
  {
    return cdef_object (m_rep->make_array ());
  }

  cdef_object copy () const { return cdef_object (m_rep->copy ()); }

  bool is_array () const { return m_rep->is_array (); }

  bool is_value_object () const { return m_rep->is_value_object (); }

  bool is_handle_object () const { return m_rep->is_handle_object (); }

  bool is_meta_object () const { return m_rep->is_meta_object (); }

  bool is_class () const { return m_rep->is_class (); }
  bool is_method () const { return m_rep->is_method (); }
  bool is_property () const { return m_rep->is_property (); }

  std::string enum_member_name () const { return m_rep->enum_member_name (); }

  bool is_enum_member () const { return m_rep->is_enum_member (); }

  void set_enum_member_name (const std::string& nm)
  {
    m_rep->set_enum_member_name (nm);
  }

  octave_value builtin_value () const { return m_rep->builtin_value (); }

  void set_builtin_value (const octave_value& val)
  {
    m_rep->set_builtin_value (val);
  }

  Array<cdef_object> array_value () const
  { return m_rep->array_value (); }

  octave_idx_type numel () const
  {
    return m_rep->numel ();
  }

  cdef_object operator () (octave_idx_type n) const
  { return m_rep->checkelem (n); }

  cdef_object operator () (octave_idx_type i, octave_idx_type j) const
  { return m_rep->checkelem (i, j); }

  cdef_object operator () (octave_idx_type i, octave_idx_type j,
                           octave_idx_type k) const
  { return m_rep->checkelem (i, j, k); }

  cdef_object operator () (const Array<octave_idx_type>& ra_idx) const
  { return m_rep->checkelem (ra_idx); }

  cdef_object checkelem (octave_idx_type i) const
  {
    return m_rep->checkelem (i);
  }

  cdef_object checkelem (octave_idx_type i, octave_idx_type j) const
  {
    return m_rep->checkelem (i, j);
  }

  cdef_object checkelem (octave_idx_type i, octave_idx_type j,
                         octave_idx_type k) const
  {
    return m_rep->checkelem (i, j, k);
  }

  cdef_object checkelem (const Array<octave_idx_type>& ra_idx) const
  {
    return m_rep->checkelem (ra_idx);
  }

  void put (const std::string& pname, const octave_value& val)
  {
    m_rep->put (pname, val);
  }

  octave_value get (const std::string& pname) const
  {
    return m_rep->get (pname);
  }

  void set_property (octave_idx_type idx, const std::string& pname,
                     const octave_value& pval)
  {
    return m_rep->set_property (idx, pname, pval);
  }

  octave_value
  get_property (octave_idx_type idx, const std::string& pname) const
  {
    return m_rep->get_property (idx, pname);
  }

  void break_closure_cycles (const std::shared_ptr<stack_frame>& frame)
  {
    m_rep->break_closure_cycles (frame);
  }

  octave_value_list
  subsref (const std::string& type, const std::list<octave_value_list>& idx,
           int nargout, std::size_t& skip, const cdef_class& context,
           bool auto_add = false)
  {
    return m_rep->subsref (type, idx, nargout, skip, context, auto_add);
  }

  octave_value
  subsasgn (const std::string& type, const std::list<octave_value_list>& idx,
            const octave_value& rhs, int ignore_copies = 0)
  {
    make_unique (ignore_copies);
    return m_rep->subsasgn (type, idx, rhs);
  }

  octave_value reshape (const dim_vector& new_dims) const
  {
    return m_rep->reshape (new_dims);
  }

  string_vector map_keys () const { return m_rep->map_keys (); }

  OCTINTERP_API octave_map
  map_value (bool warn = true, bool for_save = false) const;

  const cdef_object_rep * get_rep () const { return m_rep; }

  bool ok () const { return m_rep->is_valid (); }

  void mark_for_construction (const cdef_class& cls)
  {
    m_rep->mark_for_construction (cls);
  }

  bool is_constructed () const { return m_rep->is_constructed (); }

  bool is_constructed_for (const cdef_class& cls) const
  {
    return m_rep->is_constructed_for (cls);
  }

  bool is_partially_constructed_for (const cdef_class& cls) const
  {
    return m_rep->is_partially_constructed_for (cls);
  }

  void mark_as_constructed () { m_rep->mark_as_constructed (); }

  void mark_as_constructed (const cdef_class& cls)
  { m_rep->mark_as_constructed (cls); }

  bool is (const cdef_object& obj) const { return m_rep == obj.m_rep; }

  //! The number of references to the object.
  octave_idx_type use_count () const { return m_rep->m_count; }

  cdef_object permute (const Array<int>& vec, bool inv = false) const
  { return cdef_object (m_rep->permute (vec, inv)); }

  cdef_object resize (const dim_vector& dv, bool fill = false) const
  { return cdef_object (m_rep->resize (dv, fill)); }

  cdef_object transpose () const
  { return cdef_object (m_rep->transpose ()); }

  std::size_t byte_size () const { return m_rep->byte_size (); }

protected:

  cdef_object (cdef_object_rep *r) : m_rep (r)
  { panic_if (! r); }

  cdef_object_rep * get_rep () { return m_rep; }

  void make_unique (int ignore_copies)
  {
    if (m_rep->m_count > ignore_copies + 1)
      *this = clone ();
  }

private:

  OCTINTERP_API void maybe_mutate ();

  cdef_object_rep *m_rep;
};

inline cdef_object
cdef_object_rep::try_narrowing_conversion ()
{
  return cdef_object ();
}

inline cdef_object
cdef_object_rep::wrap () const
{
  m_count++;
  return cdef_object (const_cast<cdef_object_rep *> (this));
}

inline cdef_object
cdef_object_rep::adopt (cdef_object_rep *r)
{
  return cdef_object (r);
}

class OCTINTERP_API cdef_object_base : public cdef_object_rep
{
public:

  cdef_object_base ()
    : cdef_object_rep (), m_klass ()
  { }

  cdef_object_base& operator = (const cdef_object_base&) = delete;

  ~cdef_object_base () { }

  OCTINTERP_API cdef_class get_class () const;

  OCTINTERP_API void set_class (const cdef_class& cls);

  cdef_object_rep * empty_clone () const
  {
    return new cdef_object_base (*this);
  }

  OCTINTERP_API cdef_object_rep * make_array () const;

  Array<cdef_object> array_value () const
  {
    Array<cdef_object> retval (dim_vector (1, 1));
    retval(0) = wrap ();
    return retval;
  }

  // Keep the base-class overloads visible; declaring the single-index form
  // below would otherwise hide them for this class and every derived one.
  using cdef_object_rep::checkelem;

  OCTINTERP_API cdef_object checkelem (octave_idx_type n) const;

protected:

  // Restricted copying!
  cdef_object_base (const cdef_object_base& obj)
    : cdef_object_rep (obj), m_klass (obj.m_klass)
  { }

private:

  // The class of the object
  cdef_object m_klass;
};

class OCTINTERP_API cdef_object_array : public cdef_object_base
{
public:

  cdef_object_array () : cdef_object_base () { }

  OCTINTERP_API cdef_object_array (const Array<cdef_object>& a);

  //! Build an array of a caller-supplied class.  Use this when the elements
  //! cannot supply the class themselves, i.e., when the array is empty or
  //! still contains holes to be filled in later.
  OCTINTERP_API cdef_object_array (const Array<cdef_object>& a,
                                   const cdef_class& cls);

  cdef_object_array& operator = (const cdef_object_array&) = delete;

  ~cdef_object_array () = default;

  OCTINTERP_API cdef_object_rep * clone () const;

  OCTINTERP_API cdef_object try_narrowing_conversion ();

  dim_vector dims () const { return m_array.dims (); }

  OCTINTERP_API void
  break_closure_cycles (const std::shared_ptr<stack_frame>& frame);

  bool is_valid () const { return true; }

  bool is_array () const { return true; }

  Array<cdef_object> array_value () const { return m_array; }

  cdef_object checkelem (octave_idx_type n) const
  { return m_array.checkelem (n); }

  cdef_object checkelem (octave_idx_type i, octave_idx_type j) const
  { return m_array.checkelem (i, j); }

  cdef_object checkelem (octave_idx_type i, octave_idx_type j,
                         octave_idx_type k) const
  { return m_array.checkelem (i, j, k); }

  cdef_object checkelem (const Array<octave_idx_type>& ra_idx) const
  { return m_array.checkelem (ra_idx); }

  OCTINTERP_API octave_value_list
  subsref (const std::string& type, const std::list<octave_value_list>& idx,
           int nargout, std::size_t& skip, const cdef_class& context,
           bool auto_add);

  OCTINTERP_API octave_value
  subsasgn (const std::string& type, const std::list<octave_value_list>& idx,
            const octave_value& rhs);

  OCTINTERP_API octave_value reshape (const dim_vector& new_dims) const;

  void set_property (octave_idx_type idx, const std::string& pname,
                     const octave_value& pval)
  {
    cdef_object& tmp = m_array.elem (idx);

    return tmp.put (pname, pval);
  }

  octave_idx_type numel () const { return m_array.numel (); }

  //! Checks access/visibility
  octave_value
  get_property (octave_idx_type idx, const std::string& pname) const
  {
    cdef_object tmp = m_array.elem (idx);

    return tmp.get (pname);
  }

  OCTINTERP_API cdef_object_rep *
  permute (const Array<int>& vec, bool inv = false) const;

  OCTINTERP_API cdef_object_rep *
  resize (const dim_vector& dv, bool fill = false) const;

  cdef_object_rep * transpose () const;

  void fill_empty_values () { fill_empty_values (m_array); }

  OCTINTERP_API void fill_empty_values (Array<cdef_object>& arr);

  OCTINTERP_API void mark_as_constructed ();

  OCTINTERP_API void mark_as_constructed (const cdef_class& cls);

  OCTINTERP_API std::size_t byte_size () const;

private:

  Array<cdef_object> m_array;

  // Private copying!
  cdef_object_array (const cdef_object_array& obj)
    : cdef_object_base (obj), m_array (obj.m_array)
  { }
};

class OCTINTERP_API cdef_object_scalar : public cdef_object_base
{
public:

  cdef_object_scalar () : cdef_object_base () { }

  cdef_object_scalar& operator = (const cdef_object_scalar&) = delete;

  ~cdef_object_scalar () = default;

  dim_vector dims () const { return dim_vector (1, 1); }

  void break_closure_cycles (const std::shared_ptr<stack_frame>& frame);

  void put (const std::string& pname, const octave_value& val)
  {
    m_map.assign (pname, val);
  }

  octave_value get (const std::string& pname) const
  {
    Cell val = m_map.contents (pname);

    if (val.numel () < 1)
      error ("get: unknown slot: %s", pname.c_str ());

    return val(0, 0);
  }

  void set_property (octave_idx_type idx, const std::string& pname,
                     const octave_value& pval)
  {
    if (idx != 0)
      error ("invalid index");  // FIXME

    put (pname, pval);
  }

  octave_value
  get_property (octave_idx_type idx, const std::string& pname) const
  {
    if (idx != 0)
      error ("invalid index");  // FIXME

    return get (pname);
  }

  OCTINTERP_API octave_value_list
  subsref (const std::string& type, const std::list<octave_value_list>& idx,
           int nargout, std::size_t& skip, const cdef_class& context,
           bool auto_add);

  OCTINTERP_API octave_value
  subsasgn (const std::string& type, const std::list<octave_value_list>& idx,
            const octave_value& rhs);

  octave_value reshape (const dim_vector& new_dims) const;

  cdef_object_rep *
  permute ([[maybe_unused]] const Array<int>& vec,
           [[maybe_unused]] bool inv = false) const
  {
    return clone ();
  }

  octave_idx_type numel () const { return 1; }

  OCTINTERP_API cdef_object_rep *
  resize (const dim_vector& dv, bool fill = false) const;

  cdef_object_rep * transpose () const
  {
    return clone ();
  }

  OCTINTERP_API void mark_for_construction (const cdef_class&);

  OCTINTERP_API bool is_constructed_for (const cdef_class& cls) const;

  OCTINTERP_API bool
  is_partially_constructed_for (const cdef_class& cls) const;

  void mark_as_constructed () { m_ctor_list.clear (); }

  OCTINTERP_API void mark_as_constructed (const cdef_class& cls);

  bool is_constructed () const { return m_ctor_list.empty (); }

  std::size_t byte_size () const { return m_map.byte_size (); }

  std::string enum_member_name () const { return m_enum_member_name; }

  bool is_enum_member () const { return ! m_enum_member_name.empty (); }

  void set_enum_member_name (const std::string& nm)
  {
    m_enum_member_name = nm;
  }

  octave_value builtin_value () const { return m_builtin_value; }

  void set_builtin_value (const octave_value& val) { m_builtin_value = val; }

protected:

  // Object property values
  octave_scalar_map m_map;

  // Internal/temporary structure used during object construction
  std::map< cdef_class, std::list<cdef_class>> m_ctor_list;

  //! The enumeration member this object is, empty if none.  A copy of a
  //! member is the same member.
  std::string m_enum_member_name;

  //! The value of a member of an enumeration class derived from a built-in
  //! class, undefined for any other object.
  octave_value m_builtin_value;

protected:

  // Restricted object copying!
  cdef_object_scalar (const cdef_object_scalar& obj)
    : cdef_object_base (obj), m_map (obj.m_map), m_ctor_list (obj.m_ctor_list),
      m_enum_member_name (obj.m_enum_member_name),
      m_builtin_value (obj.m_builtin_value)
  { }
};

class OCTINTERP_API handle_cdef_object : public cdef_object_scalar
{
public:

  handle_cdef_object ()
    : cdef_object_scalar (), m_creation_index (s_creation_count++)
  { }

  handle_cdef_object& operator = (const handle_cdef_object&) = delete;

  OCTINTERP_API ~handle_cdef_object ();

  cdef_object_rep * clone () const
  {
    handle_cdef_object *obj = const_cast<handle_cdef_object *> (this);
    obj->m_count++;
    return obj;
  }

  cdef_object_rep * copy () const
  {
    return new handle_cdef_object (*this);
  }

  bool is_valid () const { return true; }

  bool is_handle_object () const { return true; }

  std::size_t byte_size () const { return sizeof (void *); }

  //! The order in which handle objects were created, by which the relational
  //! operators of the handle class order them.
  std::uint64_t creation_index () const { return m_creation_index; }

protected:

  // Restricted copying!
  handle_cdef_object (const handle_cdef_object& obj)
    : cdef_object_scalar (obj), m_creation_index (s_creation_count++)
  { }

private:

  std::uint64_t m_creation_index;

  static std::uint64_t s_creation_count;
};

class OCTINTERP_API value_cdef_object : public cdef_object_scalar
{
public:

  value_cdef_object () : cdef_object_scalar () { }

  value_cdef_object& operator = (const value_cdef_object&) = delete;

  OCTINTERP_API ~value_cdef_object ();

  cdef_object_rep * clone () const
  {
    return new value_cdef_object (*this);
  }

  cdef_object_rep * copy () const { return clone (); }

  bool is_valid () const { return true; }

  bool is_value_object () const { return true; }

private:

  // Private copying!
  value_cdef_object (const value_cdef_object& obj)
    : cdef_object_scalar (obj)
  { }
};

class OCTINTERP_API cdef_meta_object_rep : public handle_cdef_object
{
public:

  cdef_meta_object_rep () : handle_cdef_object () { }

  cdef_meta_object_rep& operator = (const cdef_meta_object_rep&) = delete;

  ~cdef_meta_object_rep () = default;

  cdef_object_rep * copy () const
  { return new cdef_meta_object_rep (*this); }

  bool is_meta_object () const { return true; }

  virtual bool is_class () const { return false; }

  virtual bool is_property () const { return false; }

  virtual bool is_method () const { return false; }

  virtual bool is_package () const { return false; }

  std::string doc_string () const
  {
    std::string desc = get ("Description").string_value ();
    std::string detail = get ("DetailedDescription").string_value ();
    if (desc.empty ())
      return detail;
    if (detail.empty ())
      return desc;
    return desc + "\n" + detail;
  }

  virtual octave_value_list
  meta_subsref (const std::string& /* type */,
                const std::list<octave_value_list>& /* idx */,
                int /* nargout */)
  {
    error ("subsref: invalid meta object");
  }

  virtual void meta_release () { }

  virtual bool meta_accepts_postfix_index (char /* type */) const
  {
    return false;
  }

protected:

  // Restricted copying!
  cdef_meta_object_rep (const cdef_meta_object_rep& obj)
    : handle_cdef_object (obj)
  { }
};

class OCTINTERP_API cdef_meta_object : public cdef_object
{
public:

  cdef_meta_object () : cdef_object () { }

  // Object consistency is checked in sub-classes.
  cdef_meta_object (const cdef_meta_object& obj) : cdef_object (obj) { }

  cdef_meta_object (const cdef_object& obj) : cdef_object (obj) { }

  cdef_meta_object& operator = (const cdef_object&) = delete;

  ~cdef_meta_object () = default;

  bool is_class () const { return get_rep ()->is_class (); }

  bool is_property () const { return get_rep ()->is_property (); }

  bool is_method () const { return get_rep ()->is_method (); }

  bool is_package () const { return get_rep ()->is_package (); }

  std::string doc_string () const { return get_rep ()->doc_string (); }

  octave_value_list
  meta_subsref (const std::string& type,
                const std::list<octave_value_list>& idx, int nargout)
  {
    return get_rep ()->meta_subsref (type, idx, nargout);
  }

  void meta_release () { get_rep ()->meta_release (); }

  bool meta_accepts_postfix_index (char type) const
  {
    return get_rep ()->meta_accepts_postfix_index (type);
  }

protected:

  cdef_meta_object (cdef_meta_object_rep *r) : cdef_object (r) { }

private:

  cdef_meta_object_rep * get_rep ()
  {
    cdef_object_rep *r = cdef_object::get_rep ();

    if (! r->is_meta_object ())
      error ("internal error: invalid meta object");

    return static_cast<cdef_meta_object_rep *> (r);
  }

  const cdef_meta_object_rep * get_rep () const
  {
    const cdef_object_rep *r = cdef_object::get_rep ();

    if (! r->is_meta_object ())
      error ("internal error: invalid meta object");

    return static_cast<const cdef_meta_object_rep *> (r);
  }
};

OCTAVE_END_NAMESPACE(octave)

#endif
