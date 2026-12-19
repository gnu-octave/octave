////////////////////////////////////////////////////////////////////////
//
// Copyright (C) 2025-2026 The Octave Project Developers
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

#include "byte-swap.h"

#include "cdef-class.h"
#include "cdef-utils.h"
#include "error.h"
#include "interpreter-private.h"
#include "load-save.h"
#include "ls-mat-subsys.h"
#include "ov-classdef.h"
#include "ov-oncleanup.h"

static uint32_t MIN_FILEWRAPPER_VERSION = 2;
static uint32_t MCOS_MAGIC_NUMBER = 0xDD000000;

static inline bool
is_valid_mcos_object (const octave_value& metadata)
{
  // Metadata must be N X 1 uint32 array, N>=3
  if (! metadata.is_uint32_type ())
    return false;

  const uint32NDArray& md = metadata.uint32_array_value ();
  if (md.ndims () != 2)
    return false;

  dim_vector dv = md.dims ();
  if (dv(1) != 1)
    return false;

  if (md.numel () < 3)
    return false;

  // first value must be 0xDD000000
  if (static_cast<uint32_t> (md(0, 0)) != MCOS_MAGIC_NUMBER)
    return false;

  return true;
}

// Members of an enumeration class are stored as a scalar struct with the
// field "EnumerationInstanceTag" set to 0xDD000000, followed by the fields
// "ClassName", "ValueNames", "Values", "ValueIndices" and "BuiltinClassName".

static inline bool
is_mcos_enum (const octave_value& metadata)
{
  if (! metadata.isstruct () || metadata.numel () != 1)
    return false;

  const octave_scalar_map md = metadata.scalar_map_value ();

  for (const char *field : {"EnumerationInstanceTag", "ClassName",
                            "ValueNames", "Values", "ValueIndices",
                            "BuiltinClassName"})
    if (! md.contains (field))
      return false;

  const octave_value& tag = md.contents ("EnumerationInstanceTag");

  return (tag.is_uint32_type () && tag.is_scalar_type ()
          && static_cast<uint32_t> (tag.uint32_scalar_value ())
             == MCOS_MAGIC_NUMBER);
}

OCTAVE_BEGIN_NAMESPACE(octave)

static octave_value
search_mcos_classdef_objects (const octave_value& val, bool save_mode)
{
  if (save_mode && (val.is_classdef_object ()
                    || val.type_id () == octave_oncleanup::static_type_id ()))
    {
      subsystem_handler *sh = octave::__get_load_save_system__ ().get_subsystem_handler ();

      if (val.is_classdef_object ()
          && val.classdef_object_value ()->is_enum_value ())
        return octave_value (sh->mcos_enum_metadata (val, true));

      return octave_value (sh->set_mcos_object_metadata (val));
    }
  else if (! save_mode && is_valid_mcos_object (val))
    {
      return load_mcos_object (val);
    }
  else if (! save_mode && is_mcos_enum (val))
    {
      return load_mcos_enum (val);
    }

  // iterate through cell arrays
  if (val.iscell ())
    {
      Cell cv = val.cell_value ();
      for (octave_idx_type i = 0; i < cv.numel (); i++)
        cv(i) = search_mcos_classdef_objects (cv(i), save_mode);

      return cv;
    }

  // iterate through struct arrays
  if (val.isstruct ())
    {
      if (val.is_scalar_type ())
        {
          octave_scalar_map mv = val.scalar_map_value ();
          for (auto it = mv.begin (); it != mv.end (); ++it)
            {
              std::string field_name = mv.key (it);
              octave_value field_val = mv.contents (it);
              mv.assign (field_name,
                         search_mcos_classdef_objects (field_val, save_mode));
            }
          return octave_value (mv);
        }
      else
        {
          octave_map mv = val.map_value ();
          string_vector field_names = mv.fieldnames ();

          for (octave_idx_type field_idx = 0; field_idx < field_names.numel ();
               field_idx++)
            {
              std::string field_name = field_names[field_idx];
              Cell field_values = mv.contents (field_name);

              for (octave_idx_type i = 0; i < field_values.numel (); i++)
                field_values(i) = search_mcos_classdef_objects (field_values(i),
                                                                save_mode);

              mv.assign (field_name, field_values);
            }

          return octave_value (mv);
        }
    }

  return val;
}

octave_value
load_mcos_object (const octave_value& objmetadata, bool as_struct)
{
  // Object metadata is a Nx1 uint32 array with the following structure:
  // [0xDD000000, objdims, dim1, dim2, ..., dimN,
  // object_id1, object_id2, ..., object_idN,
  // class_id]

  octave::load_save_system& lss = octave::__get_load_save_system__ ();
  octave::subsystem_handler *sh = lss.get_subsystem_handler ();

  const octave_uint32 *dt = objmetadata.uint32_array_value ().data ();
  if (static_cast<uint32_t>(dt[0]) != MCOS_MAGIC_NUMBER)
    {
      warning_with_id ("Octave:load:invalid-mcos-object",
                       "load: invalid MCOS object metadata.  Returning as %s",
                       objmetadata.class_name ().c_str ());
      return objmetadata;
    }
  int32_t objdims = dt[1];

  dim_vector dv;
  dv.resize (objdims);
  for (octave_idx_type i = 0; i < objdims; i++)
    dv(i) = dt[2 + i];

  int nobjects = dv.numel ();
  std::vector<std::tuple<octave_map, uint32_t, bool>> m (nobjects);

  for (octave_idx_type i = 0; i < nobjects; i++)
    std::get<uint32_t> (m[i]) = dt[2 + objdims + i];

  uint32_t class_id = dt[2 + objdims + nobjects];
  std::string classname = sh->get_class_name (class_id);

  bool skip_constructor = true;
  octave::cdef_class cls;
  if (! as_struct)
    {
      // "function_handle_workspace" objects contain data of the workspace
      // context of function handles.  Return it as structure.
      // FIXME: Add compatible implementation of this class.
      if (classname == "function_handle_workspace")
        as_struct = true;
      else if (classname == "onCleanup")
        {
          // Matlab saves an onCleanup object without its task.  Load it as an
          // onCleanup object without a task.
          if (nobjects != 1)
            {
              warning_with_id ("Octave:load:classdef-not-supported",
                               "load: array of onCleanup objects cannot be loaded.  Returning as %s",
                               objmetadata.class_name ().c_str ());
              return objmetadata;
            }

          uint32_t obj_id = std::get<uint32_t> (m[0]);
          if (! lss.is_mcos_object_cache_entry (obj_id))
            {
              octave_value ovc (new octave_oncleanup ());
              lss.set_mcos_object_cache_entry (obj_id, ovc);
            }

          return lss.get_mcos_object_cache_entry (obj_id);
        }
      else
        {
          if (sh->is_missing_class (classname))
            return objmetadata;

          cls = octave::lookup_class (classname, false, true);
          if (! cls.ok ())
            {
              sh->add_missing_class (classname);
              warning_with_id ("Octave:load:classdef-not-found",
                               "load: class '%s' not found.  Element loaded as %s",
                               classname.c_str (),
                               objmetadata.class_name ().c_str ());

              return objmetadata;
            }

          // The objects of an enumeration class are its members, which are
          // stored by their names.

          if (cls.is_enumeration ())
            {
              warning_with_id ("Octave:load:classdef-not-found",
                               "load: the file holds objects of the enumeration class '%s' that are not members.  Element loaded as %s",
                               classname.c_str (),
                               objmetadata.class_name ().c_str ());

              return objmetadata;
            }

          skip_constructor = ! cls.get ("ConstructOnLoad").bool_value ();
        }
    }

  for (octave_idx_type i = 0; i < nobjects; i++)
    {
      uint32_t obj_id = std::get<uint32_t> (m[i]);
      if (! obj_id)
        {
          // FIXME: Properly support deleted objects.
          warning_with_id ("Octave:load:deleted-object",
                           "load: object of class '%s' was deleted in MATLAB "
                           "and cannot be loaded.  Returning metadata",
                           classname.c_str ());
          return objmetadata;
        }
      if (! lss.is_mcos_object_cache_entry (obj_id))
        {
          if (! as_struct)
            {
              // put (scalar) object in cache for this object ID
              octave_value ovc
                = cls.construct (octave_value_list (), skip_constructor);
              lss.set_mcos_object_cache_entry (obj_id, ovc);
            }

          auto [saveobj_type, obj_type_id, obj_dep_id]
            = sh->get_object_dependencies (obj_id);

          std::get<octave_map> (m[i])
            = sh->get_object_properties (obj_type_id, class_id, saveobj_type,
                                         as_struct);
          std::get<bool> (m[i]) = saveobj_type;

          if (! as_struct && sh->check_dyn_props (obj_dep_id))
            warning_with_id ("Octave:load:dynamic-properties-not-supported",
                             "load: dynamic properties cannot be loaded and "
                             "will be skipped ");
        }
    }

  if (as_struct)
    {
      OCTAVE_LOCAL_BUFFER (octave_map, map_list, nobjects);

      octave_idx_type j = 0;
      for (octave_idx_type i = 0; i < nobjects; i++)
        {
          if ((std::get<octave_map> (m[i])).isfield ("any"))
            {
              // object was saved with overloaded "saveobj" method that
              // returns a different type
              octave_value any_val
                = ((std::get<octave_map> (m[i])).getfield ("any"))(0);
              // FIXME: This is specifically for loading
              //        "function_handle_workspace" objects saved with MATLAB.
              //        Do we need to be more generic?
              if (any_val.iscell () && any_val.numel () > 1)
                {
                  Cell any_cell = any_val.cell_value ();
                  map_list[j] = any_cell(1).scalar_map_value ();
                }
            }
          else
            map_list[j] = std::get<octave_map> (m[i]);

          j++;
        }

      if (j == 1)
        return map_list[0];
      else
        return octave_map::cat (-1, nobjects, map_list);
    }
  else
    {
      // create object with loaded data
      octave_value obj = cls.construct (octave_value_list (), true);
      octave_classdef *objdef = obj.classdef_object_value ();
      objdef->loadobj (m, dv);

      return obj;
    }
}

//! Load the members of an enumeration class from @p metadata, the struct a
//! MAT-file stores them as: the class ID, the indices into the name table of
//! the distinct member names, for each element the index of its name among
//! them, starting at 0, and for a class derived from a built-in class the ID
//! of that class and references to objects whose one property holds the
//! saved value of each distinct member.

octave_value
load_mcos_enum (const octave_value& metadata)
{
  if (! is_mcos_enum (metadata))
    {
      warning_with_id ("Octave:load:invalid-mcos-object",
                       "load: invalid MCOS object metadata.  Returning as %s",
                       metadata.class_name ().c_str ());
      return metadata;
    }

  subsystem_handler *sh = __get_load_save_system__ ().get_subsystem_handler ();

  const octave_scalar_map md = metadata.scalar_map_value ();

  uint32_t class_id = md.contents ("ClassName").uint32_scalar_value ().value ();
  std::string classname = sh->get_class_name (class_id);

  if (sh->is_missing_class (classname))
    return metadata;

  cdef_class cls = lookup_class (classname, false, true);

  if (! cls.ok ())
    {
      sh->add_missing_class (classname);
      warning_with_id ("Octave:load:classdef-not-found",
                       "load: class '%s' not found.  Element loaded as %s",
                       classname.c_str (), metadata.class_name ().c_str ());

      return metadata;
    }

  if (! cls.is_enumeration ())
    {
      warning_with_id ("Octave:load:classdef-not-found",
                       "load: the file holds members of class '%s', which is not an enumeration class.  Element loaded as %s",
                       classname.c_str (), metadata.class_name ().c_str ());

      return metadata;
    }

  uint32NDArray value_names = md.contents ("ValueNames").uint32_array_value ();
  uint32NDArray value_indices
    = md.contents ("ValueIndices").uint32_array_value ();
  Cell refs = md.contents ("Values").cell_value ();
  uint32_t builtin_id
    = md.contents ("BuiltinClassName").uint32_scalar_value ().value ();

  // The saved value of a member is the property BUILTIN.Data of the object
  // its reference names, BUILTIN being the built-in class.

  std::string value_prop;
  if (builtin_id)
    value_prop = sh->get_class_name (builtin_id) + ".Data";

  octave_idx_type k = value_names.numel ();
  std::vector<std::string> distinct (k);
  Cell distinct_values (dim_vector (k, 1), octave_value ());

  for (octave_idx_type j = 0; j < k; j++)
    {
      distinct[j] = sh->get_name (value_names(j).value ());

      if (! builtin_id || j >= refs.numel () || ! is_valid_mcos_object (refs(j)))
        continue;

      const uint32NDArray ref = refs(j).uint32_array_value ();
      uint32_t ndims = ref(1).value ();

      if (ref.numel () != ndims + 4)
        continue;

      uint32_t obj_id = ref(2 + ndims).value ();
      uint32_t obj_class_id = ref(3 + ndims).value ();

      auto [saveobj_type, obj_type_id, obj_dep_id]
        = sh->get_object_dependencies (obj_id);

      octave_map props = sh->get_object_properties (obj_type_id, obj_class_id,
                                                    saveobj_type, true);

      if (props.isfield (value_prop))
        distinct_values(j) = props.contents (value_prop)(0);
    }

  Array<std::string> names (value_indices.dims ());
  Cell values (value_indices.dims (), octave_value ());

  for (octave_idx_type i = 0; i < names.numel (); i++)
    {
      uint32_t idx = value_indices.xelem (i).value ();

      if (idx >= k)
        error ("load: invalid data for members of the enumeration class '%s'",
               classname.c_str ());

      names.xelem (i) = distinct[idx];
      values.xelem (i) = distinct_values.xelem (idx);
    }

  return octave_classdef::enum_from_names (cls, names, values);
}

bool
subsystem_handler::read_mat_subsystem (const octave_value& subsys, bool swap)
{
  if (! subsys.isstruct ())
    return false;

  const octave_scalar_map& subsys_map = subsys.scalar_map_value ();

  if (subsys_map.contains ("MCOS"))
    {
      const octave_value& mcos_data = subsys_map.contents ("MCOS");
      if (mcos_data.is_defined () && ! mcos_data.isempty ()
          && ! read_filewrapper (mcos_data.cell_value (), swap))
        return false;
    }

  if (subsys_map.contains ("java"))
    {
      const octave_value& java_data = subsys_map.contents ("java");
      if (java_data.is_defined () && ! java_data.isempty ())
        m_type_java = java_data;
    }

  if (subsys_map.contains ("handle"))
    {
      const octave_value& handle_data = subsys_map.contents ("handle");
      if (handle_data.is_defined () && ! handle_data.isempty ())
        m_type_handle = handle_data;
    }

  return true;
}

bool
subsystem_handler::read_filewrapper (const Cell& fwrap_data, bool swap)
{
  const octave_value& fwrap_metadata = fwrap_data(0, 0);
  if (! fwrap_metadata.is_uint8_type ())
    return false;

  const uint8NDArray& fwrap_metadata_array = fwrap_metadata.uint8_array_value ();

  // check version compatibility
  uint32_t version;
  std::memcpy (&version, fwrap_metadata_array.data (), sizeof (version));
  if (swap)
    swap_bytes<4> (&version, 1);
  if (version > m_filewrapper_version || version < MIN_FILEWRAPPER_VERSION)
    error ("load: filewrapper version %u is not supported.  MCOS objects cannot be loaded.",
           version);

  // get number of unique property names and class names
  std::memcpy (&m_num_names, fwrap_metadata_array.data () + 4,
               sizeof (m_num_names));
  if (swap)
    swap_bytes<4> (&m_num_names, 1);

  // read region offsets
  for (octave_idx_type i = 0; i < 8; i++)
    {
      std::memcpy (m_region_offsets.data () + i,
                   fwrap_metadata_array.data () + 8 + i * 4,
                   sizeof (int32_t));
      if (swap)
        swap_bytes<4> (&m_region_offsets[i], 1);
    }

  // read property names and class names
  // stored as list of null terminated integers
  m_prop_class_names.resize (m_num_names);
  size_t name_offset = 40;
  for (uint32_t i = 0; i < m_num_names; i++)
    {
      size_t start_offset = name_offset;
      while (static_cast<uint8_t> (fwrap_metadata_array(name_offset)) != 0)
        name_offset++;

      std::string name;
      for (size_t j = start_offset; j < name_offset; j++)
        name += static_cast<char> (fwrap_metadata_array(j));

      m_prop_class_names[i] = name;
      name_offset++;  // skip the null terminator
    }

  // read property values
  // Property values are stored in fwrap_data(2:end-X) where:
  // X = [1,2,3] for Filewrapper version [2,3,4]
  int prop_vals_idx_end = version - 1;  // simple hack for above mapping
  // ignore first 2 entries as well
  octave_idx_type prop_vals_size = fwrap_data.numel () - prop_vals_idx_end - 2;
  if (prop_vals_size > 0)
    {
      m_fwrap_prop_vals.resize (prop_vals_size);
      for (octave_idx_type i = 0; i < prop_vals_size; i++)
        m_fwrap_prop_vals[i] = fwrap_data(2 + i);
    }
  else
    m_fwrap_prop_vals.clear ();  // mark undefined

  // Default values are stored in fwrap_data(end).
  m_fwrap_default_vals = fwrap_data(fwrap_data.numel () - 1).cell_value ();

  // Version 4 stores two more cells for each class before them.
  if (version >= 4)
    {
      octave_idx_type n = fwrap_data.numel ();
      m_fwrap_class_structs = fwrap_data(n - 3).cell_value ();
      m_fwrap_class_ints = fwrap_data(n - 2).int32_array_value ();
    }

  // read m_class_name_refs
  // contains list of indices to classname and namespace qualifier (if any) for
  // each class
  size_t class_name_size = (m_region_offsets[1] - m_region_offsets[0]) / 4;
  m_class_name_refs.resize (class_name_size);
  for (size_t i = 0; i < class_name_size; i++)
    {
      uint32_t val;
      std::memcpy (&val,
                   fwrap_metadata_array.data () + m_region_offsets[0] + i * 4,
                   sizeof (val));
      if (swap)
        swap_bytes<4> (&val, 1);
      m_class_name_refs[i] = val;
    }

  // read m_object_id_refs
  // contains class ID, object_type_ID, dependency_ID for each object
  size_t object_id_size = (m_region_offsets[3] - m_region_offsets[2]) / 4;
  m_object_id_refs.resize (object_id_size);
  for (size_t i = 0; i < object_id_size; i++)
    {
      uint32_t val;
      std::memcpy (&val,
                   fwrap_metadata_array.data () + m_region_offsets[2] + i * 4,
                   sizeof (val));
      if (swap)
        swap_bytes<4> (&val, 1);
      m_object_id_refs[i] = val;
    }

  // read m_object_prop_fields
  // contains blocks of property name indexes and values for each object
  size_t object_prop_size = (m_region_offsets[4] - m_region_offsets[3]) / 4;
  m_object_prop_fields.resize (object_prop_size);
  for (size_t i = 0; i < object_prop_size; i++)
    {
      uint32_t val;
      std::memcpy (&val,
                   fwrap_metadata_array.data () + m_region_offsets[3] + i * 4,
                   sizeof (val));
      if (swap)
        swap_bytes<4> (&val, 1);
      m_object_prop_fields[i] = val;
    }

  // read m_saveobj_prop_fields
  // contains value index for each object with custom saveobj return types
  size_t saveobj_prop_size = (m_region_offsets[2] - m_region_offsets[1]) / 4;
  m_saveobj_prop_fields.resize (saveobj_prop_size);
  for (size_t i = 0; i < saveobj_prop_size; i++)
    {
      uint32_t val;
      std::memcpy (&val,
                   fwrap_metadata_array.data () + m_region_offsets[1] + i * 4,
                   sizeof (val));
      if (swap)
        swap_bytes<4> (&val, 1);
      m_saveobj_prop_fields[i] = val;
    }

  // read m_dynamic_prop_refs
  // lists dynamic properties (if any) for each object dependency ID
  size_t dynamic_prop_size = (m_region_offsets[5] - m_region_offsets[4]) / 4;
  m_dynamic_prop_refs.resize (dynamic_prop_size);
  for (size_t i = 0; i < dynamic_prop_size; i++)
    {
      uint32_t val;
      std::memcpy (&val,
                   fwrap_metadata_array.data () + m_region_offsets[4] + i * 4,
                   sizeof (val));
      if (swap)
        swap_bytes<4> (&val, 1);
      m_dynamic_prop_refs[i] = val;
    }

  return true;
}

std::string
subsystem_handler::get_class_name (const uint32_t class_id)
{
  // (namespace_idx, classname_idx, X, X)
  // ordered by class ID

  constexpr int block_size = 4;

  // Class ID 0 is a placeholder without a name.
  if (class_id < 1 || (class_id + 1) * block_size > m_class_name_refs.size ())
    error ("load: invalid class ID %u in MAT-file subsystem", class_id);

  uint32_t namespace_idx = m_class_name_refs[class_id * block_size];
  uint32_t class_idx = m_class_name_refs[class_id * block_size + 1];

  std::string classname;
  if (namespace_idx)
    classname = get_name (namespace_idx) + ".";
  classname += get_name (class_idx);
  return classname;
}

//! The name at the 1-based index @p name_idx of the name table.
std::string
subsystem_handler::get_name (const uint32_t name_idx) const
{
  if (name_idx < 1 || name_idx > m_prop_class_names.numel ())
    error ("load: invalid name index %u in MAT-file subsystem", name_idx);

  return m_prop_class_names[name_idx - 1];
}

std::tuple<bool, uint32_t, uint32_t>
subsystem_handler::get_object_dependencies (const uint32_t obj_id)
{
  // (class_ID, X, X, saveobj_ID, normal_obj_ID, dependency_ID)
  // ordered by object ID

  constexpr int block_size = 6;
  bool saveobj_type = true;

  if ((obj_id + 1) * block_size > m_object_id_refs.size ())
    error ("load: invalid object ID %u in MAT-file subsystem", obj_id);

  uint32_t obj_dep_id = m_object_id_refs[obj_id * block_size + 5];
  uint32_t obj_con_id = m_object_id_refs[obj_id * block_size + 3];
  if (! obj_con_id)
    {
      saveobj_type = false;
      obj_con_id = m_object_id_refs[obj_id * block_size + 4];
    }

  return {saveobj_type, obj_con_id, obj_dep_id};
}

octave_map
subsystem_handler::get_object_properties (const uint32_t obj_type_id,
                                          const uint32_t class_id,
                                          const bool saveobj_ret_type,
                                          bool as_struct)
{
  // (nprops, prop1_name_idx, prop1_val_type, prop1_val, prop2_name_idx ...)
  // ordered by object type ID

  const std::vector<uint32_t>& offset_fields
    = saveobj_ret_type ? m_saveobj_prop_fields : m_object_prop_fields;
  const uint32_t* ptr = offset_fields.data();
  const uint32_t* end_ptr = ptr + offset_fields.size();

  // skip to the correct obj_type_id block
  constexpr int block_size = 3;
  for (uint32_t current_id = 0; current_id < obj_type_id; current_id++)
    {
      uint32_t nprops = *ptr++;
      ptr += nprops * block_size;
      ptr += (1 + (nprops * block_size)) % 2;  // padding
      if (ptr >= end_ptr)
        error ("Could not load file");
    }

  octave_idx_type nprops = *ptr++;
  octave_map prop_vals;
  if (! as_struct)
    {
      octave_value& default_vals = m_fwrap_default_vals(class_id);
      default_vals = search_mcos_classdef_objects (default_vals, false);
      prop_vals = default_vals.map_value ();
    }

  for (octave_idx_type i = 0; i < nprops && ptr + 2 < end_ptr; i++)
    {
      uint32_t prop_name_idx = *ptr++;
      uint32_t prop_val_type = *ptr++;
      uint32_t prop_val_idx = *ptr++;

      const std::string& prop_name = m_prop_class_names[prop_name_idx - 1];

      switch (prop_val_type)
        {
        case 0:
          // Property value is enum/string reference
          {
            warning_with_id ("Octave:load:enum-string-ref",
                   "load: property '%s' is an enum reference.  "
                   "This may not be supported and is read as a string.",
                   prop_name.c_str ());
            const std::string& prop_val = m_prop_class_names[prop_val_idx - 1];
            prop_vals.assign (prop_name, octave_value (prop_val));
          }
          break;

        case 1:
          // Property value points to a cell in m_fwrap_prop_vals
          {
            octave_value& prop_val = m_fwrap_prop_vals[prop_val_idx];
            prop_val = search_mcos_classdef_objects (prop_val, false);
            prop_vals.assign (prop_name, prop_val);
          }
          break;

        case 2:
          // prop_val_idx is the property value itself? (Not sure)
          {
            prop_vals.assign (prop_name, octave_value (prop_val_idx));
          }
          break;

        default:
          warning ("load: unknown property value type %u for property '%s'",
                   prop_val_type, prop_name.c_str ());
          break;
        }
    }

  return prop_vals;
}

bool
subsystem_handler::check_dyn_props (const uint32_t obj_dep_id)
{
  // (ndynprops, dynprop1_obj_id, dynprop2_obj_id ...)
  // ordered by dependency ID

  // FIXME: Actually implement support when Octave supports dynamicprops.
  //        For now, only check if exists.

  // Newer filewrapper versions do not write metadata if no dynprops are present.
  // However, older versions write blocks of zeros.
  if (m_dynamic_prop_refs.empty () || (! obj_dep_id))
    return false;  // no dynamic properties present

  const uint32_t *ptr = m_dynamic_prop_refs.data ();
  const uint32_t *end_ptr = ptr + m_dynamic_prop_refs.size ();

  bool has_dyn_props = false;
  for (uint32_t current_id = 0; current_id < obj_dep_id; current_id++)
    {
      uint32_t nprops = *ptr++;
      ptr += nprops;
      ptr += (1 + nprops) % 2;  // padding
      if (ptr >= end_ptr)
          return false;
    }

  uint32_t nprops = *ptr++;
  if (nprops)
    has_dyn_props = true;
  return has_dyn_props;
}

std::pair<std::string, std::string>
subsystem_handler::parse_class_name (const std::string& full_class_name)
{
  std::string namespace_name;
  std::string class_name;

  // separate namespace from class name
  size_t last_dot_pos = full_class_name.find_last_of ('.');
  if (last_dot_pos != std::string::npos)
    {
      namespace_name = full_class_name.substr (0, last_dot_pos);
      class_name = full_class_name.substr (last_dot_pos + 1);
    }
  else
    {
      namespace_name = "";
      class_name = full_class_name;
    }

  return std::make_pair (namespace_name, class_name);
}

uint32_t
subsystem_handler::get_name_index (const std::string& name)
{
  for (octave_idx_type i = 0; i < m_prop_class_names.numel (); i++)
    {
      if (m_prop_class_names[i] == name)
        return i + 1;  // names are 1-indexed
    }

  m_prop_class_names.append (name);
  m_num_names = m_prop_class_names.numel ();
  return m_num_names;
}

uint32_t
subsystem_handler::get_or_create_class_id (const std::string& namespace_name,
                                           const std::string& class_name)
{
  uint32_t current_class_id = 1;
  bool class_exists = false;

  // search through existing m_class_name_refs to find this class
  for (size_t i = 0; i < m_class_name_refs.size(); i += 4)
    {
      uint32_t existing_namespace_idx = m_class_name_refs[i];
      uint32_t existing_class_idx = m_class_name_refs[i + 1];

      std::string existing_namespace
        = ((existing_namespace_idx > 0)
           ? m_prop_class_names[existing_namespace_idx - 1] : "");
      std::string existing_class = m_prop_class_names[existing_class_idx - 1];

      if (existing_namespace == namespace_name && existing_class == class_name)
        {
          class_exists = true;
          break;
        }
      current_class_id++;
    }

  if (! class_exists)
    {
      m_class_id_counter++;

      // individual names can be shared
      uint32_t namespace_idx = (namespace_name.empty()
                                ? 0 : get_name_index (namespace_name));
      uint32_t class_name_idx = get_name_index (class_name);

      m_class_name_refs.push_back (namespace_idx);
      m_class_name_refs.push_back (class_name_idx);
      m_class_name_refs.push_back (0);
      m_class_name_refs.push_back (0);
    }

  return current_class_id;
}

uint32NDArray
subsystem_handler::create_metadata_array (const dim_vector& obj_dims,
                                          const std::vector<uint32_t>& object_ids,
                                          uint32_t class_id)
{
  uint32_t obj_ndims = obj_dims.ndims ();
  uint32_t nobjects = obj_dims.numel ();

  // metadata format: [0xDD000000, objdims, dim1, dim2, ..., dimN,
  //                   object_id1, object_id2, ..., object_idN, class_id]
  uint32NDArray metadata (dim_vector (3 + obj_ndims + nobjects, 1));

  metadata(0) = MCOS_MAGIC_NUMBER;  // magic number for MCOS objects
  metadata(1) = obj_ndims;

  for (uint32_t i = 0; i < obj_ndims; i++)
    metadata(2 + i) = obj_dims(i);

  for (uint32_t i = 0; i < nobjects; i++)
    metadata(2 + obj_ndims + i) = object_ids[i];

  metadata(2 + obj_ndims + nobjects) = class_id;

  return metadata;
}

void
subsystem_handler::process_object_properties (const std::vector<std::tuple<octave_map, uint32_t, bool>>& saveobj_data,
                                              const std::vector<bool>& is_new,
                                              uint32_t class_id)
{
  // Save positions for insertion at the end
  size_t object_id_refs_pos = m_object_id_refs.size ();
  size_t object_prop_fields_pos = m_object_prop_fields.size ();
  size_t saveobj_prop_fields_pos = m_saveobj_prop_fields.size ();

  // local storage for this batch of objects
  std::vector<uint32_t> local_object_id_refs;
  std::vector<uint32_t> local_object_prop_fields;
  std::vector<uint32_t> local_saveobj_prop_fields;
  std::vector<uint32_t> local_dynamic_prop_refs;

  // Number all new objects before processing their properties.  A nested
  // object found in a property is numbered when it is found, and its
  // property data follows that of all objects of this batch, so it must be
  // numbered after all of them.
  for (size_t obj_idx = 0; obj_idx < saveobj_data.size (); obj_idx++)
    {
      if (! is_new[obj_idx])
        continue;

      bool saveobj_ret_type = std::get<bool> (saveobj_data[obj_idx]);

      uint32_t saveobj_object_id = 0;
      uint32_t normal_object_id = 0;

      if (saveobj_ret_type)
        saveobj_object_id = ++m_saveobj_object_counter;
      else
        normal_object_id = ++m_normal_object_counter;

      // TODO: Add dependency IDs
      local_object_id_refs.push_back (class_id);
      local_object_id_refs.push_back (0);
      local_object_id_refs.push_back (0);
      local_object_id_refs.push_back (saveobj_object_id);
      local_object_id_refs.push_back (normal_object_id);
      local_object_id_refs.push_back (0);
    }

  for (size_t obj_idx = 0; obj_idx < saveobj_data.size (); obj_idx++)
    {
      const auto& obj_tuple = saveobj_data[obj_idx];
      const octave_map& prop_map = std::get<octave_map> (obj_tuple);
      bool saveobj_ret_type = std::get<bool> (obj_tuple);

      if (is_new[obj_idx])
        {
          std::vector<uint32_t>& target_prop_fields
            = (saveobj_ret_type ? local_saveobj_prop_fields
                                : local_object_prop_fields);

          string_vector prop_names = prop_map.fieldnames ();
          octave_idx_type num_props = prop_names.numel ();
          target_prop_fields.push_back (num_props);

          for (octave_idx_type prop_idx = 0; prop_idx < num_props; prop_idx++)
            {
              std::string prop_name = prop_names[prop_idx];
              octave_value prop_value = (prop_map.contents (prop_name))(0);

              prop_value = search_mcos_classdef_objects (prop_value, true);

              uint32_t field_name_idx = get_name_index (prop_name);
              uint32_t cell_number_idx = m_fwrap_prop_vals.size ();
              m_fwrap_prop_vals.push_back (prop_value);

              // (field_name_idx, field_val_type, cell_idx)
              target_prop_fields.push_back (field_name_idx);
              target_prop_fields.push_back (1);
              target_prop_fields.push_back (cell_number_idx);
            }

          // TODO: Parse for different property types

          if ((num_props * 3 + 1) % 2 != 0)
            target_prop_fields.push_back (0);  // padding

          // dummy values for compatibility
          local_dynamic_prop_refs.push_back (0);
          local_dynamic_prop_refs.push_back (0);
        }
    }

  // Insert at saved positions instead of appending to end
  m_object_id_refs.insert (m_object_id_refs.begin () + object_id_refs_pos,
                           local_object_id_refs.begin (),
                           local_object_id_refs.end ());
  m_object_prop_fields.insert (m_object_prop_fields.begin () + object_prop_fields_pos,
                               local_object_prop_fields.begin (),
                               local_object_prop_fields.end ());
  m_saveobj_prop_fields.insert (m_saveobj_prop_fields.begin () + saveobj_prop_fields_pos,
                                local_saveobj_prop_fields.begin (),
                                local_saveobj_prop_fields.end ());
  m_dynamic_prop_refs.insert (m_dynamic_prop_refs.end (),
                              local_dynamic_prop_refs.begin (),
                              local_dynamic_prop_refs.end ());
}

uint32_t
subsystem_handler::continue_subsystem (const octave_value& subsys)
{
  if (! read_mat_subsystem (subsys, false))
    error ("save: unable to read subsystem data of the MAT-file to append to");

  // The tables as read start with the entries of class 0 and object 0,
  // which create_filewrapper_metadata writes itself.
  auto drop_front = [] (std::vector<uint32_t>& v, std::size_t n)
    {
      v.erase (v.begin (), v.begin () + std::min (n, v.size ()));
    };

  drop_front (m_class_name_refs, 4);
  if (! m_saveobj_prop_fields.empty ())
    drop_front (m_saveobj_prop_fields, 2);
  drop_front (m_object_id_refs, 6);
  if (! m_object_prop_fields.empty ())
    drop_front (m_object_prop_fields, 2);
  drop_front (m_dynamic_prop_refs, 2);

  // Objects saved next continue the numbering of classes and objects.
  m_class_id_counter = m_class_name_refs.size () / 4;

  uint32_t num_objects = m_object_id_refs.size () / 6;
  for (uint32_t i = 0; i < num_objects; i++)
    {
      m_saveobj_object_counter = std::max (m_saveobj_object_counter,
                                           m_object_id_refs[6*i + 3]);
      m_normal_object_counter = std::max (m_normal_object_counter,
                                          m_object_id_refs[6*i + 4]);
    }

  return num_objects;
}

//! The struct a MAT-file stores @p obj, members of an enumeration class, as
//! (see load_mcos_enum).  With @p record false, only its layout, for the
//! length of the element: every ID and index 0, the subsystem unchanged.
//! With @p record true, the class and the member names are recorded in the
//! subsystem, and for a class derived from a built-in class an object of the
//! class per member, holding its value in the property BUILTIN.Data, as
//! Matlab does.  That object is shared by every occurrence of the member in
//! the file.

octave_scalar_map
subsystem_handler::mcos_enum_metadata (const octave_value& obj, bool record)
{
  cdef_object co = obj.classdef_object_value ()->get_object ();
  cdef_class cls = co.get_class ();

  Array<cdef_object> elems
    = (co.is_array () ? co.array_value ()
                      : Array<cdef_object> (dim_vector (1, 1), co));

  // The distinct members, in their first occurrence, and the index of each
  // element's member among them, starting at 0.

  std::vector<cdef_object> distinct;
  uint32NDArray value_indices (elems.dims ());

  for (octave_idx_type i = 0; i < elems.numel (); i++)
    {
      const cdef_object& elem = elems.xelem (i);

      auto it = std::ranges::find_if (distinct, [&elem] (const cdef_object& m)
                                      { return m.is (elem); });

      if (it == distinct.end ())
        {
          distinct.push_back (elem);
          it = distinct.end () - 1;
        }

      value_indices.xelem (i) = it - distinct.begin ();
    }

  octave_idx_type k = distinct.size ();
  const std::string& builtin = cls.builtin_base ();

  uint32_t class_id = 0;
  uint32_t builtin_id = 0;

  if (record)
    {
      m_has_enum_metadata = true;

      auto [namespace_name, class_name] = parse_class_name (obj.class_name ());
      class_id = get_or_create_class_id (namespace_name, class_name);

      if (! builtin.empty ())
        builtin_id = get_or_create_class_id ("", builtin);
    }

  uint32NDArray value_names (dim_vector (k, 1), octave_uint32 (0));
  Cell values (dim_vector (builtin.empty () ? 0 : k, 1));

  load_save_system& lss = __get_load_save_system__ ();
  std::vector<std::tuple<octave_map, uint32_t, bool>> value_objects;
  std::vector<bool> is_new;

  for (octave_idx_type j = 0; j < k; j++)
    {
      const cdef_object& member = distinct[j];
      uint32_t obj_id = 0;

      if (record)
        {
          value_names(j) = get_name_index (member.enum_member_name ());

          if (! builtin.empty ())
            {
              bool new_entry = false;
              obj_id = lss.get_mcos_object_cache_id (member.get_rep (),
                                                     new_entry);

              octave_map props (dim_vector (1, 1));
              props.setfield (builtin + ".Data",
                              Cell (member.builtin_value ()));

              value_objects.push_back ({props, obj_id, false});
              is_new.push_back (new_entry);
            }
        }

      if (! builtin.empty ())
        values(j) = create_metadata_array (dim_vector (1, 1), {obj_id},
                                           class_id);
    }

  if (! value_objects.empty ())
    process_object_properties (value_objects, is_new, class_id);

  octave_scalar_map md;

  md.assign ("EnumerationInstanceTag", octave_uint32 (MCOS_MAGIC_NUMBER));
  md.assign ("ClassName", octave_uint32 (class_id));
  md.assign ("ValueNames", value_names);
  md.assign ("Values", values);
  md.assign ("ValueIndices", value_indices);
  md.assign ("BuiltinClassName", octave_uint32 (builtin_id));

  return md;
}

uint32NDArray
subsystem_handler::set_mcos_object_metadata (const octave_value& obj)
{
  std::string full_class_name = obj.class_name ();
  auto [namespace_name, class_name] = parse_class_name (full_class_name);

  uint32_t current_class_id = get_or_create_class_id (namespace_name, class_name);

  std::vector<bool> is_new (obj.numel ());
  std::vector<std::tuple<octave_map, uint32_t, bool>> saveobj_data;

  if (obj.type_id () == octave_oncleanup::static_type_id ())
    {
      // Like Matlab, save an onCleanup object without properties.  Its task
      // is not saved.  Copies of one onCleanup object share one object ID.
      warning ("save: saving an onCleanup object does not preserve its cleanup task");

      load_save_system& lss = __get_load_save_system__ ();
      bool is_new_elem;
      uint32_t obj_id
        = lss.get_mcos_object_cache_id (obj.internal_rep (), is_new_elem);
      is_new[0] = is_new_elem;
      saveobj_data.emplace_back (octave_map (dim_vector (1, 1)), obj_id, false);
    }
  else
    saveobj_data = obj.classdef_object_value ()->saveobj (is_new);

  dim_vector obj_dims = obj.dims ();
  std::vector<uint32_t> actual_object_ids;
  actual_object_ids.reserve (obj_dims.numel ());

  for (const auto& obj_tuple : saveobj_data)
    {
      uint32_t obj_id = std::get<uint32_t> (obj_tuple);
      actual_object_ids.push_back (obj_id);
    }


  process_object_properties (saveobj_data, is_new, current_class_id);

  return create_metadata_array (obj_dims, actual_object_ids, current_class_id);
}

uint8NDArray
subsystem_handler::create_filewrapper_metadata ()
{
  // helper to write data for object ID = 0
  // Note: MATLAB has values for some kind of placeholder object with ID = 0
  auto write_object_id_0 = [](uint8_t*& ptr, int count) -> void
    {
      uint32_t zero = 0;
      for (int i = 0; i < count; i++)
        {
          std::memcpy (ptr, &zero, 4);
          ptr += 4;
        }
    };

  // calculate region offsets
  size_t current_offset = 40;  // start after header (version + m_num_names + 8 offsets)

  for (octave_idx_type i = 0; i < m_prop_class_names.numel (); i++)
    current_offset += m_prop_class_names[i].length () + 1;  // +1 for null terminator

  // padding
  size_t padding_length = 0;
  if (current_offset % 8 != 0)
    {
      padding_length = 8 - (current_offset % 8);
      current_offset += padding_length;
    }

  m_region_offsets[0] = current_offset;  // class_name metadata

  current_offset += (m_class_name_refs.size () + 4) * 4;
  m_region_offsets[1] = current_offset;  // saveobj prop metadata

  current_offset += m_saveobj_prop_fields.size () * 4;
  if (m_saveobj_prop_fields.size () > 0)
    current_offset += 8;
  m_region_offsets[2] = current_offset;  // object id metadata

  current_offset += (m_object_id_refs.size () + 6) * 4;
  m_region_offsets[3] = current_offset;  // object prop metadata

  current_offset += m_object_prop_fields.size () * 4;
  if (m_object_prop_fields.size () > 0)
    current_offset += 8;
  m_region_offsets[4] = current_offset;  // dynamicprop metadata

  // Offsets 5-7: Unknown purposes
  current_offset += m_dynamic_prop_refs.size () * 4;
  current_offset += 8;
  m_region_offsets[5] = current_offset;
  m_region_offsets[6] = current_offset;
  current_offset += 8;
  m_region_offsets[7] = current_offset;  // end of metadata

  uint32_t& metadata_size = m_region_offsets[7];

  // metadata format:
  // version, m_num_names, region offsets, names
  // class name metadata, saveobj prop metadata
  // object id metadata, obj prop metadata
  // dynamicprop metadata + unknowns
  uint8NDArray metadata (dim_vector (metadata_size, 1));
  uint8_t* metadata_ptr = reinterpret_cast<uint8_t*> (metadata.rwdata ());

  uint32_t version = m_filewrapper_version;
  std::memcpy (metadata_ptr, &version, 4);
  metadata_ptr += 4;

  std::memcpy (metadata_ptr, &m_num_names, 4);
  metadata_ptr += 4;

  for (int i = 0; i < 8; i++)
    {
      uint32_t offset_value = static_cast<uint32_t> (m_region_offsets[i]);
      std::memcpy (metadata_ptr, &offset_value, 4);
      metadata_ptr += 4;
    }

  for (octave_idx_type i = 0; i < m_prop_class_names.numel (); i++)
    {
      const std::string& name = m_prop_class_names[i];
      std::memcpy (metadata_ptr, name.c_str (), name.length ());
      metadata_ptr += name.length ();
      *metadata_ptr++ = 0;  // null terminator
    }
  for (size_t i = 0; i < padding_length; i++)
    *metadata_ptr++ = 0;  // padding

  write_object_id_0 (metadata_ptr, 4);
  for (size_t i = 0; i < m_class_name_refs.size (); i++)
    {
      uint32_t value = m_class_name_refs[i];
      std::memcpy (metadata_ptr, &value, 4);
      metadata_ptr += 4;
    }

  if (m_saveobj_prop_fields.size () > 0)
    write_object_id_0 (metadata_ptr, 2);  // slot 0 padding
  for (size_t i = 0; i < m_saveobj_prop_fields.size (); i++)
    {
      uint32_t value = m_saveobj_prop_fields[i];
      std::memcpy (metadata_ptr, &value, 4);
      metadata_ptr += 4;
    }

  write_object_id_0 (metadata_ptr, 6);  // slot 0 padding
  for (size_t i = 0; i < m_object_id_refs.size (); i++)
    {
      uint32_t value = m_object_id_refs[i];
      std::memcpy (metadata_ptr, &value, 4);
      metadata_ptr += 4;
    }

  if (m_object_prop_fields.size () > 0)
    write_object_id_0 (metadata_ptr, 2);  // slot 0 padding
  for (size_t i = 0; i < m_object_prop_fields.size (); i++)
    {
      uint32_t value = m_object_prop_fields[i];
      std::memcpy (metadata_ptr, &value, 4);
      metadata_ptr += 4;
    }

  write_object_id_0 (metadata_ptr, 2);  // slot 0 padding
  for (size_t i = 0; i < m_dynamic_prop_refs.size (); i++)
    {
      uint32_t value = m_dynamic_prop_refs[i];
      std::memcpy (metadata_ptr, &value, 4);
      metadata_ptr += 4;
    }

  // write 8 bytes of zeros for region_offset[6]
  for (int i = 0; i < 8; i++)
    *metadata_ptr++ = 0;

  return metadata;
}

void
subsystem_handler::serialize_to_cell_array ()
{
  if (! m_class_id_counter)
    return;

  // Octave writes only the subsystem data of classdef objects.
  if (m_type_java.is_defined () || m_type_handle.is_defined ())
    error ("save: unable to add classdef objects to a MAT-file that holds "
           "Java or handle data");

  // create cell array with size = m_fwrap_prop_vals.size () + 2 + 3
  // (for the additional cells)
  octave_idx_type cell_size = m_fwrap_prop_vals.size () + 5;
  Cell result (dim_vector (cell_size, 1));

  result(0) = create_filewrapper_metadata ();
  result(1) = octave_value (Matrix ());  // empty matrix for some reason

  // set remaining cells to property values
  for (size_t i = 0; i < m_fwrap_prop_vals.size (); i++)
    result(i + 2) = m_fwrap_prop_vals[i];

  // unknown cells
  // These contain some class-level metadata
  // typically a cell array of empty 1x0 structs for each class ID
  // The values of the classes of a MAT-file that save -append adds to are
  // kept.
  octave_idx_type base_idx = m_fwrap_prop_vals.size () + 2;
  octave_idx_type num_class_ids = m_class_id_counter + 1;
  octave_value empty_struct = octave_value (octave_map (dim_vector (1, 0)));

  Cell u3_structs (dim_vector (num_class_ids, 1));
  for (octave_idx_type i = 0; i < num_class_ids; i++)
    u3_structs(i) = (i < m_fwrap_class_structs.numel ()
                     ? m_fwrap_class_structs(i) : empty_struct);
  result(base_idx) = octave_value (u3_structs);

  int32NDArray u2_zeros (dim_vector (num_class_ids, 1));
  for (octave_idx_type i = 0; i < num_class_ids; i++)
    u2_zeros(i) = (i < m_fwrap_class_ints.numel ()
                   ? m_fwrap_class_ints(i) : octave_int32 (0));
  result(base_idx + 1) = octave_value (u2_zeros);

  // contains default values - not separately tagged in Octave
  Cell default_vals (dim_vector (num_class_ids, 1));
  for (octave_idx_type i = 0; i < num_class_ids; i++)
    default_vals(i) = (i < m_fwrap_default_vals.numel ()
                       ? m_fwrap_default_vals(i) : empty_struct);
  m_fwrap_default_vals = default_vals;
  result(base_idx + 2) = octave_value (m_fwrap_default_vals);

  // storing only because save -> save_mat5_element_length which needs the
  // actual contents to write nbytes
  m_serialized_data = result;
}

OCTAVE_END_NAMESPACE(octave)
