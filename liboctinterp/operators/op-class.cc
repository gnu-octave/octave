////////////////////////////////////////////////////////////////////////
//
// Copyright (C) 2007-2026 The Octave Project Developers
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

//! @file op-class.cc
//! Unary and binary operators for classdef and old style classes.

#if defined (HAVE_CONFIG_H)
#  include "config.h"
#endif

#include "oct-time.h"

#include "cdef-utils.h"
#include "errwarn.h"
#include "interpreter-private.h"
#include "interpreter.h"
#include "load-path.h"
#include "ovl.h"
#include "ov.h"
#include "ov-class.h"
#include "ov-classdef.h"
#include "ov-typeinfo.h"
#include "ops.h"
#include "symtab.h"

OCTAVE_BEGIN_NAMESPACE(octave)

//! Default unary class operator.
//!
//! @param a operand
//! @param op operator
//! @param opname operator name
//! @param nargout number of output arguments requested from a class method

static octave_value_list
oct_unop_default (const octave_value& a, octave_value::unary_op op,
                  const std::string& opname, int nargout)
{
  std::string class_name = a.class_name ();

  octave::interpreter& interp = octave::__get_interpreter__ ();

  octave::symbol_table& symtab = interp.get_symbol_table ();

  octave_value meth = symtab.find_method (opname, class_name);

  if (meth.is_defined ())
    {
      // Call overloaded unary class operator.
      return interp.feval (meth.function_value (), ovl (a), nargout);
    }

  // Matlab compatibility: If (conjugate) transpose is not overloaded and
  // the number of dimensions is maximal two, just transpose the array of
  // that class.

  if ((opname == "transpose") || (opname == "ctranspose"))
    {
      if (a.ndims () > 2)
        error ("%s not defined for N-D objects of %s class", opname.c_str (),
               class_name.c_str ());

      if (a.is_classdef_object ())
        {
          auto result_obj = a.classdef_object_value ()->get_object_ref ().transpose ();
          return ovl (octave_value (new octave_classdef (result_obj)));
        }
      else
        {
          OCTAVE_CAST_BASE_VALUE (const octave_class&, v, a.get_rep ());

          return ovl (octave_value (v.map_value ().transpose (),
                                    v.class_name (),
                                    v.parent_class_name_list ()));
        }
    }

  // A member of an enumeration class derived from a built-in class, which
  // does not define the operator, behaves as its value.

  octave_value val = builtin_value_or_self (a);

  if (! val.isobject ())
    return ovl (unary_op (op, val));

  error ("%s method not defined for %s class", opname.c_str (),
         class_name.c_str ());
}

//! Helper macro to define unary class operators.

#define DEF_CLASS_UNOP(opname, op)                                   \
  static octave_value_list                                           \
  oct_unop_ ## opname (const octave_value& a, int nargout)           \
  {                                                                  \
    return oct_unop_default (a, octave_value::op, #opname, nargout); \
  }

DEF_CLASS_UNOP (not, op_not)                // !a or ~a
DEF_CLASS_UNOP (uplus, op_uplus)            // +a
DEF_CLASS_UNOP (uminus, op_uminus)          // -a
DEF_CLASS_UNOP (transpose, op_transpose)    //  a.'
DEF_CLASS_UNOP (ctranspose, op_hermitian)   //  a'
#undef DEF_CLASS_UNOP

//! Default binary class operator.
//!
//! @param a1 first  operand
//! @param a2 second operand
//! @param opname operator name
//! @param nargout number of output arguments requested from a class method
//!
//! The operator precedence is as follows:
//!
//! 1.   If exactly one of the operands is a user defined class object, then
//!      the class method of that operand is invoked.
//!
//! 2.   If both operands are user defined class objects, then
//! 2.1  The superior class method is invoked.
//! 2.2  The leftmost class method is invoked if both classes are the same
//!      or their precedence is not defined by superiorto/inferiorto.
//!
//! 3.   Without such a method, a member of an enumeration class derived
//!      from a built-in class behaves as its value.

static octave_value_list
oct_binop_default (const octave_value& a1, const octave_value& a2,
                   octave_value::binary_op op, const std::string& opname,
                   int nargout)
{
  octave::interpreter& interp = octave::__get_interpreter__ ();

  octave::symbol_table& symtab = interp.get_symbol_table ();

  // Dispatch to first (leftmost) operand by default.
  std::string dispatch_type = a1.class_name ();

  // Determine, if second operand takes precedence (see rules above).
  if (! a1.isobject ()
      || (a1.isobject () && a2.isobject ()
          && symtab.is_superiorto (a2.class_name (), dispatch_type)))
    dispatch_type = a2.class_name ();

  octave_value meth = symtab.find_method (opname, dispatch_type);

  if (meth.is_undefined ())
    {
      octave_value v1 = builtin_value_or_self (a1);
      octave_value v2 = builtin_value_or_self (a2);

      if (! v1.isobject () && ! v2.isobject ())
        return ovl (binary_op (op, v1, v2));

      error ("%s method not defined for %s class", opname.c_str (),
             dispatch_type.c_str ());
    }

  return interp.feval (meth.function_value (), ovl (a1, a2), nargout);
}

//! Helper macro to define binary class operators.

#define DEF_CLASS_BINOP(opname, op)                                         \
  static octave_value_list                                                  \
  oct_binop_ ## opname (const octave_value& a1, const octave_value& a2,     \
                        int nargout)                                        \
  {                                                                         \
    return oct_binop_default (a1, a2, octave_value::op, #opname, nargout);  \
  }

DEF_CLASS_BINOP (plus, op_add)         // a1 + a2
DEF_CLASS_BINOP (minus, op_sub)        // a1 - a2
DEF_CLASS_BINOP (mtimes, op_mul)       // a1 * a2
DEF_CLASS_BINOP (mrdivide, op_div)     // a1 / a2
DEF_CLASS_BINOP (mpower, op_pow)       // a1 ^ a2
DEF_CLASS_BINOP (mldivide, op_ldiv)    // a1 \ a2
DEF_CLASS_BINOP (lt, op_lt)            // a1 <  a2
DEF_CLASS_BINOP (le, op_le)            // a1 <= a2
DEF_CLASS_BINOP (eq, op_eq)            // a1 == a2
DEF_CLASS_BINOP (ge, op_ge)            // a1 >= a2
DEF_CLASS_BINOP (gt, op_gt)            // a1 >  a2
DEF_CLASS_BINOP (ne, op_ne)            // a1 ~= a2 or a1 != a2
DEF_CLASS_BINOP (times, op_el_mul)     // a1 .* a2
DEF_CLASS_BINOP (rdivide, op_el_div)   // a1 ./ a2
DEF_CLASS_BINOP (power, op_el_pow)     // a1 .^ a2
DEF_CLASS_BINOP (ldivide, op_el_ldiv)  // a1 .\ a2
DEF_CLASS_BINOP (and, op_el_and)       // a1 & a2
DEF_CLASS_BINOP (or, op_el_or)         // a1 | a2
#undef DEF_CLASS_BINOP

void
install_class_ops (octave::type_info& ti)
{
  ti.install_unary_class_op (octave_value::op_not,       oct_unop_not);
  ti.install_unary_class_op (octave_value::op_uplus,     oct_unop_uplus);
  ti.install_unary_class_op (octave_value::op_uminus,    oct_unop_uminus);
  ti.install_unary_class_op (octave_value::op_transpose, oct_unop_transpose);
  ti.install_unary_class_op (octave_value::op_hermitian, oct_unop_ctranspose);

  ti.install_binary_class_op (octave_value::op_add,     oct_binop_plus);
  ti.install_binary_class_op (octave_value::op_sub,     oct_binop_minus);
  ti.install_binary_class_op (octave_value::op_mul,     oct_binop_mtimes);
  ti.install_binary_class_op (octave_value::op_div,     oct_binop_mrdivide);
  ti.install_binary_class_op (octave_value::op_pow,     oct_binop_mpower);
  ti.install_binary_class_op (octave_value::op_ldiv,    oct_binop_mldivide);
  ti.install_binary_class_op (octave_value::op_lt,      oct_binop_lt);
  ti.install_binary_class_op (octave_value::op_le,      oct_binop_le);
  ti.install_binary_class_op (octave_value::op_eq,      oct_binop_eq);
  ti.install_binary_class_op (octave_value::op_ge,      oct_binop_ge);
  ti.install_binary_class_op (octave_value::op_gt,      oct_binop_gt);
  ti.install_binary_class_op (octave_value::op_ne,      oct_binop_ne);
  ti.install_binary_class_op (octave_value::op_el_mul,  oct_binop_times);
  ti.install_binary_class_op (octave_value::op_el_div,  oct_binop_rdivide);
  ti.install_binary_class_op (octave_value::op_el_pow,  oct_binop_power);
  ti.install_binary_class_op (octave_value::op_el_ldiv, oct_binop_ldivide);
  ti.install_binary_class_op (octave_value::op_el_and,  oct_binop_and);
  ti.install_binary_class_op (octave_value::op_el_or,   oct_binop_or);
}

OCTAVE_END_NAMESPACE(octave)
