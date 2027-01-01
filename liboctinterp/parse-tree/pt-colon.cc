////////////////////////////////////////////////////////////////////////
//
// Copyright (C) 1996-2026 The Octave Project Developers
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

#include "interpreter.h"
#include "parse.h"
#include "pt-colon.h"
#include "pt-eval.h"

OCTAVE_BEGIN_NAMESPACE(octave)

// Colon expressions.

tree_expression *
tree_colon_expression::dup (symbol_scope& scope) const
{
  tree_colon_expression *new_ce
    = new tree_colon_expression (m_base ? m_base->dup (scope) : nullptr,
                                 m_colon_1_tok,
                                 m_increment ? m_increment->dup (scope) : nullptr,
                                 m_colon_2_tok,
                                 m_limit ? m_limit->dup (scope) : nullptr);

  new_ce->copy_base (*this);

  return new_ce;
}

octave_value
tree_colon_expression::evaluate (tree_evaluator& tw, int nargout)
{
  octave_value val;

  if (! m_base || ! m_limit)
    return val;

  octave_value ov_base;
  octave_value ov_increment;
  octave_value ov_limit;

  if (m_increment)
    {
      ov_base = m_base->evaluate (tw);
      ov_increment = m_increment->evaluate (tw);
      ov_limit = m_limit->evaluate (tw);
    }
  else
    {
      ov_base = m_base->evaluate (tw);
      ov_limit = m_limit->evaluate (tw);
    }

  if (ov_base.isobject () || ov_increment.isobject () || ov_limit.isobject ())
    return colon_op (ov_base, ov_increment, ov_limit, is_for_cmd_expr (),
                     nargout).first_or_nil_ov ();

  return colon_op (ov_base, ov_increment, ov_limit, is_for_cmd_expr ());
}

octave_value_list
tree_colon_expression::evaluate_n (tree_evaluator& tw, int nargout)
{
  if (! m_base || ! m_limit)
    return ovl (octave_value ());

  octave_value ov_base;
  octave_value ov_increment;
  octave_value ov_limit;

  // The outputs wanted from the operator are not those of its operands.

  {
    unwind_action act ([&tw] (const std::list<octave_lvalue> *lvl)
    {
      tw.set_lvalue_list (lvl);
    }, tw.lvalue_list ());
    tw.set_lvalue_list (nullptr);

    ov_base = m_base->evaluate (tw);

    if (m_increment)
      ov_increment = m_increment->evaluate (tw);

    ov_limit = m_limit->evaluate (tw);
  }

  return colon_op (ov_base, ov_increment, ov_limit, is_for_cmd_expr (),
                   nargout);
}

OCTAVE_END_NAMESPACE(octave)
