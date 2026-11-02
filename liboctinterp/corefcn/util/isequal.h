////////////////////////////////////////////////////////////////////////
//
// Copyright (C) 2026 The Octave Project Developers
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

#if ! defined (octave_isequal_h)
#define octave_isequal_h 1

#include "octave-config.h"

class octave_value;
class octave_value_list;

OCTAVE_BEGIN_NAMESPACE(octave)

//! Implement the shared argument handling for @c isequal and @c isequaln.
//!
//! The arguments must pass the common class and dimension checks before the
//! first value is compared with each remaining value.  Containers and objects
//! compare corresponding elements of all values together, so overloaded
//! methods of nested objects receive every corresponding value.  Recursive
//! comparisons use the evaluator's configured @c max_stack_depth (also
//! available as @c max_recursion_depth) as a limit of their own.
//!
//! @param args The values to compare; at least two are required.
//! @param nan_equal Whether corresponding NaN values compare equal.
//! @return A logical scalar containing the comparison result.

octave_value do_isequal (const octave_value_list& args, bool nan_equal);

OCTAVE_END_NAMESPACE(octave)

#endif
