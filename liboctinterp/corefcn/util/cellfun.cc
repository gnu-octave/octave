////////////////////////////////////////////////////////////////////////
//
// Copyright (C) 2005-2026 The Octave Project Developers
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

#include <list>
#include <string>

#include "mappers.h"
#include "oct-locbuf.h"
#include "oct-string.h"

#include "Cell.h"
#include "oct-map.h"
#include "defun.h"
#include "interpreter-private.h"
#include "interpreter.h"
#include "variables.h"
#include "unwind-prot.h"
#include "errwarn.h"
#include "utils.h"

#include "ov-bool.h"
#include "ov-class.h"
#include "ov-colon.h"
#include "ov-complex.h"
#include "ov-float.h"
#include "ov-flt-complex.h"
#include "ov-int16.h"
#include "ov-int32.h"
#include "ov-int64.h"
#include "ov-int8.h"
#include "ov-scalar.h"
#include "ov-uint16.h"
#include "ov-uint32.h"
#include "ov-uint64.h"
#include "ov-uint8.h"

#include "ov-fcn-handle.h"

OCTAVE_BEGIN_NAMESPACE(octave)

static octave_value_list
fcn_eval (interpreter& interp, const octave_idx_type count,
          octave_idx_type nargout, const octave_value_list& inputlist,
          const octave_value& fcn, octave_fcn_handle *fh,
          const octave_value& error_handler)
{
  octave_value_list retval;

  bool execution_error = false;

  try
    {
      // FH is set when FCN is a function handle.  Calling it directly
      // avoids the argument list copy and the subsref dispatch that
      // interpreter::feval would go through to arrive at the same place.

      retval = (fh ? fh->call (nargout, inputlist)
                   : interp.feval (fcn, inputlist, nargout));
    }
  catch (const execution_exception& ee)
    {
      if (error_handler.is_defined ())
        {
          error_system& es = interp.get_error_system ();

          es.save_exception (ee);
          interp.recover_from_exception ();

          execution_error = true;
        }
      else
        throw;
    }

  if (execution_error)
    {
      // ErrorHandler exists or this code would not have been reached.
      // Call ErrorHandler() to create substitute output.
      error_system& es = interp.get_error_system ();

      octave_scalar_map msg;
      msg.assign ("identifier", es.last_error_id ());
      msg.assign ("message", es.last_error_message ());
      msg.assign ("index",
                  static_cast<double> (count
                                       + static_cast<octave_idx_type> (1)));

      octave_value_list errlist = inputlist;
      errlist.prepend (msg);

      retval = interp.feval (error_handler, errlist, nargout);
    }

  return retval;
}

static octave_value_list
try_cellfun_accelfcns (const octave_value_list& args, const int nargin)
{
  octave_value_list retval;

  std::string fcn_name = args(0).string_value ();

  const Cell f_arg = args(1).cell_value ();

  octave_idx_type nel = f_arg.numel ();

  if (fcn_name == "isempty")
    {
      if (nargin > 2)
        error_with_id ("Octave:invalid-input-arg",
                       "cellfun: accelerated function must be called with only one argument");
      boolNDArray result (f_arg.dims ());
      for (octave_idx_type count = 0; count < nel; count++)
        result(count) = f_arg.xelem (count).isempty ();
      retval(0) = result;
    }
  else if (fcn_name == "islogical")
    {
      if (nargin > 2)
        error_with_id ("Octave:invalid-input-arg",
                       "cellfun: accelerated function must be called with only one argument");
      boolNDArray result (f_arg.dims ());
      for (octave_idx_type count= 0; count < nel; count++)
        result(count) = f_arg.xelem (count).islogical ();
      retval(0) = result;
    }
  else if (fcn_name == "isnumeric")
    {
      if (nargin > 2)
        error_with_id ("Octave:invalid-input-arg",
                       "cellfun: accelerated function must be called with only one argument");
      boolNDArray result (f_arg.dims ());
      for (octave_idx_type count= 0; count < nel; count++)
        result(count) = f_arg.xelem (count).isnumeric ();
      retval(0) = result;
    }
  else if (fcn_name == "isreal")
    {
      if (nargin > 2)
        error_with_id ("Octave:invalid-input-arg",
                       "cellfun: accelerated function must be called with only one argument");
      boolNDArray result (f_arg.dims ());
      for (octave_idx_type count= 0; count < nel; count++)
        result(count) = f_arg.xelem (count).isreal ();
      retval(0) = result;
    }
  else if (fcn_name == "length")
    {
      if (nargin > 2)
        error_with_id ("Octave:invalid-input-arg",
                       "cellfun: accelerated function must be called with only one argument");
      NDArray result (f_arg.dims ());
      for (octave_idx_type count= 0; count < nel; count++)
        result(count) = static_cast<double> (f_arg.xelem (count).length ());
      retval(0) = result;
    }
  else if (fcn_name == "ndims")
    {
      if (nargin > 2)
        error_with_id ("Octave:invalid-input-arg",
                       "cellfun: accelerated function must be called with only one argument");
      NDArray result (f_arg.dims ());
      for (octave_idx_type count = 0; count < nel; count++)
        result(count) = static_cast<double> (f_arg.xelem (count).ndims ());
      retval(0) = result;
    }
  else if (fcn_name == "numel" || fcn_name == "prodofsize")
    {
      if (nargin > 2)
        error_with_id ("Octave:invalid-input-arg",
                       "cellfun: accelerated function must be called with only one argument");
      NDArray result (f_arg.dims ());
      for (octave_idx_type count = 0; count < nel; count++)
        result(count) = static_cast<double> (f_arg.xelem (count).numel ());
      retval(0) = result;
    }
  else if (fcn_name == "size")
    {
      if (nargin != 3)
        error_with_id ("Octave:invalid-input-arg",
                       "cellfun: accelerated function 'size' must be called with exactly two arguments");

      int d = args(2).strict_int_value () - 1;

      if (d < 0)
        error_with_id ("Octave:invalid-input-arg",
                       "cellfun: K must be a positive integer");

      NDArray result (f_arg.dims ());

      for (octave_idx_type count = 0; count < nel; count++)
        {
          const dim_vector& dv = f_arg.xelem (count).dims ();
          if (d < dv.ndims ())
            result(count) = static_cast<double> (dv(d));
          else
            result(count) = 1.0;
        }

      retval(0) = result;
    }
  else if (fcn_name == "isclass")
    {
      if (nargin != 3)
        error_with_id ("Octave:invalid-input-arg",
                       "cellfun: accelerated function 'isclass' must be called with exactly two arguments");

      std::string class_name = args(2).xstring_value ("cellfun: CLASS argument to 'isclass' must be a string");
      boolNDArray result (f_arg.dims ());
      for (octave_idx_type count = 0; count < nel; count++)
        result(count) = (f_arg.xelem (count).class_name () == class_name);

      retval(0) = result;
    }

  return retval;
}

static void
parse_options (symbol_table& symtab, const octave_value_list& args,
               int& nargin, bool& uniform_output, octave_value& error_handler)
{
  while (nargin > 3 && args(nargin-2).is_string ())
    {
      std::string arg = args(nargin-2).string_value ();

      std::size_t compare_len = std::max (arg.length (),
                                          static_cast<std::size_t> (2));

      if (string::strncmpi (arg, "uniformoutput", compare_len))
        uniform_output = args(nargin-1).xbool_value ("cellfun: UniformOutput value must be boolean");
      else if (string::strncmpi (arg, "errorhandler", compare_len))
        {
          if (args(nargin-1).is_function_handle ()
              || args(nargin-1).is_inline_function ())
            {
              error_handler = args(nargin-1);
            }
          else if (args(nargin-1).is_string ())
            {
              std::string err_name = args(nargin-1).string_value ();

              error_handler = symtab.find_function (err_name);

              if (error_handler.is_undefined ())
                error_with_id ("Octave:invalid-input-arg",
                               "cellfun: invalid function NAME: %s",
                               err_name.c_str ());
            }
          else
            error_with_id ("Octave:invalid-input-arg",
                           "cellfun: invalid value for 'ErrorHandler' function");
        }
      else
        error_with_id ("Octave:invalid-input-arg",
                       "cellfun: unrecognized parameter %s", arg.c_str ());

      nargin -= 2;
    }

  nargin -= 1;
}

DEFMETHOD (cellfun, interp, args, nargout,
           doc: /* -*- texinfo -*-
@deftypefn  {} {@var{A} =} cellfun (@@@var{fcn}, @var{C})
@deftypefnx {} {@var{A} =} cellfun ("@var{fcn}", @var{C})
@deftypefnx {} {@var{A} =} cellfun (@var{fcn}, @var{C})
@deftypefnx {} {@var{A} =} cellfun (@var{fcn}, @var{C1}, @var{C2}, @dots{})
@deftypefnx {} {[@var{A1}, @var{A2}, @dots{}] =} cellfun (@dots{})
@deftypefnx {} {@var{A} =} cellfun (@dots{}, "UniformOutput", @var{val})
@deftypefnx {} {@var{A} =} cellfun (@dots{}, "ErrorHandler", @var{errfcn})
@deftypefnx {} {@var{A} =} cellfun ('isempty', @var{C})
@deftypefnx {} {@var{A} =} cellfun ('islogical', @var{C})
@deftypefnx {} {@var{A} =} cellfun ('isnumeric', @var{C})
@deftypefnx {} {@var{A} =} cellfun ('isreal', @var{C})
@deftypefnx {} {@var{A} =} cellfun ('length', @var{C})
@deftypefnx {} {@var{A} =} cellfun ('numel', @var{C})
@deftypefnx {} {@var{A} =} cellfun ('prodofsize', @var{C})
@deftypefnx {} {@var{A} =} cellfun ('size', @var{C}, @var{dim})
@deftypefnx {} {@var{A} =} cellfun ('isclass', @var{C}, @var{class})

Evaluate the function @var{fcn} on the elements of the cell array @var{C}.

@code{cellfun} accepts an arbitrary function @var{fcn} given as a name in a
character string, as a function handle, or as an inline function.  Specifying
@var{fcn} with a character string is preferred as the performance is ~3X better
for builtin functions and equivalent for m-files.

@code{cellfun} has a limited number of functions which have been
specially-coded for high-performance (~8X faster than a function handle).
These functions are only used if the function is specified by name as a string,
and only the simplest calling form---@w{@code{cellfun ('@var{fcn}'),
@var{C})}}---without options is supported.  If you need access to an
overloaded version of a function, such as @code{numel} for a particular
@code{classdef} file, then you cannot use the accelerated function name and
must use a function handle instead, e.g., @code{@@numel}.

The high-performance functions are

@table @asis
@item @qcode{'isempty'}
Return true for empty elements.

@item @qcode{'islogical'}
Return true for logical elements.

@item @qcode{'isnumeric'}
Return true for numeric elements.

@item @qcode{'isreal'}
Return true for real elements.

@item @qcode{'length'}
Return a vector of the lengths of cell elements.

@item @qcode{'ndims'}
Return the number of dimensions of each element.

@item  @qcode{'numel'}
@itemx @qcode{'prodofsize'}
Return the number of elements contained within each cell element.  The
number is the product of the dimensions of the object of each cell element.

@item @qcode{'size'}
Return the size along dimension @var{dim}.

@item @qcode{'isclass'}
Return true for elements which are of type @var{class}.
@end table

Elements in @var{C} are passed to the function individually and the result of
each function invocation is collected in the output.  The function can take
more than one argument with the inputs arguments given by @var{C1}, @var{C2},
etc.  Input arguments that are singleton (1x1) cells will be automatically
expanded to the size of the other arguments.  For example:

@example
@group
cellfun ("atan2", @{1, 0@}, @{0, 1@})
     @xresult{} [ 1.5708        0 ]
@end group
@end example

The number of output arguments of @code{cellfun} matches the number of output
arguments of the function and can be greater than one.  When there are multiple
outputs of the function they will be collected into the output arguments of
@code{cellfun} like this:

@example
@group
function [a, b] = twoouts (x)
  a = x;
  b = x*x;
endfunction
[aa, bb] = cellfun (@@twoouts, @{1, 2, 3@})
     @xresult{}
        aa =
           1  2  3
        bb =
           1  4  9
@end group
@end example

Note that, by default, the output argument(s) are arrays of the same size as
the input arguments.

If the parameter @qcode{"UniformOutput"} is set to true (the default), then the
function must return scalars which will be concatenated into the return
array(s).  If @qcode{"UniformOutput"} is false, the outputs are concatenated
into a cell array (or cell arrays).  For example:

@example
@group
cellfun ("lower", @{"Foo", "Bar", "FooBar"@},
         "UniformOutput", false)
@xresult{} @{ "foo", "bar", "foobar" @}
@end group
@end example

The parameter @qcode{"ErrorHandler"} specifies a function @var{errfcn} to call
if @var{fcn} generates an error.  The form of the function is

@example
function [@dots{}] = errfcn (@var{s}, @dots{})
@end example

@noindent
where there is an additional input argument to @var{errfcn} relative to
@var{fcn}, given by @var{s}.  This is a structure with the elements
@qcode{"identifier"}, @qcode{"message"}, and @qcode{"index"} giving
respectively the error identifier, the error message, and the index into the
input arguments of the element that caused the error.  For example:

@example
@group
function y = errfcn (s, x), y = NaN; endfunction
cellfun ("factorial", @{-1, 2@}, "ErrorHandler", @@errfcn)
@xresult{} [ NaN     2 ]
@end group
@end example

Programming Note: Use @code{cellfun} intelligently.  The @code{cellfun}
function is a useful tool for avoiding loops.  It is often used with anonymous
function handles; however, calling an anonymous function involves an overhead
quite comparable to the overhead of an m-file function.  Passing a handle to a
built-in function is faster, because the interpreter is not involved in the
internal loop.  For example:

@example
@group
C = @{@dots{}@}
v = cellfun (@@(x) det (x), C); # compute determinants
v = cellfun (@@det, C);         # 40% faster
@end group
@end example

@seealso{arrayfun, structfun, spfun}
@end deftypefn */)
{
  int nargin = args.length ();

  if (nargin < 2)
    print_usage ();

  if (! args(1).iscell ())
    error_with_id ("Octave:invalid-input-arg",
                   "cellfun: C must be a cell array");

  octave_value_list retval;

  octave_value fcn = args(0);

  // Possibly try accelerated functions, and return immediately
  if (fcn.is_string ())
    {
      retval = try_cellfun_accelfcns (args, nargin);

      if (! retval.empty ())
        return retval;
    }

  // Function is not accelerated.  Have to execute the full function.

  symbol_table& symtab = interp.get_symbol_table ();

  if (fcn.is_string ())
    {
      // See if we can convert the string into a function.
      std::string name = args(0).string_value ();

      if (! valid_identifier (name))
        fcn = get_function_handle (interp, args(0), "x");
      else
        {
          fcn = symtab.find_function (name);

          if (fcn.is_undefined ())
            error_with_id ("Octave:invalid-input-arg",
                           "cellfun: invalid function NAME: %s",
                           name.c_str ());
        }
    }

  if (! fcn.is_function_handle () && ! fcn.is_function ()
      && ! fcn.is_inline_function ())
    error_with_id ("Octave:invalid-input-arg",
                   "cellfun: argument NAME must be a string or function handle");

  // Parse remaining inputs ("UniformOutput" or "ErrorHandler" options)
  bool uniform_output = true;
  octave_value error_handler;
  int nargout1 = (nargout < 1 ? 1 : nargout);

  parse_options (symtab, args, nargin, uniform_output, error_handler);

  // Optimize which function will be called in loop
  if (fcn.is_function ())
    {
      // The symbol table can give a more specific function class for a general
      // function, and this will result in fewer polymorphic function calls.
      std::string name = fcn.function_value () -> name ();
      octave_value f = symtab.find_function (name);
      if (f.is_defined ())
        fcn = f;
    }
  else  // fcn is a function handle or inline function
    {
      // NOTE: Do *not* resolve a simple named function handle once for the
      // whole loop.  cellfun passes cell contents, so the type at each argument
      // position, and therefore overload dispatch, may change between
      // iterations.  Even when those types stay fixed, each call repeats the
      // lookup and the callback can change the lookup result by altering the
      // load path or clearing or redefining an overloaded method.
    }

  octave_fcn_handle *fh = (fcn.is_function_handle ()
                           ? fcn.fcn_handle_value () : nullptr);

  // Extract cell arguments.
  octave_value_list inputovl (nargin);

  OCTAVE_LOCAL_BUFFER (Cell, inputs, nargin);
  OCTAVE_LOCAL_BUFFER (bool, isarray, nargin);

  // This is to prevent copy-on-write.
  const Cell *cinputs = inputs;

  octave_idx_type nel = 1;
  dim_vector inputdims (1, 1);

  // Collect and validate arguments.
  // Pre-fill scalar elements of inputovl array.
  for (int j = 0; j < nargin; j++)
    {
      if (! args(j+1).iscell ())
        error_with_id ("Octave:invalid-input-arg",
                       "cellfun: arguments must be cells");

      inputs[j] = args(j+1).cell_value ();
      isarray[j] = (inputs[j].numel () != 1);
      if (isarray[j])
        {
          nel = inputs[j].numel ();
          if (inputdims.numel () == 1)    // first time an array encountered
            inputdims = inputs[j].dims ();
          else if (inputs[j].dims () != inputdims)
            error ("cellfun: input cell dimensions mismatch");
        }
      else
        inputovl(j) = cinputs[j](0);  // scalar, pre-fill inputovl
    }

  // Apply function
  if (uniform_output)
    {
      OCTAVE_LOCAL_BUFFER (octave_value, results, nargout1);

      int expected_nargout = 0;
      for (octave_idx_type count = 0; count < nel; count++)
        {
          // Initialize inputovl with this loop count's input data
          for (int j = 0; j < nargin; j++)
            {
              if (isarray[j])
                inputovl.xelem (j) = cinputs[j](count);
            }

          // Evaluate function
          const octave_value_list y
            = fcn_eval (interp, count, nargout, inputovl, fcn, fh,
                        error_handler);

          // Validate number of generated results is correct
          int y_nel = y.length ();
          if (count == 0)
            {
              // First time through loop.  Initialize expected number of
              // outputs based on nargout and output from first function
              // evaluation.
              if (nargout == 0)
                expected_nargout = (y_nel > 0 && y(0).is_defined ()) ? 1 : 0;
              else
                expected_nargout = nargout;
            }
          if (y_nel < expected_nargout)
            error ("cellfun: function returned fewer than nargout values");
          else if (expected_nargout == 0 && y_nel > 0 && y(0).is_defined ())
            error ("cellfun: function returned unexpected number of values");

          // Copy loop results to output if necessary
          if (expected_nargout > 0)
            {
              if (count == 0)
                {
                  // First time through loop create output with class of
                  // function output and size of input cell arrays.
                  // Predeclaring output is more efficient than growing array.
                  for (int j = 0; j < expected_nargout; j++)
                    {
                      if (y(j).is_undefined ())
                        error ("cellfun: function returned fewer than nargout values");
                      octave_value val = y(j);

                      if (val.numel () != 1)
                        error ("cellfun: all values must be scalars when UniformOutput = true");

                      results[j] = val.resize (inputdims);
                    }
                }
              else
                {
                  for (int j = 0; j < expected_nargout; j++)
                    {
                      if (y(j).is_undefined ())
                        error ("cellfun: function returned fewer than nargout values");
                      octave_value val = y(j);

                      if (! results[j].fast_elem_insert (count, val))
                        {
                          if (val.numel () != 1)
                            error ("cellfun: all values must be scalars when UniformOutput = true");

                          error ("cellfun: all values should be of the same type when UniformOutput = true");
                        }
                    }
                }
            }
        }

      // Resize return array and fill with collected results
      retval.resize (nargout1);
      for (int j = 0; j < nargout1; j++)
        {
          if (nargout > 0 && results[j].is_undefined ())
            retval(j) = NDArray (inputdims);
          else
            retval(j) = results[j];
        }
    }
  else  // UniformOutput = false (return Cells)
    {
      OCTAVE_LOCAL_BUFFER (Cell, results, nargout1);

      for (int j = 0; j < nargout1; j++)
        results[j].resize (inputdims);

      bool have_output = false;

      for (octave_idx_type count = 0; count < nel; count++)
        {
          for (int j = 0; j < nargin; j++)
            {
              if (isarray[j])
                inputovl.xelem (j) = cinputs[j](count);
            }

          const octave_value_list y
            = fcn_eval (interp, count, nargout, inputovl, fcn, fh,
                        error_handler);

          int y_nel = y.length ();

          if (nargout > 0 && y_nel < nargout)
            error ("cellfun: function returned fewer than nargout values");

          if (nargout > 0
              || (nargout == 0 && y_nel > 0 && y(0).is_defined ()))
            {
              have_output = true;

              int num_to_copy = std::min (y_nel, nargout1);

              for (int j = 0; j < num_to_copy; j++)
                {
                  if (y(j).is_undefined ())
                    error ("cellfun: function returned fewer than nargout values");
                  results[j](count) = y(j);
                }
            }
        }

      if (have_output || inputdims.any_zero ())
        {
          retval.resize (nargout1);
          for (int j = 0; j < nargout1; j++)
            retval(j) = results[j];
        }
    }

  return retval;
}

/*

%!function r = __f11 (x)
%!  r = x;
%!endfunction

%!function __f01 (x)
%!  ## Empty function
%!endfunction

%!function varargout = __f02 (out)
%!  if (out)
%!    varargout{1} = out;
%!  endif
%!endfunction

%!test
%! __cellfun_test_num_outputs__ = -1;
%!
%! function r = __subf11 (x)
%!   __cellfun_test_num_outputs__ = nargout;
%!   r = x;
%! endfunction
%!
%! cellfun ("__subf11", {1});
%! assert (__cellfun_test_num_outputs__, 0);
%!
%! __cellfun_test_num_outputs__ = -1;
%! x = cellfun ("__subf11", {1});
%! assert (__cellfun_test_num_outputs__, 1);

%!test
%! __cellfun_test_num_outputs__ = -1;
%! function __subf01 (x)
%!   __cellfun_test_num_outputs__ = nargout;
%! endfunction
%! cellfun ("__subf01", {1});
%! assert (__cellfun_test_num_outputs__, 0);

%!error x = cellfun (@__f01, {1, 2})
%!error x = cellfun (@__f01, {1, 2})

%!error x = cellfun (@__f02, {0, 2}, "uniformoutput", false)
%!error x = cellfun (@__f02, {0, 2}, "uniformoutput", true)

%!test
%! assert (cellfun (@__f11, {1, 2}), [1, 2]);
%! assert (cellfun (@__f11, {1, 2}, 'uniformoutput', false), {1, 2});

%!test
%! [a,b] = cellfun (@(x) x, cell (2, 0));
%! assert (a, zeros (2, 0));
%! assert (b, zeros (2, 0));

%!test
%! [a,b] = cellfun (@(x) x, cell (2, 0), "uniformoutput", false);
%! assert (a, cell (2, 0));
%! assert (b, cell (2, 0));

## Test function to check the "Errorhandler" option
%!function z = __cellfunerror (S, varargin)
%!  z = S;
%!endfunction

## First input argument can be a string, an inline function,
## a function_handle or an anonymous function
%!test
%! A = cellfun ("islogical", {true, 0.1, false, i*2});
%! assert (A, [true, false, true, false]);
%!test
%! warning ('off', 'Octave:legacy-function', 'local');
%! A = cellfun (inline ("islogical (x)", "x"), {true, 0.1, false, i*2});
%! assert (A, [true, false, true, false]);
%!test
%! A = cellfun ('islogical', {true, 0.1, false, i*2});
%! assert (A, [true, false, true, false]);
%!test
%! A = cellfun (@(x) islogical (x), {true, 0.1, false, i*2});
%! assert (A, [true, false, true, false]);

## First input argument can be the special string "isreal",
## "isempty", "islogical", "isnumeric", "length", "ndims" or "prodofsize"
%!test
%! A = cellfun ("isreal", {true, 0.1, {}, i*2, [], "abc"});
%! assert (A, [true, true, false, false, true, true]);
%!test
%! A = cellfun ("isempty", {true, 0.1, false, i*2, [], "abc"});
%! assert (A, [false, false, false, false, true, false]);
%!test
%! A = cellfun ("islogical", {true, 0.1, false, i*2, [], "abc"});
%! assert (A, [true, false, true, false, false, false]);
%!test
%! A = cellfun ("isnumeric", {true, 0.1, false, i*2, [], "abc"});
%! assert (A, [false, true, false, true, true, false]);
%!test
%! A = cellfun ("length", {true, 0.1, false, i*2, [], "abc"});
%! assert (A, [1, 1, 1, 1, 0, 3]);
%!test
%! A = cellfun ("ndims", {[1, 2; 3, 4]; (cell (1,2,3,4))});
%! assert (A, [2; 4]);
%!test
%! A = cellfun ("prodofsize", {[1, 2; 3, 4], (cell (1,2,3,4))});
%! assert (A, [4, 24]);

## Number of input and output arguments may not be limited to one
%!test
%! A = cellfun (@(x,y,z) x + y + z, {1, 1, 1}, {2, 2, 2}, {3, 4, 5});
%! assert (A, [6, 7, 8]);
%!test
%! A = cellfun (@(x,y,z) x + y + z, {1, 1, 1}, {2, 2, 2}, {3, 4, 5}, ...
%!              "UniformOutput", false);
%! assert (A, {6, 7, 8});
%!test  # Two input arguments of different types
%! A = cellfun (@(x,y) islogical (x) && ischar (y), {false, true}, {"a", 3});
%! assert (A, [true, false]);
%!test  # Pass another variable to the anonymous function
%! y = true;
%! A = cellfun (@(x) islogical (x) && y, {false, 0.3});
%! assert (A, [true, false]);
%!test  # Three output arguments of different type
%! [A, B, C] = cellfun ('find', {10, 11; 0, 12}, "UniformOutput", false);
%! assert (isequal (A, {true, true; [], true}));
%! assert (isequal (B, {true, true; [], true}));
%! assert (isequal (C, {10, 11; [], 12}));

## Input arguments can be of type cell array of logical
%!test
%! A = cellfun (@(x,y) x == y, {false, true}, {true, true});
%! assert (A, [false, true]);
%!test
%! A = cellfun (@(x,y) x == y, {false; true}, {true; true}, ...
%!              "UniformOutput", true);
%! assert (A, [false; true]);
%!test
%! A = cellfun (@(x) x, {false, true; false, true}, "UniformOutput", false);
%! assert (A, {false, true; false, true});
%!test  # Three output arguments of same type
%! [A, B, C] = cellfun ('find', {true, false; false, true}, ...
%!                      "UniformOutput", false);
%! assert (isequal (A, {true, []; [], true}));
%! assert (isequal (B, {true, []; [], true}));
%! assert (isequal (C, {true, []; [], true}));
%!test
%! A = cellfun (@(x,y) cell2str (x,y), {true}, {true}, ...
%!              "ErrorHandler", @__cellfunerror);
%! assert (isfield (A, "identifier"), true);
%! assert (isfield (A, "message"), true);
%! assert (isfield (A, "index"), true);
%! assert (isempty (A.message), false);
%! assert (A.index, 1);
%!test  # Overwriting setting of "UniformOutput" true
%! A = cellfun (@(x,y) cell2str (x,y), {true}, {true}, ...
%!              "UniformOutput", true, "ErrorHandler", @__cellfunerror);
%! assert (isfield (A, "identifier"), true);
%! assert (isfield (A, "message"), true);
%! assert (isfield (A, "index"), true);
%! assert (isempty (A.message), false);
%! assert (A.index, 1);

## Input arguments can be of type cell array of numeric
%!test
%! A = cellfun (@(x,y) x>y, {1.1, 4.2}, {3.1, 2+3*i});
%! assert (A, [false, true]);
%!test
%! A = cellfun (@(x,y) x>y, {1.1, 4.2; 2, 4}, {3.1, 2; 2, 4+2*i}, ...
%!              "UniformOutput", true);
%! assert (A, [false, true; false, false]);
%!test
%! A = cellfun (@(x,y) x:y, {1.1, 4}, {3.1, 6}, "UniformOutput", false);
%! assert (isequal (A{1}, [1.1, 2.1, 3.1]));
%! assert (isequal (A{2}, [4, 5, 6]));
%!test  # Three output arguments of different type
%! [A, B, C] = cellfun ('find', {10, 11; 0, 12}, "UniformOutput", false);
%! assert (isequal (A, {true, true; [], true}));
%! assert (isequal (B, {true, true; [], true}));
%! assert (isequal (C, {10, 11; [], 12}));
%!test
%! A = cellfun (@(x,y) cell2str (x,y), {1.1, 4}, {3.1, 6}, ...
%!              "ErrorHandler", @__cellfunerror);
%! B = isfield (A(1), "message") && isfield (A(1), "index");
%! assert ([(isfield (A(1), "identifier")), (isfield (A(2), "identifier"))],
%!         [true, true]);
%! assert ([(isfield (A(1), "message")), (isfield (A(2), "message"))],
%!         [true, true]);
%! assert ([(isfield (A(1), "index")), (isfield (A(2), "index"))],
%!         [true, true]);
%! assert ([(isempty (A(1).message)), (isempty (A(2).message))],
%!         [false, false]);
%! assert ([A(1).index, A(2).index], [1, 2]);
%!test  # Overwriting setting of "UniformOutput" true
%! A = cellfun (@(x,y) cell2str (x,y), {1.1, 4}, {3.1, 6}, ...
%!              "UniformOutput", true, "ErrorHandler", @__cellfunerror);
%! B = isfield (A(1), "message") && isfield (A(1), "index");
%! assert ([(isfield (A(1), "identifier")), (isfield (A(2), "identifier"))],
%!         [true, true]);
%! assert ([(isfield (A(1), "message")), (isfield (A(2), "message"))],
%!         [true, true]);
%! assert ([(isfield (A(1), "index")), (isfield (A(2), "index"))],
%!         [true, true]);
%! assert ([(isempty (A(1).message)), (isempty (A(2).message))],
%!         [false, false]);
%! assert ([A(1).index, A(2).index], [1, 2]);

## Input arguments can be of type cell arrays of character or strings
%!error  # "UniformOutput" false should be used
%! A = cellfun (@(x,y) x>y, {"ad", "c", "ghi"}, {"cc", "d", "fgh"});
%!test
%! A = cellfun (@(x,y) x>y, {"a"; "f"}, {"c"; "d"}, "UniformOutput", true);
%! assert (A, [false; true]);
%!test
%! A = cellfun (@(x,y) x:y, {"a", "d"}, {"c", "f"}, "UniformOutput", false);
%! assert (A, {"abc", "def"});
%!test
%! A = cellfun (@(x,y) cell2str (x,y), {"a", "d"}, {"c", "f"}, ...
%!              "ErrorHandler", @__cellfunerror);
%! assert ([(isfield (A(1), "identifier")), (isfield (A(2), "identifier"))],
%!         [true, true]);
%! assert ([(isfield (A(1), "message")), (isfield (A(2), "message"))],
%!         [true, true]);
%! assert ([(isfield (A(1), "index")), (isfield (A(2), "index"))],
%!         [true, true]);
%! assert ([(isempty (A(1).message)), (isempty (A(2).message))],
%!         [false, false]);
%! assert ([A(1).index, A(2).index], [1, 2]);
%!test  # Overwriting setting of "UniformOutput" true
%! A = cellfun (@(x,y) cell2str (x,y), {"a", "d"}, {"c", "f"}, ...
%!              "UniformOutput", true, "ErrorHandler", @__cellfunerror);
%! assert ([(isfield (A(1), "identifier")), (isfield (A(2), "identifier"))],
%!         [true, true]);
%! assert ([(isfield (A(1), "message")), (isfield (A(2), "message"))],
%!         [true, true]);
%! assert ([(isfield (A(1), "index")), (isfield (A(2), "index"))],
%!         [true, true]);
%! assert ([(isempty (A(1).message)), (isempty (A(2).message))],
%!         [false, false]);
%! assert ([A(1).index, A(2).index], [1, 2]);

## Structures cannot be handled by cellfun
%!error
%! vst1.a = 1.1;  vst1.b = 4.2;  vst2.a = 3.1;  vst2.b = 2;
%! A = cellfun (@(x,y) (x.a < y.a) && (x.b > y.b), vst1, vst2);

## Input arguments can be of type cell array of cell arrays
%!test
%! A = cellfun (@(x,y) x{1} < y{1}, {{1.1}, {4.2}}, {{3.1}, {2}});
%! assert (A, [1, 0], 1e-16);
%!test
%! A = cellfun (@(x,y) x{1} < y{1}, {{1.1}; {4.2}}, {{3.1}; {2}}, ...
%!              "UniformOutput", true);
%! assert (A, [1; 0], 1e-16);
%!test
%! A = cellfun (@(x,y) x{1} < y{1}, {{1.1}, {4.2}}, {{3.1}, {2}}, ...
%!              "UniformOutput", false);
%! assert (A, {true, false});
%!test
%! A = cellfun (@(x,y) mat2str (x,y), {{1.1}, {4.2}}, {{3.1}, {2}}, ...
%!              "ErrorHandler", @__cellfunerror);
%! assert ([(isfield (A(1), "identifier")), (isfield (A(2), "identifier"))],
%!         [true, true]);
%! assert ([(isfield (A(1), "message")), (isfield (A(2), "message"))],
%!         [true, true]);
%! assert ([(isfield (A(1), "index")), (isfield (A(2), "index"))],
%!         [true, true]);
%! assert ([(isempty (A(1).message)), (isempty (A(2).message))],
%!         [false, false]);
%! assert ([A(1).index, A(2).index], [1, 2]);
%!test  # Overwriting setting of "UniformOutput" true
%! A = cellfun (@(x,y) mat2str (x,y), {{1.1}, {4.2}}, {{3.1}, {2}}, ...
%!              "UniformOutput", true, "ErrorHandler", @__cellfunerror);
%! assert ([(isfield (A(1), "identifier")), (isfield (A(2), "identifier"))],
%!         [true, true]);
%! assert ([(isfield (A(1), "message")), (isfield (A(2), "message"))],
%!         [true, true]);
%! assert ([(isfield (A(1), "index")), (isfield (A(2), "index"))],
%!         [true, true]);
%! assert ([(isempty (A(1).message)), (isempty (A(2).message))],
%!         [false, false]);
%! assert ([A(1).index, A(2).index], [1, 2]);

## Input arguments can be of type cell array of structure arrays
%!test
%! a = struct ("a", 1, "b", 2);  b = struct ("a", 1, "b", 3);
%! A = cellfun (@(x,y) (x.a == y.a) && (x.b < y.b), {a}, {b});
%! assert (A, true);
%!test
%! a = struct ("a", 1, "b", 2);  b = struct ("a", 1, "b", 3);
%! A = cellfun (@(x,y) (x.a == y.a) && (x.b < y.b) , {a}, {b}, ...
%!              "UniformOutput", true);
%! assert (A, true);
%!test
%! a = struct ("a", 1, "b", 2);  b = struct ("a", 1, "b", 3);
%! A = cellfun (@(x,y) (x.a == y.a) && (x.b < y.b) , {a}, {b}, ...
%!              "UniformOutput", false);
%! assert (A, {true});
%!test
%! a = struct ("a", 1, "b", 2);  b = struct ("a", 1, "b", 3);
%! A = cellfun (@(x,y) cell2str (x.a, y.a), {a}, {b}, ...
%!              "ErrorHandler", @__cellfunerror);
%! assert (isfield (A, "identifier"), true);
%! assert (isfield (A, "message"), true);
%! assert (isfield (A, "index"), true);
%! assert (isempty (A.message), false);
%! assert (A.index, 1);
%!test  # Overwriting setting of "UniformOutput" true
%! a = struct ("a", 1, "b", 2);  b = struct ("a", 1, "b", 3);
%! A = cellfun (@(x,y) cell2str (x.a, y.a), {a}, {b}, ...
%!              "UniformOutput", true, "ErrorHandler", @__cellfunerror);
%! assert (isfield (A, "identifier"), true);
%! assert (isfield (A, "message"), true);
%! assert (isfield (A, "index"), true);
%! assert (isempty (A.message), false);
%! assert (A.index, 1);

## A lot of other tests
%!assert (cellfun (@sin, {0,1}), sin ([0,1]))
%!test
%! warning ('off', 'Octave:legacy-function', 'local');
%! assert (cellfun (inline ("sin (x)"), {0,1}), sin ([0,1]));
%!assert (cellfun ("sin", {0,1}), sin ([0,1]))
%!assert (cellfun ("isempty", {1,[]}), [false,true])
%!assert (cellfun ("islogical", {false,pi}), [true,false])
%!assert (cellfun ("isnumeric", {false,pi,struct()}), [false,true,false])
%!assert (cellfun ("isreal", {1i,1}), [false,true])
%!assert (cellfun ("length", {zeros(2,2),1}), [2,1])
%!assert (cellfun ("prodofsize", {zeros(2,2),1}), [4,1])
%!assert (cellfun ("ndims", {zeros([2,2,2]),1}), [3,2])
%!assert (cellfun ("isclass", {zeros([2,2,2]),"test"}, "double"), [true,false])
%!assert (cellfun ("size", {zeros([1,2,3]),1}, 1), [1,1])
%!assert (cellfun ("size", {zeros([1,2,3]),1}, 2), [2,1])
%!assert (cellfun ("size", {zeros([1,2,3]),1}, 3), [3,1])
%!assert (cellfun ('atan2', {1,1}, {1,2}), [atan2(1,1), atan2(1,2)])
%!assert (cellfun ('atan2', {1,1}, {1,2},"UniformOutput", false),
%!        {atan2(1,1), atan2(1,2)})
%!assert (cellfun ('sin', {1,2;3,4}), sin ([1,2;3,4]))
%!assert (cellfun ('atan2', {1,1;1,1}, {1,2;1,2}), atan2 ([1,1;1,1],[1,2;1,2]))
%!error cellfun ('factorial', {-1,3})
%!assert (cellfun ('factorial', {-1,3}, "ErrorHandler", @(x,y) NaN), [NaN,6])
%!assert (cellfun (@(x) x(2),{[1],[1,2]}, "ErrorHandler", @(x,y) NaN), [NaN,2])
%!test
%! [a,b,c] = cellfun ('fileparts', {fullfile("a","b","c.d"), fullfile("e","f","g.h")}, "UniformOutput", false);
%! assert (a, {fullfile("a","b"), fullfile("e","f")});
%! assert (b, {"c", "g"});
%! assert (c, {".d", ".h"});

%!assert <*40467> (cellfun ('isreal', {1 inf NaN []}), [true, true, true, true])
%!assert <*40467> (cellfun (@isreal, {1 inf NaN []}, "UniformOutput", false),
%!                 {true, true, true, true})
%!assert <*40467> (cellfun ('iscomplex', {1 inf NaN []}),
%!                 [false, false, false, false])
%!assert <*40467> (cellfun ('iscomplex', {1 inf NaN []}, "UniformOutput", false),
%!                 {false, false, false, false})

## Output values of different sizes
%!test <*67217>
%! fail ("cellfun (@(x) x, {5, [1, 2]})", "all values must be scalars");

## Output values of different types
%!test <*67217>
%! fail ("cellfun (@(x) x, {5, true})", "all values should be of the same type");

%!function retval = __errfcn (S, varargin)
%!  global __errmsg;
%!  __errmsg = S.message;
%!  retval = NaN;
%!endfunction
%!test <*58411>
%! global __errmsg;
%! assert (cellfun ('factorial', {1, 2, -3}, "ErrorHandler", @__errfcn),
%!         [1, 2, NaN]);
%! assert (! isempty (__errmsg));
%! clear -global __errmsg;

## An error should occur if called function does not return requested outputs
%!function [a, b] = __counterror (x)
%!  a = x;
%!  if (x > 0)
%!    b = x;
%!  endif
%!endfunction
%!test <*66642>  # First call returns fewer outputs
%! fail ("[a, b] = cellfun (@__counterror, {-1, 4})",
%!       "function returned fewer than nargout values");
%!test <*66642>  # Subsequent call returns fewer outputs
%! fail ("[a, b] = cellfun (@__counterror, {1, -4})",
%!       "function returned fewer than nargout values");
%!test <*66642>  # Non-uniform output with one call returning fewer outputs
%! fail ("[a, b] = cellfun (@__counterror, {1, -4}, 'UniformOutput', false)",
%!       "function returned fewer than nargout values");
%!test  # It's OK to return more outputs than requested
%! a = cellfun (@__counterror, {1, -4});
%! assert (a, [1, -4]);
%! a = cellfun (@__counterror, {-1, 4});
%! assert (a, [-1, 4]);
%! cellfun (@__counterror, {-1, 4});
%! assert (ans, [-1, 4]);
%! cellfun (@__counterror, {1, -4});
%! assert (ans, [1, -4]);
%!
## Testing nargout=0
%!function r = __counterror1 (x)
%!  if (x > 0)
%!    r = x;
%!  endif
%!endfunction
## When nargout=0 and UniformOutput=true, either every call returns something,
## or none does.
%!test <*66642>
%! fail ("cellfun (@__counterror1, {1, -2})",
%!       "cellfun: function returned fewer than nargout values");
%!test <*66642>
%! fail ("cellfun (@__counterror1, {-1, 2})",
%!       "function returned unexpected number of values");
## When nargout=0 and UniformOutput=false, each function call can either
## return something or not.
%!test
%! cellfun (@__counterror1, {1, -2}, "UniformOutput", false);
%! assert (ans, {1, []});
%!test
%! cellfun (@__counterror1, {-1, 2}, "UniformOutput", false);
%! assert (ans, {[], 2});
%!
%!function varargout = __fvarg (n)
%!  varargout = num2cell (n:-1:1);
%!endfunction
%!
%!test <*66642>  # varargout, with number of outputs >= nargout
%! a = cellfun (@__fvarg, {2, 1, 3});
%! assert (a, [2,1,3]);

## Test input validation
%!error <Invalid call> cellfun (1)
%!error <C must be a cell array> cellfun (@sin, [1 2 3])
%!error <accelerated function must be called with only one argument>
%! cellfun ('isempty', {1}, {2});
%!error <'isclass' must be called with exactly two arg> cellfun ('isclass', {1})
%!error <CLASS argument .* must be a string> cellfun ('isclass', {1}, 1)
%!error <'size' must be called with exactly two arg> cellfun ('size', {1})
%!error <K must be a positive integer> cellfun ('size', {1}, -1)
%!error <UniformOutput value must be boolean>
%! cellfun (@sin, {1}, 'UniformOutput', {'Cell'})
%!error <invalid function NAME> cellfun ('foo123bar567', {1})
%!error <NAME must be a string or function handle> cellfun ([1 2 3], {1})
%!error <arguments must be cells> cellfun (@atan2, {1}, [1])
%!error <dimensions mismatch> cellfun (@atan2, {1; 2}, {1, 2})
%!error <unrecognized parameter> cellfun ('sin', {1}, "BadParam", false)
%!error cellfun ('sin', {[]}, "UniformOuput")
%!error cellfun ('sin', {[]}, "ErrorHandler")

*/


// Arrayfun was originally a .m file written by Bill Denney and Jaroslav
// Hajek.  It was converted to C++ by jwe so that it could properly
// handle the nargout = 0 case.

// FIXME: Function should be re-written to determine function calling form
//        just once (since for an array the data type cannot change) and then
//        execute that function repeatedly without the overhead of looking up
//        the correct function in symbol table every time.
DEFMETHOD (arrayfun, interp, args, nargout,
           doc: /* -*- texinfo -*-
@deftypefn  {} {@var{B} =} arrayfun (@var{fcn}, @var{A})
@deftypefnx {} {@var{B} =} arrayfun (@var{fcn}, @var{A1}, @var{A2}, @dots{})
@deftypefnx {} {[@var{B1}, @var{B2}, @dots{}] =} arrayfun (@var{fcn}, @var{A}, @dots{})
@deftypefnx {} {@var{B} =} arrayfun (@dots{}, "UniformOutput", @var{val})
@deftypefnx {} {@var{B} =} arrayfun (@dots{}, "ErrorHandler", @var{errfcn})

Execute a function on each element of an array.

This is useful for functions that do not accept array arguments.  If the
function does accept array arguments it is @emph{better} to call the function
directly.

The first input argument @var{fcn} can be a string, a function handle, an
inline function, or an anonymous function.  The input argument @var{A} can be a
logical array, a numeric array, a string array, a structure array, or a cell
array.  @code{arrayfun} passes all elements of @var{A} individually to the
function @var{fcn} and collects the results.  The equivalent pseudo-code is

@example
@group
cls = class (@var{fcn} (@var{A}(1));
@var{B} = zeros (size (@var{A}), cls);
for i = 1:numel (@var{A})
  @var{B}(i) = @var{fcn} (@var{A}(i))
endfor
@end group
@end example

The named function can also take more than two input arguments, with the input
arguments given as third input argument @var{A2}, fourth input argument
@var{A2}, @enddots{}  If given more than one array input argument then all
input arguments must have the same sizes.  For example:

@example
@group
arrayfun (@@atan2, [1, 0], [0, 1])
      @xresult{} [ 1.5708        0 ]
@end group
@end example

If the parameter @var{val} after a further string input argument
@qcode{"UniformOutput"} is set @code{true} (the default), then the named
function @var{fcn} must return a single element which then will be concatenated
into the return value and is of type matrix.  Otherwise, if that parameter is
set to @code{false}, then the outputs are concatenated in a cell array.  For
example:

@example
@group
arrayfun (@@(x,y) x:y, "abc", "def", "UniformOutput", false)
@xresult{}
   @{
     [1,1] = abcd
     [1,2] = bcde
     [1,3] = cdef
   @}
@end group
@end example

If more than one output arguments are given then the named function must return
the number of return values that also are expected, for example:

@example
@group
[A, B, C] = arrayfun (@@find, [10; 0], "UniformOutput", false)
@xresult{}
A =
@{
   [1,1] = 1
   [2,1] = [](0x0)
@}
B =
@{
   [1,1] = 1
   [2,1] = [](0x0)
@}
C =
@{
   [1,1] = 10
   [2,1] = [](0x0)
@}
@end group
@end example

If the parameter @var{errfcn} after a further string input argument
@qcode{"ErrorHandler"} is another string, a function handle, an inline
function, or an anonymous function, then @var{errfcn} defines a function to
call in the case that @var{fcn} generates an error.  The definition of the
function must be of the form

@example
function [@dots{}] = errfcn (@var{s}, @dots{})
@end example

@noindent
where there is an additional input argument to @var{errfcn} relative to
@var{fcn}, given by @var{s}.  This is a structure with the elements
@qcode{"identifier"}, @qcode{"message"}, and @qcode{"index"} giving,
respectively, the error identifier, the error message, and the index of the
array elements that caused the error.  The size of the output argument of
@var{errfcn} must have the same size as the output argument of @var{fcn},
otherwise a real error is thrown.  For example:

@example
@group
function y = ferr (s, x), y = "MyString"; endfunction
arrayfun (@@str2num, [1234],
          "UniformOutput", false, "ErrorHandler", @@ferr)
@xresult{}
   @{
     [1,1] = MyString
   @}
@end group
@end example

@seealso{spfun, cellfun, structfun}
@end deftypefn */)
{
  int nargin = args.length ();

  if (nargin < 2)
    print_usage ();

  octave_value_list retval;
  int nargout1 = (nargout < 1 ? 1 : nargout);
  bool symbol_table_lookup = false;
  octave_value fcn = args(0);

  symbol_table& symtab = interp.get_symbol_table ();

  if (fcn.is_string ())
    {
      // See if we can convert the string into a function.
      std::string name = args(0).string_value ();

      if (! valid_identifier (name))
        fcn = get_function_handle (interp, args(0), "x");
      else
        {
          fcn = symtab.find_function (name);

          if (fcn.is_undefined ())
            error_with_id ("Octave:invalid-input-arg",
                           "arrayfun: invalid function NAME: %s",
                           name.c_str ());

          symbol_table_lookup = true;
        }
    }

  if (fcn.is_function_handle () || fcn.is_inline_function ()
      || fcn.is_function ())
    {
      // The following is an optimization because the symbol table can give a
      // more specific function class, so this can result in fewer polymorphic
      // function calls as the function gets called for each value of the array.

      if (! symbol_table_lookup)
        {
          if (fcn.is_function_handle () || fcn.class_name () == "inline")
            {
              // NOTE: Each input position has a fixed argument type across
              // iterations, but that is not enough to resolve a simple
              // named function handle once for the whole loop.  Each call
              // repeats overload lookup, and the callback can change the
              // lookup result by altering the load path or clearing or
              // redefining an overloaded method.

              goto nevermind;
            }

          octave_value f
            = symtab.find_function (fcn.function_value () -> name ());

          if (f.is_defined ())
            fcn = f;
        }

    nevermind:

      bool uniform_output = true;
      octave_value error_handler;

      parse_options (symtab, args, nargin, uniform_output, error_handler);

      octave_value_list inputlist (nargin, octave_value ());

      OCTAVE_LOCAL_BUFFER (octave_value, inputs, nargin);
      OCTAVE_LOCAL_BUFFER (bool, mask, nargin);

      octave_idx_type k = 1;

      dim_vector fdims (1, 1);

      // Collect arguments.  Pre-fill scalar elements of inputlist array.

      for (int j = 0; j < nargin; j++)
        {
          inputs[j] = args(j+1);
          mask[j] = inputs[j].numel () != 1;

          if (! mask[j])
            inputlist(j) = inputs[j];
        }

      for (int j = 0; j < nargin; j++)
        {
          if (mask[j])
            {
              fdims = inputs[j].dims ();
              k = inputs[j].numel ();

              for (int i = j+1; i < nargin; i++)
                {
                  if (mask[i] && inputs[i].dims () != fdims)
                    error_with_id ("Octave:invalid-input-arg",
                                   "arrayfun: dimensions mismatch");
                }
              break;
            }
        }

      // Apply functions.

      // A single index list, reused both for the inputs that have to be
      // indexed the slow way and for growing the output arrays.

      std::list<octave_value_list> idx_list (1);
      idx_list.front ().resize (1);

      // Only the array arguments need indexing; the scalars were pre-filled
      // into inputlist above.  Collect them once, and note for each whether
      // fast_elem_extract can be used on it: it returns element N directly
      // instead of running the generic indexing machinery, but not every type
      // provides it and a few that do (sparse matrices, double-quoted strings)
      // do not return what A(N) returns.  Comparing the two on the first
      // element decides it for the whole loop, since every element of an input
      // has that input's type.  Only perform the generic comparison after
      // fast_elem_extract succeeds.  Types that do not implement the fast
      // operation, including class objects, therefore avoid this additional
      // index_op call.

      OCTAVE_LOCAL_BUFFER (int, arg_idx, nargin);
      OCTAVE_LOCAL_BUFFER (bool, fast_extract, nargin);

      int n_arg_idx = 0;

      for (int j = 0; j < nargin; j++)
        {
          if (! mask[j] || k == 0)
            continue;

          bool fast = false;

          octave_value probe = inputs[j].fast_elem_extract (0);

          if (probe.is_defined ())
            {
              idx_list.front ()(0) = 1.0;

              fast = (probe.type_id ()
                      == inputs[j].index_op (idx_list).type_id ());
            }

          fast_extract[n_arg_idx] = fast;
          arg_idx[n_arg_idx++] = j;
        }

      auto extract_elements = [&] (octave_idx_type count)
      {
        for (int i = 0; i < n_arg_idx; i++)
          {
            const int j = arg_idx[i];

            if (fast_extract[i])
              inputlist.xelem (j) = inputs[j].fast_elem_extract (count);
            else
              {
                idx_list.front ()(0) = count + 1.0;
                inputlist.xelem (j) = inputs[j].index_op (idx_list);
              }
          }
      };

      octave_fcn_handle *fh = (fcn.is_function_handle ()
                               ? fcn.fcn_handle_value () : nullptr);

      if (uniform_output)
        {
          std::string idx_type = "(";

          OCTAVE_LOCAL_BUFFER (octave_value, retv, nargout1);

          // FIXME: Initialized to prevent compiler warning.
          // However, it would be better if the code guaranteed that variable
          // was always assigned a valid value.
          int expected_nargout = 0;
          for (octave_idx_type count = 0; count < k; count++)
            {
              extract_elements (count);

              const octave_value_list y
                = fcn_eval (interp, count, nargout, inputlist, fcn, fh,
                            error_handler);

              // Validate number of generated results is correct
              int y_nel = y.length ();
              if (count == 0)
                {
                  // First time through loop.  Initialize expected number of
                  // outputs based on output from first function evaluation.
                  if (nargout == 0)
                    expected_nargout = (y_nel > 0 && y(0).is_defined ())
                                       ? 1 : 0;
                  else
                    expected_nargout = nargout;
                }
              if (y_nel < expected_nargout)
                error_with_id ("Octave:invalid-fun-call",
                               "arrayfun: function returned fewer than nargout values");
              else if (expected_nargout == 0 && y_nel > 0 && y(0).is_defined ())
                error ("cellfun: function returned unexpected number of values");

              if (expected_nargout > 0)
                {
                  if (count == 0)
                    {
                      for (int j = 0; j < expected_nargout; j++)
                        {
                          if (y(j).is_defined ())
                            {
                              octave_value val = y(j);

                              if (val.numel () == 1)
                                retv[j] = val.resize (fdims);
                              else
                                error_with_id ("Octave:invalid-fun-call",
                                               "arrayfun: all values must be scalars when UniformOutput = true");
                            }
                          else
                            error ("arrayfun: function returned fewer than nargout values");
                        }
                    }
                  else
                    {
                      for (int j = 0; j < expected_nargout; j++)
                        {
                          if (y(j).is_defined ())
                            {
                              octave_value val = y(j);

                              if (! retv[j].fast_elem_insert (count, val))
                                {
                                  if (val.numel () == 1)
                                    {
                                      idx_list.front ()(0) = count + 1.0;
                                      retv[j].assign (octave_value::op_asn_eq,
                                                      idx_type, idx_list, val);
                                    }
                                  else
                                    error_with_id ("Octave:invalid-fun-call",
                                                   "arrayfun: all values must be scalars when UniformOutput = true");
                                }
                            }
                          else
                            error ("arrayfun: function returned fewer than nargout values");
                        }
                    }
                }
            }

          retval.resize (nargout1);

          for (int j = 0; j < nargout1; j++)
            {
              if (nargout > 0 && retv[j].is_undefined ())
                retval(j) = NDArray (fdims);
              else
                retval(j) = retv[j];
            }
        }
      else
        {
          OCTAVE_LOCAL_BUFFER (Cell, results, nargout1);

          for (int j = 0; j < nargout1; j++)
            results[j].resize (fdims, Matrix ());

          bool have_some_output = false;

          for (octave_idx_type count = 0; count < k; count++)
            {
              extract_elements (count);

              const octave_value_list y
                = fcn_eval (interp, count, nargout, inputlist, fcn, fh,
                            error_handler);

              if (nargout > 0 && y.length () < nargout)
                error_with_id ("Octave:invalid-fun-call",
                               "arrayfun: function returned fewer than nargout values");

              if (nargout > 0
                  || (nargout == 0
                      && y.length () > 0 && y(0).is_defined ()))
                {
                  int num_to_copy = y.length ();

                  if (num_to_copy > nargout1)
                    num_to_copy = nargout1;

                  if (num_to_copy > 0)
                    have_some_output = true;

                  for (int j = 0; j < num_to_copy; j++)
                    {
                      if (y(j).is_undefined ())
                        error ("arrayfun: function returned fewer than nargout values");
                      results[j](count) = y(j);
                    }
                }
            }

          if (have_some_output || fdims.any_zero ())
            {
              retval.resize (nargout1);

              for (int j = 0; j < nargout1; j++)
                retval(j) = results[j];
            }
        }
    }
  else
    error_with_id ("Octave:invalid-fun-call",
                   "arrayfun: argument NAME must be a string or function handle");

  return retval;
}

/*
%!function r = __f11 (x)
%!  r = x;
%!endfunction

%!function __f01 (x)
%!  ## Empty function
%!endfunction

%!test
%! __arrayfun_test_num_outputs__ = -1;
%!
%! function r = __subf11 (x)
%!   __arrayfun_test_num_outputs__ = nargout;
%!   r = x;
%! endfunction
%!
%! arrayfun ("__subf11", {1});
%! assert (__arrayfun_test_num_outputs__, 0);
%!
%! __arrayfun_test_num_outputs__ = -1;
%! x = arrayfun ("__subf11", {1});
%! assert (__arrayfun_test_num_outputs__, 1);

%!test
%! __arrayfun_test_num_outputs__ = -1;
%!
%! function __subf01 (x)
%!   __arrayfun_test_num_outputs__ = nargout;
%! endfunction
%!
%! arrayfun ("__subf01", {1});
%! assert (__arrayfun_test_num_outputs__, 0);

%!error x = arrayfun (@__f01, [1, 2])

%!test
%! assert (arrayfun (@__f11, [1, 2]), [1, 2]);
%! assert (arrayfun (@__f11, [1, 2], "uniformoutput", false), {1, 2});
%! assert (arrayfun (@__f11, {1, 2}), {1, 2});
%! assert (arrayfun (@__f11, {1, 2}, "uniformoutput", false), {{1}, {2}});

%!assert (arrayfun (@ones, 1, [2,3], "uniformoutput", false), {[1,1], [1,1,1]})

## Test function to check the "Errorhandler" option
%!function z = __arrayfunerror (S, varargin)
%!  z = S;
%!endfunction
## First input argument can be a string, an inline function, a
## function_handle or an anonymous function
%!test
%! arrayfun (@isequal, [false, true], [true, true]);  # No output argument
%!error
%! arrayfun (@isequal);  # One or less input arguments
%!test
%! A = arrayfun ("isequal", [false, true], [true, true]);
%! assert (A, [false, true]);
%!test
%! warning ('off', 'Octave:legacy-function', 'local');
%! A = arrayfun (inline ("(x == y)", "x", "y"), [false, true], [true, true]);
%! assert (A, [false, true]);
%!test
%! A = arrayfun (@isequal, [false, true], [true, true]);
%! assert (A, [false, true]);
%!test
%! A = arrayfun (@(x,y) isequal (x,y), [false, true], [true, true]);
%! assert (A, [false, true]);

## Number of input and output arguments may be greater than one
%!test
%! A = arrayfun (@(x) islogical (x), false);
%! assert (A, true);
%!test
%! A = arrayfun (@(x,y,z) x + y + z, [1, 1, 1], [2, 2, 2], [3, 4, 5]);
%! assert (A, [6, 7, 8], 1e-16);
%!test  # Two input arguments of different types
%! A = arrayfun (@(x,y) islogical (x) && ischar (y), false, "a");
%! assert (A, true);
%!test  # Pass another variable to the anonymous function
%! y = true;
%! A = arrayfun (@(x) islogical (x && y), false);
%! assert (A, true);
%!test  # Three output arguments of different type
%! [A, B, C] = arrayfun (@find, [10, 11; 0, 12], "UniformOutput", false);
%! assert (isequal (A, {true, true; [], true}));
%! assert (isequal (B, {true, true; [], true}));
%! assert (isequal (C, {10, 11; [], 12}));

## Input arguments can be of type logical
%!test
%! A = arrayfun (@(x,y) x == y, [false, true], [true, true]);
%! assert (A, [false, true]);
%!test
%! A = arrayfun (@(x,y) x == y, [false; true], [true; true], "UniformOutput", true);
%! assert (A, [false; true]);
%!test
%! A = arrayfun (@(x) x, [false, true, false, true], "UniformOutput", false);
%! assert (A, {false, true, false, true});
%!test  # Three output arguments of same type
%! [A, B, C] = arrayfun (@find, [true, false; false, true], "UniformOutput", false);
%! assert (isequal (A, {true, []; [], true}));
%! assert (isequal (B, {true, []; [], true}));
%! assert (isequal (C, {true, []; [], true}));
%!test
%! A = arrayfun (@(x,y) array2str (x,y), true, true, ...
%!               "ErrorHandler", @__arrayfunerror);
%! assert (isfield (A, "identifier"), true);
%! assert (isfield (A, "message"), true);
%! assert (isfield (A, "index"), true);
%! assert (isempty (A.message), false);
%! assert (A.index, 1);
%!test  # Overwriting setting of "UniformOutput" true
%! A = arrayfun (@(x,y) array2str (x,y), true, true, "UniformOutput", true, ...
%!               "ErrorHandler", @__arrayfunerror);
%! assert (isfield (A, "identifier"), true);
%! assert (isfield (A, "message"), true);
%! assert (isfield (A, "index"), true);
%! assert (isempty (A.message), false);
%! assert (A.index, 1);

## Input arguments can be of type numeric
%!test
%! A = arrayfun (@(x,y) x>y, [1.1, 4.2], [3.1, 2+3*i]);
%! assert (A, [false, true]);
%!test
%! A = arrayfun (@(x,y) x>y, [1.1, 4.2; 2, 4], [3.1, 2; 2, 4+2*i], "UniformOutput", true);
%! assert (A, [false, true; false, false]);
%!test
%! A = arrayfun (@(x,y) x:y, [1.1, 4], [3.1, 6], "UniformOutput", false);
%! assert (isequal (A{1}, [1.1, 2.1, 3.1]));
%! assert (isequal (A{2}, [4, 5, 6]));
%!test  # Three output arguments of different type
%! [A, B, C] = arrayfun (@find, [10, 11; 0, 12], "UniformOutput", false);
%! assert (isequal (A, {true, true; [], true}));
%! assert (isequal (B, {true, true; [], true}));
%! assert (isequal (C, {10, 11; [], 12}));
%!test
%! A = arrayfun (@(x,y) array2str (x,y), {1.1, 4}, {3.1, 6}, ...
%!               "ErrorHandler", @__arrayfunerror);
%! B = isfield (A(1), "message") && isfield (A(1), "index");
%! assert ([(isfield (A(1), "identifier")), (isfield (A(2), "identifier"))],
%!         [true, true]);
%! assert ([(isfield (A(1), "message")), (isfield (A(2), "message"))],
%!         [true, true]);
%! assert ([(isfield (A(1), "index")), (isfield (A(2), "index"))],
%!         [true, true]);
%! assert ([(isempty (A(1).message)), (isempty (A(2).message))],
%!         [false, false]);
%! assert ([A(1).index, A(2).index], [1, 2]);
%!test  # Overwriting setting of "UniformOutput" true
%! A = arrayfun (@(x,y) array2str (x,y), {1.1, 4}, {3.1, 6}, ...
%!               "UniformOutput", true, "ErrorHandler", @__arrayfunerror);
%! B = isfield (A(1), "message") && isfield (A(1), "index");
%! assert ([(isfield (A(1), "identifier")), (isfield (A(2), "identifier"))],
%!         [true, true]);
%! assert ([(isfield (A(1), "message")), (isfield (A(2), "message"))],
%!         [true, true]);
%! assert ([(isfield (A(1), "index")), (isfield (A(2), "index"))],
%!         [true, true]);
%! assert ([(isempty (A(1).message)), (isempty (A(2).message))],
%!         [false, false]);
%! assert ([A(1).index, A(2).index], [1, 2]);

## Input arguments can be of type character or strings
%!test
%! A = arrayfun (@(x,y) x>y, ["ad", "c", "ghi"], ["cc", "d", "fgh"]);
%! assert (A, [false, true, false, true, true, true]);
%!test
%! A = arrayfun (@(x,y) x>y, ["a"; "f"], ["c"; "d"], "UniformOutput", true);
%! assert (A, [false; true]);
%!test
%! A = arrayfun (@(x,y) x:y, ["a", "d"], ["c", "f"], "UniformOutput", false);
%! assert (A, {"abc", "def"});
%!test
%! A = arrayfun (@(x,y) cell2str (x,y), ["a", "d"], ["c", "f"], ...
%!               "ErrorHandler", @__arrayfunerror);
%! B = isfield (A(1), "identifier") && isfield (A(1), "message") ...
%!     && isfield (A(1), "index");
%! assert (B, true);

## Input arguments can be of type structure
%!test
%! a = struct ("a", 1.1, "b", 4.2);  b = struct ("a", 3.1, "b", 2);
%! A = arrayfun (@(x,y) (x.a < y.a) && (x.b > y.b), a, b);
%! assert (A, true);
%!test
%! a = struct ("a", 1.1, "b", 4.2);  b = struct ("a", 3.1, "b", 2);
%! A = arrayfun (@(x,y) (x.a < y.a) && (x.b > y.b), a, b, "UniformOutput", true);
%! assert (A, true);
%!test
%! a = struct ("a", 1.1, "b", 4.2);  b = struct ("a", 3.1, "b", 2);
%! A = arrayfun (@(x,y) x.a:y.a, a, b, "UniformOutput", false);
%! assert (isequal (A, {[1.1, 2.1, 3.1]}));
%!test
%! A = arrayfun (@(x) mat2str (x), "a", "ErrorHandler", @__arrayfunerror);
%! assert (isfield (A, "identifier"), true);
%! assert (isfield (A, "message"), true);
%! assert (isfield (A, "index"), true);
%! assert (isempty (A.message), false);
%! assert (A.index, 1);
%!test  # Overwriting setting of "UniformOutput" true
%! A = arrayfun (@(x) mat2str (x), "a", "UniformOutput", true, ...
%!               "ErrorHandler", @__arrayfunerror);
%! assert (isfield (A, "identifier"), true);
%! assert (isfield (A, "message"), true);
%! assert (isfield (A, "index"), true);
%! assert (isempty (A.message), false);
%! assert (A.index, 1);

## Input arguments can be of type cell array
%!test
%! A = arrayfun (@(x,y) x{1} < y{1}, {1.1, 4.2}, {3.1, 2});
%! assert (A, [true, false]);
%!test
%! A = arrayfun (@(x,y) x{1} < y{1}, {1.1; 4.2}, {3.1; 2}, "UniformOutput", true);
%! assert (A, [true; false]);
%!test
%! A = arrayfun (@(x,y) x{1} < y{1}, {1.1, 4.2}, {3.1, 2}, "UniformOutput", false);
%! assert (A, {true, false});
%!test
%! A = arrayfun (@(x,y) num2str(x,y), {1.1, 4.2}, {3.1, 2}, "ErrorHandler", @__arrayfunerror);
%! assert ([(isfield (A(1), "identifier")), (isfield (A(2), "identifier"))],
%!         [true, true]);
%! assert ([(isfield (A(1), "message")), (isfield (A(2), "message"))],
%!         [true, true]);
%! assert ([(isfield (A(1), "index")), (isfield (A(2), "index"))],
%!         [true, true]);
%! assert ([(isempty (A(1).message)), (isempty (A(2).message))],
%!         [false, false]);
%! assert ([A(1).index, A(2).index], [1, 2]);
%!test
%! A = arrayfun (@(x,y) num2str (x,y), {1.1, 4.2}, {3.1, 2}, ...
%!               "UniformOutput", true, "ErrorHandler", @__arrayfunerror);
%! assert ([(isfield (A(1), "identifier")), (isfield (A(2), "identifier"))],
%!         [true, true]);
%! assert ([(isfield (A(1), "message")), (isfield (A(2), "message"))],
%!         [true, true]);
%! assert ([(isfield (A(1), "index")), (isfield (A(2), "index"))],
%!         [true, true]);
%! assert ([(isempty (A(1).message)), (isempty (A(2).message))],
%!         [false, false]);
%! assert ([A(1).index, A(2).index], [1, 2]);

## An error should occur if called function does not return requested outputs
%!test <*66642>  # First call returns fewer outputs
%! fail ("[a, b] = arrayfun (@__counterror, [-1, 4])",
%!       "function returned fewer than nargout values");
%!test <*66642>  # Subsequent call returns fewer outputs
%! fail ("[a, b] = arrayfun (@__counterror, [1, -4])",
%!       "function returned fewer than nargout values");
%!test <*66642>  # Non-uniform output
%! fail ("[a, b] = arrayfun (@__counterror, [1, -4], 'UniformOutput', false)",
%!       "function returned fewer than nargout values");
%!test  # It's OK to return more outputs than requested
%! a = arrayfun (@__counterror, [1, -4]);
%! assert (a, [1, -4]);
%! a = arrayfun (@__counterror, [-1, 4]);
%! assert (a, [-1, 4]);
%! arrayfun (@__counterror, [-1, 4]);
%! assert (ans, [-1, 4]);
%! arrayfun (@__counterror, [1, -4]);
%! assert (ans, [1, -4]);
%!
## Testing nargout=0
##  With nargout=0 and UniformOutput=true, either every call returns something,
##  or none does.
%!test <*66642>
%! fail ("arrayfun (@__counterror1, [1, -2])",
%!       "arrayfun: function returned fewer than nargout values");
%!test <*66642>
%! fail ("arrayfun (@__counterror1, [-1, 2])",
%!       "function returned unexpected number of values");
## When nargout=0 and UniformOutput=false, each function call can either
## return something or not.
%!test
%! arrayfun (@__counterror1, [1,-2], "UniformOutput", false);
%! assert (ans, {1, []});
%!test
%! arrayfun (@__counterror1, [-1,2], "UniformOutput", false);
%! assert (ans, {[], 2});
%!
%!function varargout = __fvarg (n)
%!  varargout = num2cell (n:-1:1);
%!endfunction
%!
%!test  # varargout, with number of outputs >= nargout
%! a = arrayfun (@__fvarg, [2, 1, 3]);
%! assert (a, [2, 1, 3]);

## arrayfun hands the function exactly what A(n) would have produced,
## for every type, including the ones it cannot take a shortcut for.
%!test
%! vals = { [1 2 3], single([1 2 3]), int8([-1 2 3]), uint16([1 2 3]), ...
%!          [1+2i, 3, 0.5-1i], single([1+2i, 3]), logical([1 0 1]), ...
%!          "abc", 'abc', {1, 'a', [1 2]}, struct("a", {1, 2, 3}), ...
%!          sparse([1 0 3]), 1:5, eye(3), diag([1 2 3]), ...
%!          int64([1 2 3]), reshape(1:6, 2, 3), {{1, 2}, {3}} };
%! for v = vals
%!   a = v{1};
%!   want = cell (size (a));
%!   for i = 1:numel (a)
%!     want{i} = {typeinfo(a(i)), a(i)};
%!   endfor
%!   got = arrayfun (@(x) {typeinfo(x), x}, a, "UniformOutput", false);
%!   assert (got, want);
%! endfor

## A cell array is passed one 1x1 cell at a time, so a cell array of cells must
## not lose a level of nesting.  This is the one case the type check above
## cannot catch on its own: a bare element of a cell array and a 1x1 slice of
## one are both of type "cell".
%!test
%! c = {{1, 2}, {3}};
%! assert (arrayfun (@(x) numel (x{1}), c), [2, 1]);
%! assert (arrayfun (@(x) x, c, "UniformOutput", false), {{{1, 2}}, {{3}}});

%!function __mktestfun_arrayfun__ (file, varargin)
%!  unwind_protect
%!    fid = fopen (file, "w");
%!    fprintf (fid, "%s\n", varargin{:});
%!  unwind_protect_cleanup
%!    if (fid > 0)
%!      fclose (fid);
%!    endif
%!  end_unwind_protect
%!endfunction

## A simple named function handle repeats overload lookup on every call.
## The first overload removes its own directory from the load path, so the
## second arrayfun iteration must find the next overload.
%!test
%! old_path = path ();
%! tmp_dir = tempname ();
%! first_dir = fullfile (tmp_dir, "first");
%! second_dir = fullfile (tmp_dir, "second");
%! first_method_dir = fullfile (first_dir, "@double");
%! second_method_dir = fullfile (second_dir, "@double");
%! unwind_protect
%!   mkdir (tmp_dir);
%!   mkdir (first_dir);
%!   mkdir (second_dir);
%!   mkdir (first_method_dir);
%!   mkdir (second_method_dir);
%!   __mktestfun_arrayfun__ (fullfile (tmp_dir, "__arrayfun_relookup__.m"),
%!                           "function y = __arrayfun_relookup__ (x)",
%!                           "  y = 0;",
%!                           "endfunction");
%!   __mktestfun_arrayfun__ (fullfile (first_method_dir,
%!                                     "__arrayfun_relookup__.m"),
%!                           "function y = __arrayfun_relookup__ (x)",
%!                           "  persistent removed = false;",
%!                           "  if (! removed)",
%!                           ["    rmpath (fileparts (fileparts " ...
%!                            "(mfilename ('fullpath'))));"],
%!                           "    removed = true;",
%!                           "  endif",
%!                           "  y = 1;",
%!                           "endfunction");
%!   __mktestfun_arrayfun__ (fullfile (second_method_dir,
%!                                     "__arrayfun_relookup__.m"),
%!                           "function y = __arrayfun_relookup__ (x)",
%!                           "  y = 2;",
%!                           "endfunction");
%!   addpath (tmp_dir);
%!   addpath (second_dir);
%!   addpath (first_dir);
%!   clear __arrayfun_relookup__;
%!   f = @__arrayfun_relookup__;
%!   assert (arrayfun (f, [1, 2]), [1, 2]);
%! unwind_protect_cleanup
%!   clear f;
%!   clear __arrayfun_relookup__;
%!   path (old_path);
%!   confirm_recursive_rmdir (false, "local");
%!   if (exist (tmp_dir, "dir"))
%!     rmdir (tmp_dir, "s");
%!   endif
%! end_unwind_protect

## Indexing a sparse matrix yields a sparse matrix, not a full scalar.
%!assert (arrayfun (@issparse, sparse ([1 0 3])), [true, true, true])

## A double-quoted string stays double-quoted, a single-quoted one
## single-quoted.
%!test
%! dq = arrayfun (@(c) c, "abc", "UniformOutput", false);
%! sq = arrayfun (@(c) c, 'abc', "UniformOutput", false);
%! assert (typeinfo (dq{1}), typeinfo ("a"));
%! assert (typeinfo (sq{1}), typeinfo ('a'));

*/

static void
do_num2cell_helper (const dim_vector& dv,
                    const Array<int>& dimv,
                    dim_vector& celldv, dim_vector& arraydv,
                    Array<int>& perm)
{
  int dvl = dimv.numel ();
  int maxd = dv.ndims ();
  celldv = dv;
  for (int i = 0; i < dvl; i++)
    maxd = std::max (maxd, dimv(i));
  if (maxd > dv.ndims ())
    celldv.resize (maxd, 1);
  arraydv = celldv;

  OCTAVE_LOCAL_BUFFER_INIT (bool, sing, maxd, false);

  perm.clear (maxd, 1);
  for (int i = 0; i < dvl; i++)
    {
      int k = dimv(i) - 1;
      if (k < 0)
        error ("num2cell: dimension indices must be positive");

      if (i > 0 && k < dimv(i-1) - 1)
        error ("num2cell: dimension indices must be strictly increasing");

      sing[k] = true;
      perm(i) = k;
    }

  for (int k = 0, i = dvl; k < maxd; k++)
    if (! sing[k])
      perm(i++) = k;

  for (int i = 0; i < maxd; i++)
    if (sing[i])
      celldv(i) = 1;
    else
      arraydv(i) = 1;
}

template <typename NDA>
static inline typename NDA::element_type
do_num2cell_elem (const NDA& array, octave_idx_type i)
{ return array(i); }

static inline Cell
do_num2cell_elem (const Cell& array, octave_idx_type i)
{ return Cell (array(i)); }

template <typename NDA>
static Cell
do_num2cell (const NDA& array, const Array<int>& dimv)
{
  if (dimv.isempty ())
    {
      Cell retval (array.dims ());
      octave_idx_type nel = array.numel ();
      for (octave_idx_type i = 0; i < nel; i++)
        retval.xelem (i) = do_num2cell_elem (array, i);

      return retval;
    }
  else
    {
      dim_vector celldv, arraydv;
      Array<int> perm;
      do_num2cell_helper (array.dims (), dimv, celldv, arraydv, perm);

      NDA parray = array.permute (perm);

      octave_idx_type nela = arraydv.numel ();
      octave_idx_type nelc = celldv.numel ();
      parray = parray.reshape (dim_vector (nela, nelc));

      Cell retval (celldv);
      for (octave_idx_type i = 0; i < nelc; i++)
        {
          retval.xelem (i) = NDA (parray.column (i).reshape (arraydv));
        }

      return retval;
    }
}

// FIXME: this is a mess, but if a size method for the object exists,
// we have to call it to get the size of the object instead of using the
// internal dims method.

static dim_vector
get_object_dims (octave_value& obj)
{
  dim_vector retval;

  Matrix m = obj.size ();

  int n = m.numel ();

  retval.resize (n);

  for (int i = 0; i < n; i++)
    retval(i) = m(i);

  return retval;
}

static Cell
do_object2cell (const octave_value& obj, const Array<int>& dimv)
{
  Cell retval;

  // FIXME: this copy is only needed because the octave_value::size
  // method is not const.
  octave_value array = obj;

  if (! dimv.isempty ())
    error ("num2cell (A, dim) not implemented for class objects");

  const dim_vector& dv = get_object_dims (array);

  retval.resize (dv);

  octave_value_list idx (1);

  for (octave_idx_type i = 0; i < dv.numel (); i++)
    {
      octave_quit ();

      idx(0) = double (i+1);

      retval.xelem (i) = array.single_subsref ("(", idx);
    }

  return retval;
}

DEFUN (num2cell, args, ,
       doc: /* -*- texinfo -*-
@deftypefn  {} {@var{C} =} num2cell (@var{A})
@deftypefnx {} {@var{C} =} num2cell (@var{A}, @var{dim})
Convert the numeric matrix @var{A} to a cell array.

When no @var{dim} is specified, each element of @var{A} becomes a 1x1 element
in the output @var{C}.

If @var{dim} is defined then individual elements of @var{C} contain all of the
elements from @var{A} along the specified dimension.  @var{dim} may also be a
vector of dimensions with the same rule applied.

For example:

@example
@group
x = [1,2;3,4]
@xresult{}
    1    2
    3    4
@end group

@group
## each element of A becomes a 1x1 element of C
num2cell (x)
   @xresult{}
      @{
        [1,1] = 1
        [2,1] = 3
        [1,2] = 2
        [2,2] = 4
      @}
@end group
@group
## all rows (dim 1) of A appear in each element of C
num2cell (x, 1)
   @xresult{}
      @{
        [1,1] =
           1
           3
        [1,2] =
           2
           4
      @}
@end group
@group
## all columns (dim 2) of A appear in each element of C
num2cell (x, 2)
   @xresult{}
      @{
        [1,1] =
           1   2
        [2,1] =
           3   4
      @}
@end group
@group
## all rows and cols appear in each element of C
## (hence, only 1 output)
num2cell (x, [1, 2])
   @xresult{}
      @{
        [1,1] =
           1   2
           3   4
      @}
@end group
@end example

@seealso{mat2cell}
@end deftypefn */)
{
  int nargin = args.length ();

  if (nargin < 1 || nargin > 2)
    print_usage ();

  octave_value retval;

  octave_value array = args(0);

  Array<int> dimv;
  if (nargin > 1)
    dimv = args(1).int_vector_value (true);

  // An object, even a member of an enumeration class derived from a
  // built-in class, stays an object.

  if (array.isobject ())
    retval = do_object2cell (array, dimv);
  else if (array.islogical ())
    retval = do_num2cell (array.bool_array_value (), dimv);
  else if (array.is_char_matrix ())
    retval = do_num2cell (array.char_array_value (), dimv);
  else if (array.isnumeric ())
    {
      if (array.isinteger ())
        {
          if (array.is_int8_type ())
            retval = do_num2cell (array.int8_array_value (), dimv);
          else if (array.is_int16_type ())
            retval = do_num2cell (array.int16_array_value (), dimv);
          else if (array.is_int32_type ())
            retval = do_num2cell (array.int32_array_value (), dimv);
          else if (array.is_int64_type ())
            retval = do_num2cell (array.int64_array_value (), dimv);
          else if (array.is_uint8_type ())
            retval = do_num2cell (array.uint8_array_value (), dimv);
          else if (array.is_uint16_type ())
            retval = do_num2cell (array.uint16_array_value (), dimv);
          else if (array.is_uint32_type ())
            retval = do_num2cell (array.uint32_array_value (), dimv);
          else if (array.is_uint64_type ())
            retval = do_num2cell (array.uint64_array_value (), dimv);
        }
      else if (array.iscomplex ())
        {
          if (array.is_single_type ())
            retval = do_num2cell (array.float_complex_array_value (), dimv);
          else
            retval = do_num2cell (array.complex_array_value (), dimv);
        }
      else
        {
          if (array.is_single_type ())
            retval = do_num2cell (array.float_array_value (), dimv);
          else
            retval = do_num2cell (array.array_value (), dimv);
        }
    }
  else if (array.isstruct ())
    retval = do_num2cell (array.map_value (), dimv);
  else if (array.iscell ())
    retval = do_num2cell (array.cell_value (), dimv);
  else
    err_wrong_type_arg ("num2cell", array);

  return retval;
}

/*
%!assert (num2cell ([1,2;3,4]), {1,2;3,4})
%!assert (num2cell ([1,2;3,4], 1), {[1;3],[2;4]})
%!assert (num2cell ([1,2;3,4], 2), {[1,2];[3,4]})
*/

static bool
mat2cell_mismatch (const dim_vector& dv,
                   const Array<octave_idx_type> *d, int nd)
{
  for (int i = 0; i < nd; i++)
    {
      octave_idx_type s = 0;
      for (octave_idx_type j = 0; j < d[i].numel (); j++)
        s += d[i](j);

      octave_idx_type r = (i < dv.ndims () ? dv(i) : 1);

      if (s != r)
        error ("mat2cell: mismatch on dimension %d (%" OCTAVE_IDX_TYPE_FORMAT
               " != %" OCTAVE_IDX_TYPE_FORMAT ")", i+1, r, s);
    }

  return false;
}

template <typename container>
static void
prepare_idx (container *idx, int idim, int nd,
             const Array<octave_idx_type> *d)
{
  octave_idx_type nidx = (idim < nd ? d[idim].numel () : 1);
  if (nidx == 1)
    idx[0] = idx_vector::colon;
  else
    {
      octave_idx_type l = 0;
      for (octave_idx_type i = 0; i < nidx; i++)
        {
          octave_idx_type u = l + d[idim](i);
          idx[i] = idx_vector (l, u);
          l = u;
        }
    }
}

// 2-D specialization, works for Array, Sparse and octave_map.
// Uses 1-D or 2-D indexing.

template <typename Array2D>
static Cell
do_mat2cell_2d (const Array2D& a, const Array<octave_idx_type> *d, int nd)
{
  Cell retval;

  panic_unless (nd == 1 || nd == 2);
  panic_unless (a.ndims () == 2);

  if (mat2cell_mismatch (a.dims (), d, nd))
    return retval;

  octave_idx_type nridx = d[0].numel ();
  octave_idx_type ncidx = (nd == 1 ? 1 : d[1].numel ());
  retval.clear (nridx, ncidx);

  int ivec = -1;
  if (a.rows () > 1 && a.cols () == 1 && ncidx == 1)
    ivec = 0;
  else if (a.rows () == 1 && nridx == 1 && nd == 2)
    ivec = 1;

  if (ivec >= 0)
    {
      // Vector split.  Use 1-D indexing.
      octave_idx_type l = 0;
      octave_idx_type nidx = (ivec == 0 ? nridx : ncidx);
      for (octave_idx_type i = 0; i < nidx; i++)
        {
          octave_idx_type u = l + d[ivec](i);
          if constexpr (std::is_same_v<Array2D, Cell>)
            retval.xelem (i) = Cell (a.index (idx_vector (l, u)));
          else
            retval.xelem (i) = a.index (idx_vector (l, u));
          l = u;
        }
    }
  else
    {
      // General 2-D case.  Use 2-D indexing.
      OCTAVE_LOCAL_BUFFER (idx_vector, ridx, nridx);
      prepare_idx (ridx, 0, nd, d);

      OCTAVE_LOCAL_BUFFER (idx_vector, cidx, ncidx);
      prepare_idx (cidx, 1, nd, d);

      for (octave_idx_type j = 0; j < ncidx; j++)
        for (octave_idx_type i = 0; i < nridx; i++)
          {
            octave_quit ();

            if constexpr (std::is_same_v<Array2D, Cell>)
              retval.xelem (i, j) = Cell (a.index (ridx[i], cidx[j]));
            else
              retval.xelem (i, j) = a.index (ridx[i], cidx[j]);
          }
    }

  return retval;
}

// N-D case.  Works for Arrays and octave_map.
// Uses N-D indexing.

template <typename ArrayND>
Cell
do_mat2cell_nd (const ArrayND& a, const Array<octave_idx_type> *d, int nd)
{
  Cell retval;

  panic_unless (nd >= 1);

  if (mat2cell_mismatch (a.dims (), d, nd))
    return retval;

  // For each dimension, count the number of partitions specified.
  // For example, "mat2cell (A, [1 1 1], [2 2])" has 3 partitions on dim1
  // and 2 partitions on dim2.  Number of dimension (nd) is 2 for this example.
  dim_vector retdv = dim_vector::alloc (nd);
  OCTAVE_LOCAL_BUFFER (octave_idx_type, nidx, nd);
  octave_idx_type idxtot = 0;   // Number of idx operations.  5 in example.
  for (int i = 0; i < nd; i++)
    {
      retdv(i) = nidx[i] = d[i].numel ();
      idxtot += nidx[i];
    }

  if (nd == 1)
    retdv(1) = 1;        // All Octave arrays have at least two dimensions.
  retval.clear (retdv);  // Resize retval based on calculated partitions.

  OCTAVE_LOCAL_BUFFER (idx_vector, xidx, idxtot);
  OCTAVE_LOCAL_BUFFER (idx_vector *, idx, nd);

  // Loop over all dimensions (specified partitions) and prepare an idx_vector
  // to retrieve the requested elements.  The partitions are specified in
  // input parameter 'd' which is an Array of octave_idx_type.  In the example,
  // d[0] = [1 1 1].
  idxtot = 0;
  for (int i = 0; i < nd; i++)
    {
      idx[i] = xidx + idxtot;
      prepare_idx (idx[i], i, nd, d);
      idxtot += nidx[i];
    }

  OCTAVE_LOCAL_BUFFER_INIT (octave_idx_type, ridx, nd, 0);
  // Declare array of index vectors which will perform indexing.
  // Initialize to magic colon (':') so that dimensions that are not actually
  // specified will be collapsed.
  Array<idx_vector> ra_idx (dim_vector (1, std::max (nd, a.ndims ())),
                            idx_vector::colon);

  const octave_idx_type retnumel = retval.numel ();
  for (octave_idx_type j = 0; j < retnumel; j++)
    {
      octave_quit ();

      // Copy prepared indices for this iteration to ra_idx.
      for (int i = 0; i < nd; i++)
        ra_idx.xelem (i) = idx[i][ridx[i]];

      // Perform indexing operation and store in output retval.
      if constexpr (std::is_same_v<ArrayND, Cell>)
        retval.xelem (j) = Cell (a.index (ra_idx));
      else
        retval.xelem (j) = a.index (ra_idx);

      // DO NOT increment on last loop because it will overflow past
      // declared size of ridx (bug #63682).
      if (j < (retnumel - 1))
        retdv.increment_index (ridx);
    }

  return retval;
}

// Dispatcher.
template <typename ArrayND>
Cell
do_mat2cell (const ArrayND& a, const Array<octave_idx_type> *d, int nd)
{
  if (a.ndims () == 2 && nd <= 2)
    return do_mat2cell_2d (a, d, nd);
  else
    return do_mat2cell_nd (a, d, nd);
}

// General case.  Works for any class supporting do_index_op.
// Uses N-D indexing.

Cell
do_mat2cell (octave_value& a, const Array<octave_idx_type> *d, int nd)
{
  Cell retval;

  panic_unless (nd >= 1);

  if (mat2cell_mismatch (a.dims (), d, nd))
    return retval;

  dim_vector rdv = dim_vector::alloc (nd);
  OCTAVE_LOCAL_BUFFER (octave_idx_type, nidx, nd);
  octave_idx_type idxtot = 0;
  for (int i = 0; i < nd; i++)
    {
      rdv(i) = nidx[i] = d[i].numel ();
      idxtot += nidx[i];
    }

  retval.clear (rdv);

  OCTAVE_LOCAL_BUFFER (octave_value, xidx, idxtot);
  OCTAVE_LOCAL_BUFFER (octave_value *, idx, nd);

  idxtot = 0;
  for (int i = 0; i < nd; i++)
    {
      idx[i] = xidx + idxtot;
      prepare_idx (idx[i], i, nd, d);
      idxtot += nidx[i];
    }

  OCTAVE_LOCAL_BUFFER_INIT (octave_idx_type, ridx, nd, 0);
  octave_value_list ra_idx (std::max (nd, a.ndims ()),
                            octave_value::magic_colon_t);

  for (octave_idx_type j = 0; j < retval.numel (); j++)
    {
      octave_quit ();

      for (int i = 0; i < nd; i++)
        ra_idx(i) = idx[i][ridx[i]];

      retval.xelem (j) = a.index_op (ra_idx);

      rdv.increment_index (ridx);
    }

  return retval;
}

DEFUN (mat2cell, args, ,
       doc: /* -*- texinfo -*-
@deftypefn  {} {@var{C} =} mat2cell (@var{A}, @var{dim1}, @var{dim2}, @dots{}, @var{dimi}, @dots{}, @var{dimn})
@deftypefnx {} {@var{C} =} mat2cell (@var{A}, @var{rowdim})
Convert the matrix @var{A} to a cell array @var{C}.

Each dimension argument (@var{dim1}, @var{dim2}, etc.@:) is a vector of
integers which specifies how to divide that dimension's elements amongst the
new elements in the output @var{C}.  The number of elements in the @var{i}-th
dimension is @code{size (@var{A}, @var{i})}.  Because all elements in @var{A}
must be partitioned, there is a requirement that @code{sum (@var{dimi}) == size
(@var{A}, i)}.  The size of the output cell @var{C} is numel (@var{dim1}) x
numel (@var{dim2}) x @dots{} x numel (@var{dimn}).

Given a single dimensional argument, @var{rowdim}, the output is divided into
rows as specified.  All other dimensions are not divided and thus all
columns (dim 2), pages (dim 3), etc.@: appear in each output element.

Examples

@example
@group
x = reshape (1:12, [3, 4])'
@xresult{}
    1    2    3
    4    5    6
    7    8    9
   10   11   12
@end group

@group
## The 4 rows (dim1) are divided in to two cell elements
## with 2 rows each.
## The 3 cols (dim2) are divided in to three cell elements
## with 1 col each.
mat2cell (x, [2,2], [1,1,1])
@xresult{}
@{
  [1,1] =
     1
     4
  [2,1] =
      7
     10
  [1,2] =
     2
     5
  [2,2] =
      8
     11
  [1,3] =
     3
     6
  [2,3] =
      9
     12
@}
@end group

@group
## The 4 rows (dim1) are divided in to two cell elements
## with a 3/1 split.
## All columns appear in each output element.
mat2cell (x, [3,1])
@xresult{}
@{
  [1,1] =

     1   2   3
     4   5   6
     7   8   9

  [2,1] =

     10   11   12
@}
@end group
@end example

@seealso{num2cell, cell2mat}
@end deftypefn */)
{
  int nargin = args.length ();

  if (nargin < 2)
    print_usage ();

  octave_value retval;

  // Prepare indices.
  OCTAVE_LOCAL_BUFFER (Array<octave_idx_type>, d, nargin-1);

  for (int i = 1; i < nargin; i++)
    d[i-1] = args(i).octave_idx_type_vector_value (true);

  octave_value a = args(0);
  bool sparse = a.issparse ();
  if (sparse && nargin > 3)
    error ("mat2cell: sparse arguments only support 2-D indexing");

  // An object, even a member of an enumeration class derived from a
  // built-in class, is split as an object.

  switch (a.isobject () ? btyp_unknown : a.builtin_type ())
    {
    case btyp_double:
      {
        if (sparse)
          retval = do_mat2cell_2d (a.sparse_matrix_value (), d, nargin-1);
        else
          retval = do_mat2cell (a.array_value (), d, nargin - 1);
      }
      break;

    case btyp_complex:
      {
        if (sparse)
          retval = do_mat2cell_2d (a.sparse_complex_matrix_value (), d,
                                   nargin-1);
        else
          retval = do_mat2cell (a.complex_array_value (), d, nargin - 1);
      }
      break;

#define BTYP_BRANCH(X, Y)                                       \
      case btyp_ ## X:                                          \
        retval = do_mat2cell (a.Y ## _value (), d, nargin - 1); \
        break

      BTYP_BRANCH (float, float_array);
      BTYP_BRANCH (float_complex, float_complex_array);
      BTYP_BRANCH (bool, bool_array);
      BTYP_BRANCH (char, char_array);

      BTYP_BRANCH (int8,  int8_array);
      BTYP_BRANCH (int16, int16_array);
      BTYP_BRANCH (int32, int32_array);
      BTYP_BRANCH (int64, int64_array);
      BTYP_BRANCH (uint8,  uint8_array);
      BTYP_BRANCH (uint16, uint16_array);
      BTYP_BRANCH (uint32, uint32_array);
      BTYP_BRANCH (uint64, uint64_array);

      BTYP_BRANCH (cell, cell);
      BTYP_BRANCH (struct, map);

#undef BTYP_BRANCH

    case btyp_func_handle:
      err_wrong_type_arg ("mat2cell", a);
      break;

    default:
      retval = do_mat2cell (a, d, nargin-1);
      break;
    }

  return retval;
}

/*
%!test
%! x = reshape (1:20, 5, 4);
%! c = mat2cell (x, [3,2], [3,1]);
%! assert (c, {[1,6,11;2,7,12;3,8,13],[16;17;18];[4,9,14;5,10,15],[19;20]});

%!test
%! x = "abcdefghij";
%! c = mat2cell (x, 1, [0,4,2,0,4,0]);
%! empty1by0str = resize ("", 1, 0);
%! assert (c, {empty1by0str,"abcd","ef",empty1by0str,"ghij",empty1by0str});

## Omitted input for trailing dimensions means not splitting on them.
%!test <*63682>
%! x = reshape (1:16, 4, 2, 2);
%! c1 = mat2cell (x, [2, 2], 2, 2);
%! c2 = mat2cell (x, [2, 2]);
%! assert (c1, c2);
%! assert (c1, {cat(3, [1,5;2,6], [9,13;10,14]); ...
%!              cat(3, [3,7;4,8], [11,15;12,16])});
*/

// FIXME: it would be nice to allow ranges being handled without a conversion.
template <typename NDA>
static Cell
do_cellslices_nda (const NDA& array,
                   const Array<octave_idx_type>& lb,
                   const Array<octave_idx_type>& ub,
                   int dim = -1)
{
  octave_idx_type n = lb.numel ();
  Cell retval (1, n);
  if (array.isvector () && (dim == -1
                            || (dim == 0 && array.columns () == 1)
                            || (dim == 1 && array.rows () == 1)))
    {
      for (octave_idx_type i = 0; i < n; i++)
        retval.xelem (i) = array.index (idx_vector (lb(i) - 1, ub(i)));
    }
  else
    {
      const dim_vector dv = array.dims ();
      int ndims = dv.ndims ();
      if (dim < 0)
        dim = dv.first_non_singleton ();
      ndims = std::max (ndims, dim + 1);

      Array<idx_vector> idx (dim_vector (ndims, 1), idx_vector::colon);

      for (octave_idx_type i = 0; i < n; i++)
        {
          idx(dim) = idx_vector (lb(i) - 1, ub(i));
          retval.xelem (i) = array.index (idx);
        }
    }

  return retval;
}

DEFUN (cellslices, args, ,
       doc: /* -*- texinfo -*-
@deftypefn {} {@var{sl} =} cellslices (@var{x}, @var{lb}, @var{ub}, @var{dim})
Given an array @var{x}, this function produces a cell array of slices from
the array determined by the index vectors @var{lb}, @var{ub}, for lower and
upper bounds, respectively.

In other words, it is equivalent to the following code:

@example
@group
n = length (lb);
sl = cell (1, n);
for i = 1:length (lb)
  sl@{i@} = x(:,@dots{},lb(i):ub(i),@dots{},:);
endfor
@end group
@end example

The position of the index is determined by @var{dim}.  If not specified,
slicing is done along the first non-singleton dimension.
@seealso{cell2mat, cellindexmat, cellfun}
@end deftypefn */)
{
  int nargin = args.length ();

  if (nargin < 3 || nargin > 4)
    print_usage ();

  octave_value x = args(0);
  Array<octave_idx_type> lb = args(1).octave_idx_type_vector_value ();
  Array<octave_idx_type> ub = args(2).octave_idx_type_vector_value ();
  int dim = -1;
  if (nargin == 4)
    {
      dim = args(3).int_value () - 1;
      if (dim < 0)
        error ("cellslices: DIM must be a valid dimension");
    }

  if (lb.numel () != ub.numel ())
    error ("cellslices: the lengths of LB and UB must match");

  Cell retcell;
  if (! x.issparse () && x.is_matrix_type ())
    {
      // specialize for some dense arrays.
      if (x.islogical ())
        retcell = do_cellslices_nda (x.bool_array_value (),
                                     lb, ub, dim);
      else if (x.is_char_matrix ())
        retcell = do_cellslices_nda (x.char_array_value (),
                                     lb, ub, dim);
      else if (x.isinteger ())
        {
          if (x.is_int8_type ())
            retcell = do_cellslices_nda (x.int8_array_value (),
                                         lb, ub, dim);
          else if (x.is_int16_type ())
            retcell = do_cellslices_nda (x.int16_array_value (),
                                         lb, ub, dim);
          else if (x.is_int32_type ())
            retcell = do_cellslices_nda (x.int32_array_value (),
                                         lb, ub, dim);
          else if (x.is_int64_type ())
            retcell = do_cellslices_nda (x.int64_array_value (),
                                         lb, ub, dim);
          else if (x.is_uint8_type ())
            retcell = do_cellslices_nda (x.uint8_array_value (),
                                         lb, ub, dim);
          else if (x.is_uint16_type ())
            retcell = do_cellslices_nda (x.uint16_array_value (),
                                         lb, ub, dim);
          else if (x.is_uint32_type ())
            retcell = do_cellslices_nda (x.uint32_array_value (),
                                         lb, ub, dim);
          else if (x.is_uint64_type ())
            retcell = do_cellslices_nda (x.uint64_array_value (),
                                         lb, ub, dim);
        }
      else if (x.iscomplex ())
        {
          if (x.is_single_type ())
            retcell = do_cellslices_nda (x.float_complex_array_value (),
                                         lb, ub, dim);
          else
            retcell = do_cellslices_nda (x.complex_array_value (),
                                         lb, ub, dim);
        }
      else
        {
          if (x.is_single_type ())
            retcell = do_cellslices_nda (x.float_array_value (),
                                         lb, ub, dim);
          else
            retcell = do_cellslices_nda (x.array_value (),
                                         lb, ub, dim);
        }
    }
  else
    {
      // generic code.
      octave_idx_type n = lb.numel ();
      retcell = Cell (1, n);
      const dim_vector dv = x.dims ();
      int ndims = dv.ndims ();
      if (dim < 0)
        dim = dv.first_non_singleton ();
      ndims = std::max (ndims, dim + 1);
      octave_value_list idx (ndims, octave_value::magic_colon_t);
      for (octave_idx_type i = 0; i < n; i++)
        {
          idx(dim) = range<double> (lb(i), ub(i));
          retcell.xelem (i) = x.index_op (idx);
        }
    }

  return ovl (retcell);
}

/*
%!test
%! m = [1, 2, 3, 4; 5, 6, 7, 8; 9, 10, 11, 12];
%! c = cellslices (m, [1, 2], [2, 3], 2);
%! assert (c, {[1, 2; 5, 6; 9, 10], [2, 3; 6, 7; 10, 11]});
*/

DEFUN (cellindexmat, args, ,
       doc: /* -*- texinfo -*-
@deftypefn {} {@var{y} =} cellindexmat (@var{x}, @var{varargin})
Perform indexing of matrices in a cell array.

Given a cell array of matrices @var{x}, this function computes

@example
@group
Y = cell (size (X));
for i = 1:numel (X)
  Y@{i@} = X@{i@}(varargin@{1@}, varargin@{2@}, @dots{}, varargin@{N@});
endfor
@end group
@end example

The indexing arguments may be scalar (@code{2}), arrays (@code{[1, 3]}),
ranges (@code{1:3}), or the colon operator (@qcode{":"}).  However, the
indexing keyword @code{end} is not available.
@seealso{cellslices, cellfun}
@end deftypefn */)
{
  if (args.length () == 0)
    print_usage ();

  const Cell x = args(0).xcell_value ("cellindexmat: X must be a cell");

  Cell y (x.dims ());
  octave_idx_type nel = x.numel ();
  octave_value_list idx = args.slice (1, args.length () - 1);

  for (octave_idx_type i = 0; i < nel; i++)
    {
      octave_quit ();

      octave_value tmp = x(i);

      y.xelem (i) = tmp.index_op (idx);
    }

  return octave_value (y);
}

OCTAVE_END_NAMESPACE(octave)
