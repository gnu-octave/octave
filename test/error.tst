########################################################################
##
## Copyright (C) 2006-2026 The Octave Project Developers
##
## See the file COPYRIGHT.md in the top-level directory of this
## distribution or <https://octave.org/copyright/>.
##
## This file is part of Octave.
##
## Octave is free software: you can redistribute it and/or modify it
## under the terms of the GNU General Public License as published by
## the Free Software Foundation, either version 3 of the License, or
## (at your option) any later version.
##
## Octave is distributed in the hope that it will be useful, but
## WITHOUT ANY WARRANTY; without even the implied warranty of
## MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
## GNU General Public License for more details.
##
## You should have received a copy of the GNU General Public License
## along with Octave; see the file COPYING.  If not, see
## <https://www.gnu.org/licenses/>.
##
########################################################################

## Test %!error usage

%!function g ()
%!  error ("foo");
%!endfunction
%!function f ()
%!  g ();
%!endfunction
%!error <foo> f ()

%!function g ()
%!  error ("foo\n");
%!endfunction
%!function f ()
%!  g
%!endfunction
%!error <foo> f ()

%!error error ()

%!error <foo> error ("foo\n")

## Errors from err_wrong_type_arg should include the calling functions.
%!function g (a)
%!  sprintf ("bad value %d", a(1));
%!endfunction
%!function f ()
%!  g ({1, 2, 3});
%!endfunction
%!test
%! try
%!   f ();
%! catch err
%! end_try_catch
%! assert (err.message, "sprintf: wrong type argument 'cell'");
%! assert ({err.stack(1:2).name}, {"g", "f"});

## An empty callback result should retain the solver's caller in the trace.
%!function check_solver_error (solver, varargin)
%!  try
%!    solver (varargin{:});
%!  catch err
%!  end_try_catch
%!  name = func2str (solver);
%!  assert (err.message, [name, ": evaluation of user-supplied function failed"]);
%!  assert (err.stack(1).name, "check_solver_error");
%!endfunction
%!test
%! check_solver_error (@lsode, @(x, t) [], 1, [0, 1]);
%!test
%! check_solver_error (@dassl, @(x, xdot, t) [], 1, 0, [0, 1]);

## Keep the callback's diagnostic, identifier, and stack with the solver name.
%!function y = diverged (x, t)
%!  error ("model:diverged", "x = %g is out of range", x);
%!endfunction
%!function run_model ()
%!  lsode (@diverged, 1, [0, 1]);
%!endfunction
%!test
%! try
%!   run_model ();
%! catch err
%! end_try_catch
%! assert (err.identifier, "model:diverged");
%! assert (err.message, ["lsode: evaluation of user-supplied function failed\n", ...
%!                       "error: x = 1 is out of range"]);
%! assert ({err.stack(1:2).name}, {"diverged", "run_model"});

%!test
%! try
%!   quad (@(x) error ("invalid integrand g{1}"), 0, 1);
%! catch err
%! end_try_catch
%! assert (err.identifier, "");
%! assert (err.message, ["quad: evaluation of user-supplied function failed\n", ...
%!                       "error: invalid integrand g{1}"]);

## An indexing error in the callback must not be attributed to the handle s.
%!function call_dassl ()
%!  s = @dassl;
%!  s (@sparse, 0, 0, [0, 1]);
%!endfunction
%!test
%! try
%!   sparse (0, 0, 0);
%! catch cause
%! end_try_catch
%! try
%!   call_dassl ();
%! catch err
%! end_try_catch
%! assert (err.identifier, "Octave:invalid-index");
%! assert (err.message, ["dassl: evaluation of user-supplied function failed\n", ...
%!                       "error: ", cause.message]);
%! assert (err.stack(1).name, "call_dassl");

## If formatting fails, keep the template and the formatter's traceback.
%!function testfun (value)
%!  error ('this expects a number: %d', value);
%!endfunction
%!test
%! try
%!   testfun ({1});
%! catch err
%! end_try_catch
%! assert (err.message, ["this expects a number: %d\n", ...
%!                       "error: sprintf: wrong type argument 'cell'"]);
%! assert (err.identifier, "");
%! assert (err.stack(1).name, "testfun");
%! assert (err.stack(1).line, 2);

## Use the caller's identifier when the formatter supplies none.
%!function check_format_error (f)
%!  try
%!    f ("test:badvalue", "bad value {%d}\n", struct ());
%!  catch err
%!  end_try_catch
%!  assert (err.message, ["bad value {%d}\n", ...
%!                        "error: sprintf: wrong type argument 'scalar struct'"]);
%!  assert (err.identifier, "test:badvalue");
%!  assert (err.stack(1).name, "check_format_error");
%!endfunction
%!test
%! check_format_error (@error);
%!test
%! check_format_error (@warning);

## An error raised during formatting keeps its own identifier.
%!test
%! warning ("error", "Octave:charmat-truncated", "local");
%! try
%!   error ("test:badvalue", ["%d"; "%d"], 1);
%! catch err
%! end_try_catch
%! assert (err.identifier, "Octave:charmat-truncated");

## Test %!warning usage

%!function g ()
%!  warning ("foo");
%!endfunction
%!function f ()
%!  g;
%!endfunction
%!warning <foo> f ()

%!test
%! st.identifier = "backtrace";
%! ws = warning ("query", "backtrace");
%! warning ("on", "backtrace");
%! st.state = "on";
%! assert (warning ("query", "backtrace"), st);
%! warning ("off", "backtrace");
%! st.state = "off";
%! assert (warning ("query", "backtrace"), st);
%! warning (ws.state, "backtrace");

%!test
%! saved_opts = warning ();
%! saved_id = {saved_opts.identifier};
%! saved_state = {saved_opts.state};
%! warning ("off", "all");
%! assert (warning (), struct ("identifier", {"all"}, "state", {"off"}));
%! warning ("off", "all");
%! warning (saved_opts);
%! t1_opts = struct ("identifier", {"foo:bar"}, "state", {"off"});
%! t1_id = {t1_opts.identifier};
%! t1_state = {t1_opts.state};
%! warning (t1_opts);
%! t2_opts = struct ("identifier", [saved_id, t1_id], "state", [saved_state, t1_state]);
%! assert (warning (), t2_opts);
%! warning ("off", "all");
%! warning (saved_opts);

## Bug 36393

%!test
%! w0 = warning;
%! warnoffId = "MATLAB:singularMatrix";
%! warnstat = warning ("query", warnoffId);
%! warnoff = warnstat;
%! warnoff.state = "off";
%! warning (warnoff);  # update warning status
%! warning (warnstat); # reset warning status
%! w = warning;
%! assert (w, w0);

%!error <ERR struct must contain the fields> rethrow (struct ())

%!error <STACK struct must contain the fields>
%! rethrow (struct ("message", "foo", "identifier", "", "stack", struct ()))

%!test
%! try
%!   union ({'a'}, 1);
%! catch
%!   x = lasterror ();
%!   try
%!     rethrow (lasterror ());
%!   catch
%!     assert (x, lasterror ());
%!   end_try_catch
%! end_try_catch

%!test
%! try
%!   union ({'a'}, 1);
%! catch
%!   x = lasterror ();
%!   try
%!     y = struct ("message", "msg", "identifier", "", "stack",
%!                 struct ("file", "foo.m", "name", "foo", "line", 13));
%!     rethrow (y);
%!   catch
%!     stk = y.stack;
%!     [stk.column] = deal (-1);
%!     y.stack = stk;
%!     assert (y, lasterror ());
%!   end_try_catch
%! end_try_catch
