########################################################################
##
## Copyright (C) 2026 The Octave Project Developers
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

%!test <*68121>
%! a = isequal_oldstyle_68121 (1);
%! b = isequal_oldstyle_68121 (2);
%! assert (isequal (a, b));
%! assert (isequal ({a}, {b}));
%! assert (isequal ({5}, {a}));
%! assert (isequal ({a}, {5}));
%! assert (isequal (struct ("f", a), struct ("f", b)));
%! assert (isequal (struct ("f", 5), struct ("f", a)));
%! assert (isequal (struct ("f", a), struct ("f", 5)));
%! assert (! builtin ("isequal", {5}, {a}));
%! assert (! isequaln (a, b));
%! assert (! isequaln ({a}, {b}));
%! assert (! isequaln ({5}, {a}));
%! assert (! isequaln ({a}, {5}));

%!test <*68121>
%! a = isequaln_oldstyle_68121 (1);
%! b = isequaln_oldstyle_68121 (2);
%! assert (! isequal (a, b));
%! assert (! isequal ({a}, {b}));
%! assert (! isequal ({5}, {a}));
%! assert (! isequal ({a}, {5}));
%! assert (isequaln (a, b));
%! assert (isequaln ({a}, {b}));
%! assert (isequaln ({5}, {a}));
%! assert (isequaln ({a}, {5}));
%! assert (isequaln (struct ("f", a), struct ("f", b)));
%! assert (isequaln (struct ("f", 5), struct ("f", a)));
%! assert (isequaln (struct ("f", a), struct ("f", 5)));
%! assert (! builtin ("isequaln", {5}, {a}));

%!test <*68121>
%! a = isequal_only_class_68121 (1);
%! b = isequal_only_class_68121 (2);
%! assert (isequal (a, b));
%! assert (isequal ({a}, {b}));
%! assert (isequal ({5}, {a}));
%! assert (isequal ({a}, {5}));
%! assert (isequal (struct ("f", 5), struct ("f", a)));
%! assert (isequal (struct ("f", a), struct ("f", 5)));
%! assert (! builtin ("isequal", {5}, {a}));
%! assert (! isequaln (a, b));
%! assert (! isequaln ({a}, {b}));
%! assert (! isequaln ({5}, {a}));
%! assert (! isequaln ({a}, {5}));

%!test <*68121>
%! a = isequaln_only_class_68121 (1);
%! b = isequaln_only_class_68121 (2);
%! assert (! isequal (a, b));
%! assert (! isequal ({a}, {b}));
%! assert (! isequal ({5}, {a}));
%! assert (! isequal ({a}, {5}));
%! assert (isequaln (a, b));
%! assert (isequaln ({a}, {b}));
%! assert (isequaln ({5}, {a}));
%! assert (isequaln ({a}, {5}));
%! assert (isequaln (struct ("f", 5), struct ("f", a)));
%! assert (isequaln (struct ("f", a), struct ("f", 5)));
%! assert (! builtin ("isequaln", {5}, {a}));

%!test <*68121>
%! a = isequal_order_oldstyle_68121 (1);
%! assert (isequal ({5}, {a}));
%! assert (! isequal ({a}, {5}));
%! assert (isequaln ({5}, {a}));
%! assert (! isequaln ({a}, {5}));

%!test <*68121>
%! a = isequal_order_class_68121 (1);
%! assert (isequal ({5}, {a}));
%! assert (! isequal ({a}, {5}));
%! assert (isequaln ({5}, {a}));
%! assert (! isequaln ({a}, {5}));

%!test <*68121>
%! a = isequal_order_oldstyle_68121 (1);
%! b = isequal_superior_oldstyle_68121 ();
%! for f = {@isequal, @isequaln}
%!   assert (f{1} (a, b));
%!   assert (f{1} ({a}, {b}));
%!   assert (f{1} (struct ("f", a), struct ("f", b)));
%!   assert (! f{1} (b, a));
%!   assert (! f{1} ({b}, {a}));
%!   assert (! builtin (func2str (f{1}), {a}, {b}));
%! endfor

%!testif HAVE_JAVA; usejava ("jvm") <*68121>
%! a = javaObject ("java.util.ArrayList");
%! b = javaObject ("java.util.LinkedList");
%! assert (a.equals (b));
%! for f = {@isequal, @isequaln}
%!   assert (! f{1} (a, b));
%!   assert (! f{1} ({a}, {b}));
%!   assert (! f{1} ({b}, {a}));
%!   assert (! f{1} (struct ("f", a), struct ("f", b)));
%! endfor

## Nested overloads receive every corresponding value in the original order.
%!test <*68121>
%! for cls = {@isequal_nary_class_68121, @isequal_nary_oldstyle_68121}
%!   a = cls{1} ();
%!   b = cls{1} ();
%!   for f = {@isequal, @isequaln}
%!     assert (f{1} (5, a, b));
%!     assert (f{1} ({5}, {a}, {b}));
%!     assert (f{1} (struct ("f", 5), struct ("f", a), struct ("f", b)));
%!     assert (f{1} (struct ("f", {5, 5}), struct ("f", {a, a}),
%!                   struct ("f", {b, b})));
%!     assert (! f{1} ({a}, {5}, {b}));
%!     assert (! f{1} ({5}, {a}));
%!     assert (! f{1} ({5}, {a}, {b}, {b}));
%!   endfor
%! endfor

## The old-style object and its map occupy one level.  The 30 cells,
## the object and its scalar field fit exactly at a limit of 32.
%!test <*68121>
%! x = isequal_oldstyle_68121 (1);
%! y = isequal_oldstyle_68121 (2);
%! for k = 1:30
%!   x = {x};
%!   y = {y};
%! endfor
%! max_stack_depth (32, "local");
%! assert (isequaln (x, x));
%! assert (! isequaln (x, y));
%! assert (builtin ("isequal", x, x));
%! assert (! builtin ("isequal", x, y));
%! fail ("isequaln ({x}, {x})", "max_stack_depth exceeded");

## Objects without an overload pass corresponding property values of all
## operands to the overloads of nested objects.
%!test <*68121>
%! a = isequal_nary_class_68121 ();
%! b = isequal_nary_class_68121 ();
%! x = isequal_handle_class_68121 (5);
%! y = isequal_handle_class_68121 (a);
%! z = isequal_handle_class_68121 (b);
%! assert (isequal (x, y, z));
%! assert (isequaln (x, y, z));
%! assert (! isequal (y, x, z));
%! u = isequaln_oldstyle_68121 (5);
%! v = isequaln_oldstyle_68121 (a);
%! w = isequaln_oldstyle_68121 (b);
%! assert (isequal (u, v, w));
%! assert (! isequal (v, u, w));

## Skip property comparisons when all operands refer to the same handle.
## Otherwise, preserve NaN semantics when comparing their properties.
%!test <*68121>
%! h = isequal_handle_class_68121 (NaN);
%! g = isequal_handle_class_68121 (NaN);
%! assert (isequal (h, h, h));
%! assert (isequal ({h}, {h}, {h}));
%! assert (! isequal (h, h, g));
%! assert (isequaln (h, h, g));
%! u = isequal_handle_class_68121 (1);
%! v = isequal_handle_class_68121 (1);
%! assert (isequal (u, u, v));
%! assert (isequal (u, v, u));
%! v.value = 2;
%! assert (! isequal (u, u, v));
%! assert (! isequal (u, v, u));

## Repeated handles must not change the argument list of nested overloads.
%!test <*68121>
%! for cls = {@isequal_nary_class_68121, @isequal_nary_oldstyle_68121}
%!   h = isequal_handle_class_68121 (5);
%!   g = isequal_handle_class_68121 (cls{1} ());
%!   for f = {@isequal, @isequaln}
%!     assert (f{1} (h, h, g));
%!     assert (f{1} (h, g, h));
%!     assert (f{1} (h, g, g));
%!     assert (f{1} ({h}, {h}, {g}));
%!     assert (! f{1} (g, h, h));
%!     assert (! f{1} (h, h, g, g));
%!     assert (f{1} (g, g, g));
%!     a = h;
%!     a(2) = g;
%!     b = a;
%!     b(2) = h;
%!     c = g;
%!     c(2) = h;
%!     assert (f{1} (b, b, c));
%!     assert (f{1} (b, c, a));
%!     assert (f{1} (b, a, b));
%!   endfor
%! endfor

## The value that the get method of a property returns is compared, with the
## values of Matlab R2024a.
%!test <*68121>
%! a = isequal_accessor_class_68121 (1.1, 2);
%! b = isequal_accessor_class_68121 (1.2, 2);
%! c = isequal_accessor_class_68121 (2.2, 2);
%! for f = {@isequal, @isequaln}
%!   assert (f{1} (a, b));
%!   assert (! f{1} (a, c));
%!   assert (f{1} (a, b, a));
%!   assert (! f{1} (a, b, c));
%!   assert (f{1} ({a}, {b}));
%!   assert (f{1} (struct ("x", a), struct ("x", b)));
%!   assert (f{1} ([a, c], [b, c]));
%!   assert (! f{1} ([a, b], [b, c]));
%! endfor
%!test <*68121>
%! a = isequal_get_method_class_68121 (1.1, 5);
%! assert (isequal (a, isequal_get_method_class_68121 (1.2, 5)));
%! assert (! isequal (a, isequal_get_method_class_68121 (2.2, 5)));
%! assert (! isequal (a, isequal_get_method_class_68121 (1.1, 6)));

## The error of a get method is passed on, where Matlab returns false.
%!test <*68121>
%! a = isequal_get_method_class_68121 ("error", 5);
%! assert (isequal (a, a));
%!error <get method failed>
%! a = isequal_get_method_class_68121 ("error", 5);
%! isequal (a, isequal_get_method_class_68121 ("error", 5));
%!error <get method of property 'value' .* returned no value>
%! a = isequal_get_method_class_68121 ("none", 5);
%! isequal ({a}, {isequal_get_method_class_68121("none", 5)});
## A get method that compares its own object ends at the recursion limit.
%!error <max_stack_depth exceeded>
%! max_stack_depth (64, "local");
%! a = isequal_get_method_class_68121 ("self", 5);
%! isequal (a, isequal_get_method_class_68121 ("self", 5));

## The limit on nested comparisons counts those of all nested calls, so that a
## method that compares its own object in nested cells cannot overflow the C++
## stack.
%!error <max_stack_depth exceeded>
%! max_stack_depth (64, "local");
%! isequal (isequal_endless_class_68121 (), isequal_endless_class_68121 ());

## A finite chain of getters stays below the interpreter's frame limit.
## Three nested comparisons through 20 cells each reach the fourth object
## at depth 64 and its scalar property at 65.  Restarting the comparison
## count at each call would let both comparisons succeed at 64.
%!test <*68121>
%! a = isequal_get_method_class_68121 ("nested", 3);
%! b = isequal_get_method_class_68121 ("nested", 3);
%! max_stack_depth (64, "local");
%! fail ("isequal (a, b)", "max_stack_depth exceeded");
%! fail ("isequaln (a, b)", "max_stack_depth exceeded");
%! max_stack_depth (65, "local");
%! assert (isequal (a, b));
%! assert (isequaln (a, b));

## The count is restored after an error.
%!test <*68121>
%! x = 1;
%! for k = 1:40
%!   x = {x};
%! endfor
%! max_stack_depth (64, "local");
%! for k = 1:3
%!   fail ("isequal (isequal_endless_class_68121 (), 1)",
%!         "max_stack_depth exceeded");
%!   assert (isequal (x, x));
%! endfor

## A class and its superclass, each with a private property of the same name and
## its own get method.
%!test <*68121>
%! a = isequal_get_method_sub_68121 (1.1, 5, 3.1);
%! assert (isequal (a, isequal_get_method_sub_68121 (1.2, 5, 3.9)));
%! assert (! isequal (a, isequal_get_method_sub_68121 (2.2, 5, 3.1)));
%! assert (! isequal (a, isequal_get_method_sub_68121 (1.1, 5, 4.1)));

## Metaclass objects are compared by identity.
%!test <*68121>
%! a = ?isequal_accessor_class_68121;
%! b = ?isequal_inherited_class_68121;
%! for f = {@isequal, @isequaln}
%!   assert (f{1} (a, a));
%!   assert (f{1} (a, a, a));
%!   assert (f{1} ({a}, {a}));
%!   assert (f{1} (a.PropertyList, a.PropertyList));
%!   assert (! f{1} (a, b));
%!   assert (! f{1} ({a}, {b}));
%!   assert (! f{1} (a, a, b));
%! endfor

## Members of an enumeration class compare by name when its implicit methods
## are bypassed, even if two members hold equal property values.
%!test <*68121>
%! red = isequal_enum_class_68121.Red;
%! crimson = isequal_enum_class_68121.Crimson;
%! blue = isequal_enum_class_68121.Blue;
%! for f = {@isequal, @isequaln}
%!   name = func2str (f{1});
%!   assert (f{1} (red, red));
%!   assert (! f{1} (red, crimson));
%!   assert (builtin (name, red, red, red));
%!   assert (! builtin (name, red, crimson));
%!   assert (! builtin (name, red, red, crimson));
%!   assert (builtin (name, [red, blue], [red, blue]));
%!   assert (! builtin (name, [red, blue], [crimson, blue]));
%!   assert (builtin (name, {red}, {red}));
%!   assert (! builtin (name, {red}, {crimson}));
%! endfor

## Members of an enumeration class derived from a built-in class compare by
## value when its implicit methods are bypassed.
%!test <*68121>
%! lo = isequal_double_enum_68121.Low;
%! hi = isequal_double_enum_68121.High;
%! bad = isequal_double_enum_68121.Bad;
%! for f = {@isequal, @isequaln}
%!   name = func2str (f{1});
%!   assert (builtin (name, hi, hi, hi));
%!   assert (! builtin (name, lo, hi));
%!   assert (builtin (name, [lo, hi], [lo, hi]));
%!   assert (! builtin (name, [lo, hi], [hi, lo]));
%!   assert (builtin (name, hi, 10));
%!   assert (builtin (name, 10, hi));
%!   assert (! builtin (name, hi, 1));
%!   assert (builtin (name, {hi}, {10}));
%!   assert (! builtin (name, {hi}, {isequal_enum_class_68121.Red}));
%! endfor
%! assert (! builtin ("isequal", bad, bad));
%! assert (builtin ("isequaln", bad, bad));

## An enumeration member and its numeric value occupy the same level.
## Exercise both the implicit method and the builtin path at the limit.
%!test <*68121>
%! a = isequal_double_enum_68121.Low;
%! b = 1;
%! max_stack_depth (32, "local");
%! for k = 1:31
%!   a = {a};
%!   b = {b};
%! endfor
%! for f = {@isequal, @isequaln}
%!   name = func2str (f{1});
%!   assert (f{1} (a, b));
%!   assert (f{1} (b, a));
%!   assert (builtin (name, a, b));
%!   assert (builtin (name, b, a));
%! endfor

## The implicit method still compares a member with text by name.
%!test <*68121>
%! a = isequal_double_enum_68121.Low;
%! for f = {@isequal, @isequaln}
%!   assert (f{1} ({a}, {"Low"}));
%!   assert (! f{1} ({a}, {char(1)}));
%! endfor

## A numeric first operand must not allow two different enumeration classes
## to compare equal, even when their underlying values are identical.
%!test <*68121>
%! a = isequal_double_enum_68121.Low;
%! b = isequal_other_enum_68121.One;
%! for name = {"isequal", "isequaln"}
%!   f = name{1};
%!   assert (! builtin (f, 1, a, b));
%!   assert (! builtin (f, a, 1, b));
%!   assert (! builtin (f, b, a, 1));
%!   assert (! builtin (f, {1}, {a}, {b}));
%!   assert (! builtin (f, struct ("x", 1), struct ("x", a), struct ("x", b)));
%! endfor

## Compare built-in enumeration values without invoking an overloaded eq.
%!test <*68121>
%! a = isequal_other_enum_68121.One;
%! bad = isequal_other_enum_68121.Bad;
%! for name = {"isequal", "isequaln"}
%!   f = name{1};
%!   assert (builtin (f, 1, a));
%!   assert (builtin (f, a, 1));
%!   assert (builtin (f, 1, a, a));
%!   assert (builtin (f, {1}, {a}));
%!   assert (builtin (f, [1, 1], [a, a]));
%!   assert (! builtin (f, 2, a));
%! endfor
%! assert (! builtin ("isequal", NaN, bad));
%! assert (builtin ("isequaln", NaN, bad));

%!test <*68121>
%! a = isequal_transient_class_68121 (1);
%! b = isequal_transient_class_68121 (2);
%! assert (! isequal (a, b));
%! assert (! isequal ({a}, {b}));
%! assert (! isequaln (a, b));
%! assert (! isequaln ({a}, {b}));

%!test <*68121>
%! a = isequal_accessor_class_68121 (1, 2);
%! b = isequal_accessor_class_68121 (1, 2);
%! c = isequal_accessor_class_68121 (2, 2);
%! d = isequal_accessor_class_68121 (1, 3);
%! assert (isequal (a, b));
%! assert (isequal ({a}, {b}));
%! assert (builtin ("isequal", a, b));
%! assert (! isequal (a, c));
%! assert (! isequal (a, d));
%! assert (isequaln (a, b));
%! assert (isequaln ({a}, {b}));
%! assert (builtin ("isequaln", a, b));
%! assert (! isequaln (a, c));
%! assert (! isequaln (a, d));

%!test <*68121>
%! a = isequal_inherited_class_68121 (1, 2, 3);
%! b = isequal_inherited_class_68121 (1, 2, 3);
%! assert (isequal (a, b));
%! assert (isequaln (a, b));
%! assert (! isequal (a, isequal_inherited_class_68121 (4, 2, 3)));
%! assert (! isequal (a, isequal_inherited_class_68121 (1, 4, 3)));
%! assert (! isequal (a, isequal_inherited_class_68121 (1, 2, 4)));

%!test <*68121>
%! a = isequal_accessor_class_68121 (1, 2);
%! b = a;
%! b(1) = a;
%! assert (size (a), size (b));
%! assert (isequal (a, b));
%! assert (isequal (b, a));
%! assert (isequaln (a, b));
%! assert (isequaln (b, a));

%!test <*68121>
%! a = isequal_accessor_class_68121 (1, 2);
%! aa = a;
%! aa(2) = a;
%! assert (! isequal ({aa}, {a}));
%! assert (! isequaln ({aa}, {a}));

%!test <*68121>
%! a = isequal_constant_class_68121 ();
%! b = isequal_constant_class_68121 ();
%! assert (isequal (a, b));
%! assert (isequaln (a, b));
%! b.value = 2;
%! assert (! isequal (a, b));
%! assert (! isequaln (a, b));
%! a.value = NaN;
%! assert (! isequal (a, a));
%! assert (isequaln (a, a));

%!test <*68121>
%! h = isequal_handle_class_68121 (NaN);
%! h.next = h;
%! assert (isequal (h, h));
%! assert (isequaln (h, h));
%! assert (isequal ({h}, {h}));
%! a = h;
%! a(2) = h;
%! b = a([1, 2]);
%! assert (isequal (a, b));
%! assert (isequaln (a, b));
%! assert (isequal ({a}, {b}));
%! u = isequal_handle_class_68121 (1);
%! v = isequal_handle_class_68121 (1);
%! assert (isequal (u, v));
%! assert (isequaln (u, v));
%! x = isequal_handle_class_68121 (NaN);
%! y = isequal_handle_class_68121 (NaN);
%! assert (! isequal (x, y));
%! assert (isequaln (x, y));

%!test <*68121>
%! a = isequal_handle_class_68121 (1);
%! b = isequal_handle_class_68121 (1);
%! a.next = a;
%! b.next = b;
%! max_recursion_depth (32, "local");
%! assert (isequal (a, b));
%! assert (isequaln (a, b));
%! assert (isequal (a, b, a));
%! assert (isequaln ([a, b], [b, a]));
%! a.value = b.value = NaN;
%! assert (! isequal (a, b));
%! assert (isequaln (a, b));

## A repeated pair must not hide a change in the third operand.
%!test <*68121>
%! a = isequal_handle_class_68121 (1);
%! b = isequal_handle_class_68121 (1);
%! c = isequal_handle_class_68121 (1);
%! d = isequal_handle_class_68121 (2);
%! a.next = a;
%! b.next = b;
%! c.next = d;
%! d.next = c;
%! assert (! isequal (a, b, c));
%! assert (! isequaln (a, b, c));
%! d.value = 1;
%! assert (isequal (a, b, c));
%! assert (isequaln (a, b, c));
