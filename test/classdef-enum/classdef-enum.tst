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

## Members.  Each written form creates a member, which is the same member
## every time it is used.
%!assert (class (Color.Red), "Color")
%!assert (isobject (Color.Red))
%!assert (isenum (Color.Red))
%!assert (isenum ([Color.Red, Color.Blue]))
%!assert (isenum (Color.empty))
%!assert (isenum (inputParser ()), false)
%!assert (class (Coin.Heads), "Coin")
%!assert (Rgb.Red.R, 255)
%!assert (Rgb.Red.G, 0)

## Members created with equal arguments are different members.
%!assert (Rgb.Red == Rgb.Crimson, false)

## The properties of a member of a value class cannot be changed, not even by
## a method of the class.  A handle member is a single object whose
## properties may change.
%!error <unable to set the 'R' property of class 'Rgb' because it is read-only>
%! b = Rgb.Red;
%! b.R = 5;
%!error <unable to set the 'Count' property of class 'VState' because it is read-only>
%! v = VState.On;
%! v = bump (v);
%!test
%! h = HState.On;
%! c = h.Count;
%! h.Count = c + 5;
%! assert (HState.On.Count, c + 5);
%! bump (h);
%! assert (HState.On.Count, c + 6);

## All members are created together on first use, so a member whose
## creation fails makes every member fail.  A member may use another member in
## its definition, defined before or after it, but not itself.  Calling the
## class in a constructor returns the member, and a constructor must not
## return an existing member.
%!error <in definition of enumeration member 'Bad' in class 'LazyFail': member two fails>
%! x = LazyFail.Good;
%!assert (OtherRef.Y.P == OtherRef.X)
%!assert (OtherRef.Z.P == OtherRef.W)
%!error <enumeration member 'A' of class 'SelfRef' cannot be used in its own definition>
%! x = SelfRef.A;
%!assert (NameInCtor.A.P == NameInCtor.B)
%!error <the constructor returned the existing member 'B'>
%! x = ReturnsMember.A;
%!error <in definition of enumeration member 'A' in class 'EnumForeignCtor': the constructor must return a single object of the class>
%! x = EnumForeignCtor.A;
%!error <in definition of enumeration member 'A' in class 'EnumEmptyCtor': the constructor must return a single object of the class>
%! x = EnumEmptyCtor.A;
%!test
%! fail ("LazyFail.Good", "member two fails");
%! fail ("LazyFail.Good", "member two fails");

## A member used in the arguments of another member does not escape the
## creation of all members.
%!error <in definition of enumeration member 'C' in class 'SelfArgEnum': negative value>
%! x = SelfArgEnum.A;
%!error <in definition of enumeration member 'C' in class 'SelfArgEnum': negative value>
%! x = SelfArgEnum.B;
%!error <invalid arguments for enumeration member 'A' in class 'BadArgEnum'>
%! x = BadArgEnum.A;

## A class keeps no reference to itself through its members, so it is freed
## and a handle member is deleted when the class is cleared.
%!test
%! str = evalc ("x = HDelEnum.A; clear x; clear -classes");
%! assert (str, "HDelEnum delete called\n");

## A member held elsewhere keeps its class alive, as any object does.
%!test
%! str = evalc ("x = HDelEnum.A; clear functions; disp ('cleared'); clear x");
%! assert (str, "cleared\nHDelEnum delete called\n");
%!test
%! mc = ?Color;
%! ev = mc.EnumerationMemberList;
%! assert (ev(1).DefiningClass.Name, "Color");

## An enumeration class cannot be subclassed.
%!error <'SubColor' cannot subclass 'Color' because 'Color' is an enumeration class>
%! x = SubColor.Red;

## Members of a block with the Hidden attribute can be used, but enumeration
## leaves them out.  No other attribute applies to an enumeration block.
%!assert (char (HidEnum.X), "X")
%!test
%! [m, s] = enumeration ("HidEnum");
%! assert (m, []);
%! assert (s, cell (0, 0));
%!assert (evalc ("enumeration HidEnum"),
%!        "No enumerations for class HidEnum.\n\n")
%!test
%! mc = ?HidEnum;
%! assert ([mc.EnumerationMemberList.Hidden], [true, true]);
%!error <invalid attribute: attribute Foo cannot be assigned in an enumeration block>
%! x = BadAttrEnum.X;
%!test
%! [~, s] = enumeration ("HidFalseEnum");
%! assert (s, {"A"; "B"});

## An enumeration class in a namespace.
%!assert (class (enumpk.PColor.Up), "enumpk.PColor")
%!assert (enumpk.PColor ("Down") == enumpk.PColor.Down)
%!test
%! [~, s] = enumeration ("enumpk.PColor");
%! assert (s, {"Up"; "Down"});

## An array of members grows with the first member.
%!test
%! v = [Color.Red, Color.Blue];
%! v(5) = Color.Green;
%! assert (v == [Color.Red, Color.Blue, Color.Red, Color.Red, Color.Green]);
%!test
%! e = Color.empty;
%! e(2) = Color.Blue;
%! assert (e == [Color.Red, Color.Blue]);
%!test
%! x = Color.Blue;
%! x(3) = Color.Green;
%! assert (x == [Color.Blue, Color.Red, Color.Green]);

## Members cannot be saved to a file, alone or inside a struct.
%!test
%! c = Color.Red;
%! s.c = Color.Blue;
%! f = tempname ();
%! msg = ["save: saving members of the enumeration class 'Color' ", ...
%!        "is not supported"];
%! unwind_protect
%!   fail ("save ('-text', f, 'c')", msg);
%!   fail ("save ('-text', f, 's')", msg);
%! unwind_protect_cleanup
%!   unlink ([f, ".saving_in_progress"]);
%! end_unwind_protect
%!test
%! c = Color.Red;
%! f = tempname ();
%! msg = ["save: saving members of the enumeration class 'Color' ", ...
%!        "is not supported"];
%! unwind_protect
%!   fail ("save ('-binary', f, 'c')", msg);
%! unwind_protect_cleanup
%!   unlink ([f, ".saving_in_progress"]);
%! end_unwind_protect
%!test
%! c = {Color.Red};
%! f = tempname ();
%! msg = ["save: saving members of the enumeration class 'Color' ", ...
%!        "is not supported"];
%! unwind_protect
%!   fail ("save ('-v6', f, 'c')", msg);
%! unwind_protect_cleanup
%!   unlink ([f, ".saving_in_progress"]);
%! end_unwind_protect
%!test
%! c = Color.Red;
%! f = tempname ();
%! msg = ["save: saving members of the enumeration class 'Color' ", ...
%!        "is not supported"];
%! unwind_protect
%!   fail ("save ('-v7', f, 'c')", msg);
%! unwind_protect_cleanup
%!   unlink ([f, ".saving_in_progress"]);
%! end_unwind_protect
%!testif HAVE_HDF5
%! c = Color.Red;
%! f = tempname ();
%! msg = ["save: saving members of the enumeration class 'Color' ", ...
%!        "is not supported"];
%! unwind_protect
%!   fail ("save ('-hdf5', f, 'c')", msg);
%! unwind_protect_cleanup
%!   unlink ([f, ".saving_in_progress"]);
%! end_unwind_protect

%!error <no such method or property 'Purple'> Color.Purple
%!error <enumeration member 'A' defined more than once in class 'DupEnum'>
%! DupEnum.A;

## Calling the class converts the name of a member to that member, as does
## concatenation with members.
%!assert (Color ("Green") == Color.Green)
%!assert (class ([Color.Red, "Blue"]), "Color")
%!assert ([Color.Red, "Blue"] == [Color.Red, Color.Blue])
%!assert (["Blue", Color.Red] == [Color.Blue, Color.Red])
%!error <'Purple' is not a member of the enumeration class 'Color'>
%! Color ("Purple");
%!error <'Purple' is not a member of the enumeration class 'Color'>
%! x = [Color.Red, "Purple"];
%!error <input does not correspond to a member of the enumeration class 'Color'>
%! Color (1);
%!error <input does not correspond to a member of the enumeration class 'Color'>
%! Color ();
%!error <input does not correspond to a member of the enumeration class 'Color'>
%! Color ("Red", "Blue");
%!assert (Color ({"Red", "Blue"}) == [Color.Red, Color.Blue])
%!assert (Color ({"Green"}) == Color.Green)
%!error <'Purple' is not a member of the enumeration class 'Color'>
%! Color ({"Red", "Purple"});

## A member equals itself and its own name.
%!assert (Color.Red == Color.Red)
%!assert (Color.Red == Color.Green, false)
%!assert (Color.Red != Color.Green)
%!assert ([Color.Red, Color.Blue, Color.Red] == Color.Red, [true, false, true])
%!assert (Color.Red == "Red")
%!assert ("Red" == Color.Red)
%!assert (Color.Red == HColor.Red, false)
%!assert (isequal (Color.Red, Color.Red))
%!assert (isequal (Color.Red, Color.Green), false)
%!assert (isequal (Color.Red, "Red"))
%!assert (isequal (Color.Red, 1), false)
%!error <nonconformant arguments>
%! x = ([Color.Red, Color.Blue] == [Color.Red, Color.Blue, Color.Red]);
%!assert (Color.Red == 5, false)
%!assert ([Color.Red, Color.Blue] != 5, [true, true])
%!assert (isequaln (Color.Red, Color.Red))
%!assert (isequaln (Color.Red, Color.Blue), false)
%!assert (isequal ("Red", Color.Red, HColor.Red), false)
%!assert (isequal (Color.Red, "Red", HColor.Red), false)
%!assert (isequal ("Red", Color.Red, "Red"))
%!assert (HColor.Red == "Red")
%!error <eq: invalid number of arguments> eq (Color.Red, Color.Red, Color.Red)
%!error <isequal: invalid number of arguments> isequal (Color.Red)
%!error <isequaln: invalid number of arguments> isequaln (Color.Red)

## Arithmetic and sorting are not defined for members, nor are ordering
## operators for members of a value class.  Members of a handle class are
## ordered as handle objects.
%!error <plus method not defined for Color class> x = Color.Red + 1;
%!error <lt method not defined for Color class> x = Color.Red < Color.Blue;
%!error <wrong type argument 'object'> x = sort ([Color.Red, Color.Blue]);
%!assert (islogical (HColor.Red < HColor.Blue))

## char returns the name of a member, and the size and class of any other
## array; cellstr returns the names.  A method of the class takes precedence.
%!assert (char (Color.Red), "Red")
%!assert (char ([Color.Red, Color.Blue]), "1x2 Color")
%!assert (char (Color.empty), "0x0 Color")
%!assert (cellstr ([Color.Red; Color.Blue]), {"Red"; "Blue"})
%!assert (char (Coin.Heads), "coin")
%!error <char: invalid argument> char (Color.Red, Color.Blue)
%!error <cellstr: invalid argument> cellstr (Color.Red, Color.Blue)

## A method that a superclass defines takes precedence over the default.
%!assert (char (DerivedEnum.A), "base char")
%!assert (DerivedEnum.A == DerivedEnum.A, "base eq")

## The strcmp family compares the names of members with text, never two
## members.
%!assert (strcmp (Color.Red, "Red"))
%!assert (strcmp (Color.Red, "red"), false)
%!assert (strcmpi (Color.Red, "red"))
%!assert (strncmp (Color.Red, "Rex", 2))
%!assert (strncmpi (Color.Red, "rEx", 2))
%!assert (strcmp ([Color.Red, Color.Blue, Color.Red], "Red"),
%!        [true, false, true])
%!assert (strcmp ("Red", Color.Red))
%!assert (strcmp (Color.Red, {"Red", "Blue"}), [true, false])
%!assert (strcmp (Color.Red, Color.Red), false)
%!error <Invalid call to strcmp> strcmp (Color.Red)
%!error <Invalid call to strncmp> strncmp (Color.Red, Color.Red)

## ismember accepts members and names on either side.
%!assert (ismember (Color.Blue, [Color.Red, Color.Blue]))
%!assert (ismember ("Red", [Color.Red, Color.Blue]))
%!assert (ismember (Color.Red, {"Red", "Green"}))
%!assert (ismember ([Color.Red, Color.Green], {"Green"}), [false, true])
%!test
%! [tf, loc] = ismember ([Color.Blue, Color.Green],
%!                      [Color.Green, Color.Red, Color.Blue]);
%! assert (tf, [true, true]);
%! assert (loc, [3, 1]);
%!error <ismember: invalid arguments for enumeration members>
%! ismember (Color.Red, 5);
%!error <union: invalid number of arguments> union (Color.Red)

## The set functions return members in the order in which the class defines
## them, or in the order of their arguments with "stable".  Given text, they
## return names.
%!assert (class (intersect ([Color.Red, Color.Blue],
%!                          [Color.Blue, Color.Green])),
%!        "Color")
%!assert (union ([Color.Blue, Color.Red], Color.Green)
%!        == [Color.Red, Color.Green, Color.Blue])
%!assert (union ([Color.Blue, Color.Red], Color.Green, "stable")
%!        == [Color.Blue, Color.Red, Color.Green])
%!assert (setdiff ([Color.Blue, Color.Green, Color.Red], Color.Green)
%!        == [Color.Red, Color.Blue])
%!assert (setxor ([Color.Blue, Color.Green], [Color.Green, Color.Red])
%!        == [Color.Red, Color.Blue])
%!test
%! [c, ia, ib] = intersect ([Color.Blue, Color.Red, Color.Green],
%!                          [Color.Green, Color.Blue]);
%! assert (c == [Color.Green, Color.Blue]);
%! assert (ia, [3; 1]);
%! assert (ib, [1; 2]);
%!assert (union ([Rgb.Green, Rgb.Red], Rgb.Red) == [Rgb.Red, Rgb.Green])
%!assert (intersect ([Color.Blue, Color.Green, Color.Red],
%!                   [Color.Red, Color.Blue], "stable")
%!        == [Color.Blue, Color.Red])
%!assert (setdiff ([Color.Blue, Color.Green, Color.Red], Color.Green, "stable")
%!        == [Color.Blue, Color.Red])
%!assert (setxor ([Color.Blue, Color.Green], [Color.Green, Color.Red], "stable")
%!        == [Color.Blue, Color.Red])
%!assert (intersect ([Color.Red, Color.Blue], {"Blue", "Green"}), {"Blue"})
%!assert (setdiff ([Color.Red, Color.Blue], {"Blue"}), {"Red"})
%!assert (setxor (Color.Red, {"Blue"}), {"Blue", "Red"})
%!assert (union ([Color.Blue, Color.Red], "Green"), {"Blue", "Green", "Red"})
%!error <members of different enumeration classes>
%! x = union (Color.Red, HColor.Red);

## switch matches a member against a member or against its name.
%!test
%! switch (Color.Red)
%!   case Color.Green
%!     r = 1;
%!   case Color.Red
%!     r = 2;
%! endswitch
%! assert (r, 2);
%!test
%! switch (Color.Red)
%!   case "Red"
%!     r = 1;
%!   otherwise
%!     r = 2;
%! endswitch
%! assert (r, 1);
%!test
%! switch (Color.Red)
%!   case 5
%!     r = 1;
%!   case {"Blue", "Red"}
%!     r = 2;
%! endswitch
%! assert (r, 2);
%!test
%! switch (Color.Red)
%!   case ["Red"; "Blu"]
%!     r = 1;
%!   case containers.Map ()
%!     r = 2;
%!   otherwise
%!     r = 3;
%! endswitch
%! assert (r, 3);
%!test
%! switch (5)
%!   case Color.Red
%!     r = 1;
%!   case {Color.Red, 5}
%!     r = 2;
%! endswitch
%! assert (r, 2);
%!test
%! r = 0;
%! switch (Color.Red)
%!   case {{"Red"}}
%!     r = 1;
%! endswitch
%! assert (r, 0);

## Methods of the class.
%!assert (isWarm (Color.Red))
%!assert (isWarm (Color.Blue), false)
%!test
%! a = Color.Red;
%! assert (a.isWarm ());

## enumeration lists or returns the members in the order of definition.
%!test
%! [m, s] = enumeration ("Color");
%! assert (m == [Color.Red; Color.Green; Color.Blue]);
%! assert (s, {"Red"; "Green"; "Blue"});
%!test
%! [m, s] = enumeration (Color.Blue);
%! assert (s, {"Red"; "Green"; "Blue"});
%!test
%! str = evalc ("enumeration Color");
%! assert (str, ["enumerations for class Color:\n\n", ...
%!               "  Red\n  Green\n  Blue\n\n"]);
%!test
%! [m, s] = enumeration ("inputParser");
%! assert (m, []);
%! assert (s, cell (0, 0));
%!assert (evalc ("enumeration inputParser"),
%!        "No enumerations for class inputParser.\n\n")
%!assert (evalc ("enumeration NoSuchClassAnywhere"),
%!        "No class 'NoSuchClassAnywhere'.\n")
%!assert (evalc ("enumeration ftp"),
%!        "No enumerations for class ftp.\n\n")
%!error <enumeration class 'EmptyEnum' has no members>
%! x = resize (EmptyEnum.empty, 2, 2);

## The metadata lists the members.
%!test
%! mc = ?Color;
%! assert (mc.Enumeration);
%! ev = mc.EnumerationMemberList;
%! assert (class (ev), "meta.EnumeratedValue");
%! assert (size (ev), [3, 1]);
%! assert ({ev.Name}, {"Red", "Green", "Blue"});
%!test
%! mc = ?Color;
%! ev = mc.EnumerationMemberList(1);
%! assert (ev.Description, "");
%! assert (ev.DetailedDescription, "");
%! assert (ev.Hidden, false);
%! assert (ev.DefiningClass.Name, "Color");
%!test
%! mc = ?inputParser;
%! assert (mc.Enumeration, false);
%! assert (size (mc.EnumerationMemberList), [0, 1]);

## Display.
%!assert (evalc ("disp (Color.Red)"), "    Red\n")
%!assert (evalc ("x = Color.Red"), "x =\n\n  Color enumeration\n\n    Red\n\n")
%!test
%! str = evalc ("x = [Color.Red, Color.Blue; Color.Green, Color.Red]");
%! assert (str, ["x =\n\n  2x2 Color enumeration array\n\n", ...
%!               "    Red      Blue\n    Green    Red\n\n"]);
%!assert (evalc ("x = Color.empty"),
%!        "x =\n\n  0x0 empty Color enumeration.\n\n")
%!test
%! str = evalc ("x = cat (3, Color.Red, Color.Blue)");
%! assert (str, ["x =\n\n  1x1x2 Color enumeration array\n\n", ...
%!               "ans(:,:,1) =\n\n    Red\n\nans(:,:,2) =\n\n    Blue\n\n"]);
%!assert (evalc ("x = DispEnum.A"), "x =\n\ncustom disp\n\n")
%!test
%! [~, spacing] = format ();
%! unwind_protect
%!   format compact;
%!   assert (evalc ("x = Color.Red"), "x =\n  Color enumeration\n    Red\n\n");
%! unwind_protect_cleanup
%!   format (spacing);
%! end_unwind_protect
