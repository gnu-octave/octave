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

## Members are saved by their names, in Octave's text and binary formats and
## in MAT-files.
## An array keeps its size; an alias is the member it names.
%!test
%! r = [Color.Red, Color.Red; Color.Blue, Color.Green];
%! d = [Level.High, Level.Low, Level.High];
%! a = [LevelAlias.Off, LevelAlias.None];
%! f = tempname ();
%! unwind_protect
%!   save ("-text", f, "r", "d", "a");
%!   s = load (f);
%!   assert (isequal (s.r, r));
%!   assert (isequal (s.d, d));
%!   assert (int32 (s.d), int32 ([10, 1, 10]));
%!   assert (s.a, [LevelAlias.Off, LevelAlias.Off]);
%! unwind_protect_cleanup
%!   unlink (f);
%! end_unwind_protect
%!test
%! r = [Color.Red, Color.Red; Color.Blue, Color.Green];
%! d = [Level.High, Level.Low, Level.High];
%! a = [LevelAlias.Off, LevelAlias.None];
%! f = tempname ();
%! unwind_protect
%!   save ("-v6", f, "r", "d", "a");
%!   s = load (f);
%!   assert (isequal (s.r, r));
%!   assert (isequal (s.d, d));
%!   assert (int32 (s.d), int32 ([10, 1, 10]));
%!   assert (s.a, [LevelAlias.Off, LevelAlias.Off]);
%! unwind_protect_cleanup
%!   unlink (f);
%! end_unwind_protect
%!testif HAVE_ZLIB
%! r = [Color.Red, Color.Red; Color.Blue, Color.Green];
%! d = [Level.High, Level.Low, Level.High];
%! a = [LevelAlias.Off, LevelAlias.None];
%! f = tempname ();
%! unwind_protect
%!   save ("-v7", f, "r", "d", "a");
%!   s = load (f);
%!   assert (isequal (s.r, r));
%!   assert (isequal (s.d, d));
%!   assert (int32 (s.d), int32 ([10, 1, 10]));
%!   assert (s.a, [LevelAlias.Off, LevelAlias.Off]);
%! unwind_protect_cleanup
%!   unlink (f);
%! end_unwind_protect
%!test
%! e = Color.empty (0, 3);
%! n = repmat (Color.Red, [1, 2, 2]);
%! n(1,2,2) = Color.Blue;
%! f = tempname ();
%! unwind_protect
%!   save ("-text", f, "e", "n");
%!   s = load (f);
%!   assert (class (s.e), "Color");
%!   assert (size (s.e), [0, 3]);
%!   assert (isequal (s.n, n));
%! unwind_protect_cleanup
%!   unlink (f);
%! end_unwind_protect
%!test
%! e = Color.empty (0, 3);
%! n = repmat (Color.Red, [1, 2, 2]);
%! n(1,2,2) = Color.Blue;
%! f = tempname ();
%! unwind_protect
%!   save ("-v6", f, "e", "n");
%!   s = load (f);
%!   assert (class (s.e), "Color");
%!   assert (size (s.e), [0, 3]);
%!   assert (isequal (s.n, n));
%! unwind_protect_cleanup
%!   unlink (f);
%! end_unwind_protect
%!testif HAVE_ZLIB
%! e = Color.empty (0, 3);
%! n = repmat (Color.Red, [1, 2, 2]);
%! n(1,2,2) = Color.Blue;
%! f = tempname ();
%! unwind_protect
%!   save ("-v7", f, "e", "n");
%!   s = load (f);
%!   assert (class (s.e), "Color");
%!   assert (size (s.e), [0, 3]);
%!   assert (isequal (s.n, n));
%! unwind_protect_cleanup
%!   unlink (f);
%! end_unwind_protect
%!test
%! p = enumpk.PColor.Down;
%! h = HidEnum.Y;
%! f = tempname ();
%! unwind_protect
%!   save ("-text", f, "p", "h");
%!   s = load (f);
%!   assert (s.p == enumpk.PColor.Down);
%!   assert (s.h == HidEnum.Y);
%! unwind_protect_cleanup
%!   unlink (f);
%! end_unwind_protect
%!test
%! p = enumpk.PColor.Down;
%! h = HidEnum.Y;
%! f = tempname ();
%! unwind_protect
%!   save ("-v6", f, "p", "h");
%!   s = load (f);
%!   assert (s.p == enumpk.PColor.Down);
%!   assert (s.h == HidEnum.Y);
%! unwind_protect_cleanup
%!   unlink (f);
%! end_unwind_protect
%!testif HAVE_ZLIB
%! p = enumpk.PColor.Down;
%! h = HidEnum.Y;
%! f = tempname ();
%! unwind_protect
%!   save ("-v7", f, "p", "h");
%!   s = load (f);
%!   assert (s.p == enumpk.PColor.Down);
%!   assert (s.h == HidEnum.Y);
%! unwind_protect_cleanup
%!   unlink (f);
%! end_unwind_protect
%!test
%! r = [Color.Red, Color.Red; Color.Blue, Color.Green];
%! d = [Level.High, Level.Low, Level.High];
%! a = [LevelAlias.Off, LevelAlias.None];
%! f = tempname ();
%! unwind_protect
%!   save ("-binary", f, "r", "d", "a");
%!   s = load (f);
%!   assert (isequal (s.r, r));
%!   assert (isequal (s.d, d));
%!   assert (int32 (s.d), int32 ([10, 1, 10]));
%!   assert (s.a, [LevelAlias.Off, LevelAlias.Off]);
%! unwind_protect_cleanup
%!   unlink (f);
%! end_unwind_protect
%!test
%! e = Color.empty (0, 3);
%! n = repmat (Color.Red, [1, 2, 2]);
%! n(1,2,2) = Color.Blue;
%! f = tempname ();
%! unwind_protect
%!   save ("-binary", f, "e", "n");
%!   s = load (f);
%!   assert (class (s.e), "Color");
%!   assert (size (s.e), [0, 3]);
%!   assert (isequal (s.n, n));
%! unwind_protect_cleanup
%!   unlink (f);
%! end_unwind_protect
%!test
%! p = enumpk.PColor.Down;
%! h = HidEnum.Y;
%! f = tempname ();
%! unwind_protect
%!   save ("-binary", f, "p", "h");
%!   s = load (f);
%!   assert (s.p == enumpk.PColor.Down);
%!   assert (s.h == HidEnum.Y);
%! unwind_protect_cleanup
%!   unlink (f);
%! end_unwind_protect

## A member of a handle class is the one member, so a load keeps its current
## state: its properties are not saved.
%!test
%! h = HState.On;
%! h.Count = 5;
%! f = tempname ();
%! unwind_protect
%!   save ("-text", f, "h");
%!   h.Count = 9;
%!   s = load (f);
%!   assert (s.h == h);
%!   assert (s.h.Count, 9);
%! unwind_protect_cleanup
%!   h.Count = 0;
%!   unlink (f);
%! end_unwind_protect
%!test
%! h = HState.On;
%! h.Count = 5;
%! f = tempname ();
%! unwind_protect
%!   save ("-v6", f, "h");
%!   h.Count = 9;
%!   s = load (f);
%!   assert (s.h == h);
%!   assert (s.h.Count, 9);
%! unwind_protect_cleanup
%!   h.Count = 0;
%!   unlink (f);
%! end_unwind_protect
%!testif HAVE_ZLIB
%! h = HState.On;
%! h.Count = 5;
%! f = tempname ();
%! unwind_protect
%!   save ("-v7", f, "h");
%!   h.Count = 9;
%!   s = load (f);
%!   assert (s.h == h);
%!   assert (s.h.Count, 9);
%! unwind_protect_cleanup
%!   h.Count = 0;
%!   unlink (f);
%! end_unwind_protect
%!test
%! h = HState.On;
%! h.Count = 5;
%! f = tempname ();
%! unwind_protect
%!   save ("-binary", f, "h");
%!   h.Count = 9;
%!   s = load (f);
%!   assert (s.h == h);
%!   assert (s.h.Count, 9);
%! unwind_protect_cleanup
%!   h.Count = 0;
%!   unlink (f);
%! end_unwind_protect

## Members inside a struct, a cell, and a property of an object.
%!test
%! st.c = Color.Blue;
%! k = {Color.Red, 5};
%! o = SaveHolder ();
%! o.c = SaveColor.Green;
%! f = tempname ();
%! unwind_protect
%!   save ("-text", f, "st", "k", "o");
%!   s = load (f);
%!   assert (s.st.c == Color.Blue);
%!   assert (s.k{1} == Color.Red);
%!   assert (s.k{2}, 5);
%!   assert (s.o.c == SaveColor.Green);
%! unwind_protect_cleanup
%!   unlink (f);
%! end_unwind_protect
%!test
%! st.c = Color.Blue;
%! k = {Color.Red, 5};
%! o = SaveHolder ();
%! o.c = SaveColor.Green;
%! f = tempname ();
%! unwind_protect
%!   save ("-v6", f, "st", "k", "o");
%!   s = load (f);
%!   assert (s.st.c == Color.Blue);
%!   assert (s.k{1} == Color.Red);
%!   assert (s.k{2}, 5);
%!   assert (s.o.c == SaveColor.Green);
%! unwind_protect_cleanup
%!   unlink (f);
%! end_unwind_protect
%!testif HAVE_ZLIB
%! st.c = Color.Blue;
%! k = {Color.Red, 5};
%! o = SaveHolder ();
%! o.c = SaveColor.Green;
%! f = tempname ();
%! unwind_protect
%!   save ("-v7", f, "st", "k", "o");
%!   s = load (f);
%!   assert (s.st.c == Color.Blue);
%!   assert (s.k{1} == Color.Red);
%!   assert (s.k{2}, 5);
%!   assert (s.o.c == SaveColor.Green);
%! unwind_protect_cleanup
%!   unlink (f);
%! end_unwind_protect
%!test
%! st.c = Color.Blue;
%! k = {Color.Red, 5};
%! o = SaveHolder ();
%! o.c = SaveColor.Green;
%! f = tempname ();
%! unwind_protect
%!   save ("-binary", f, "st", "k", "o");
%!   s = load (f);
%!   assert (s.st.c == Color.Blue);
%!   assert (s.k{1} == Color.Red);
%!   assert (s.k{2}, 5);
%!   assert (s.o.c == SaveColor.Green);
%! unwind_protect_cleanup
%!   unlink (f);
%! end_unwind_protect

## Members appended to a MAT-file, before and after an object.
%!test
%! r = [Color.Red, Color.Blue];
%! d = [Level.High, Level.Low];
%! o = SaveHolder ();
%! o.c = SaveColor.Green;
%! f = tempname ();
%! unwind_protect
%!   save ("-v6", f, "r");
%!   save ("-v6", "-append", f, "o");
%!   save ("-v6", "-append", f, "d");
%!   s = load (f);
%!   assert (isequal (s.r, r));
%!   assert (isequal (s.d, d));
%!   assert (s.o.c == SaveColor.Green);
%! unwind_protect_cleanup
%!   unlink (f);
%! end_unwind_protect

## The value of a member of a class derived from double is saved in full
## precision, also as floats, so that it does not look changed on load.
%!test
%! t = SaveFraction.Tenth;
%! f = tempname ();
%! unwind_protect
%!   save ("-float-binary", f, "t");
%!   lastwarn ("");
%!   s = load (f);
%!   assert (lastwarn (), "");
%!   assert (s.t == SaveFraction.Tenth);
%! unwind_protect_cleanup
%!   unlink (f);
%! end_unwind_protect

%!test
%! t = SaveFraction.Third;
%! f = tempname ();
%! old_precision = save_precision (6);
%! unwind_protect
%!   save ("-text", f, "t");
%!   lastwarn ("");
%!   s = load (f);
%!   assert (lastwarn (), "");
%!   assert (s.t == SaveFraction.Third);
%! unwind_protect_cleanup
%!   save_precision (old_precision);
%!   unlink (f);
%! end_unwind_protect

## A member of a class derived from logical is saved as an object, also in a
## MAT-file, and the variables after it load.
%!test
%! a = 1;
%! x = OnOff.On;
%! k = {OnOff.Off};
%! b = 2;
%! f = tempname ();
%! unwind_protect
%!   save ("-v6", f, "a", "x", "k", "b");
%!   s = load (f);
%!   assert (s.x, OnOff.On);
%!   assert (s.k{1}, OnOff.Off);
%!   assert (s.b, 2);
%! unwind_protect_cleanup
%!   unlink (f);
%! end_unwind_protect
%!testif HAVE_ZLIB
%! x = OnOff.On;
%! b = 2;
%! f = tempname ();
%! unwind_protect
%!   save ("-v7", f, "x", "b");
%!   s = load (f);
%!   assert (s.x, OnOff.On);
%!   assert (s.b, 2);
%! unwind_protect_cleanup
%!   unlink (f);
%! end_unwind_protect

## An alias is saved as the member it names.
%!test
%! a = [LevelAlias.Off, LevelAlias.None];
%! f = tempname ();
%! unwind_protect
%!   save ("-text", f, "a");
%!   txt = fileread (f);
%!   assert (numel (strfind (txt, "# member: Off")), 2);
%!   assert (isempty (strfind (txt, "None")));
%! unwind_protect_cleanup
%!   unlink (f);
%! end_unwind_protect

## The saveobj and loadobj methods of an enumeration class are not called.
%!test
%! x = [SaveObjEnum.A, SaveObjEnum.B];
%! f = tempname ();
%! unwind_protect
%!   save ("-text", f, "x");
%!   s = load (f);
%!   assert (isequal (s.x, x));
%! unwind_protect_cleanup
%!   unlink (f);
%! end_unwind_protect
%!test
%! x = [SaveObjEnum.A, SaveObjEnum.B];
%! f = tempname ();
%! unwind_protect
%!   save ("-v6", f, "x");
%!   s = load (f);
%!   assert (isequal (s.x, x));
%! unwind_protect_cleanup
%!   unlink (f);
%! end_unwind_protect

## A saved value is not compared once the class no longer derives from a
## built-in class.
%!test
%! clear classes;
%! x = SaveWasDerived.High;
%! save ("-text", fullfile (tempdir (), "oct-enum-save.text"), "x");
%! unwind_protect
%!   cd ("changed-enum");
%!   clear classes;
%!   f = fullfile (tempdir (), "oct-enum-save.text");
%!   lastwarn ("");
%!   s = load (f);
%!   assert (lastwarn (), "");
%!   assert (s.x == SaveWasDerived.High);
%! unwind_protect_cleanup
%!   cd ("..");
%!   unlink (fullfile (tempdir (), "oct-enum-save.text"));
%! end_unwind_protect

## A member the class no longer has loads, as in Matlab, as a struct with the
## distinct names, the saved values of a class derived from a built-in class,
## and an index into the names for each element.  An enclosing object loads.
## The changed definitions are in changed-enum.
%!warning <load: enumeration class 'SaveColor' has no member 'Green'.  Element loaded as struct>
%! clear classes;
%! x = [SaveColor.Red, SaveColor.Green; SaveColor.Blue, SaveColor.Red];
%! save ("-text", fullfile (tempdir (), "oct-enum-save.text"), "x");
%! unwind_protect
%!   cd ("changed-enum");
%!   clear classes;
%!   s = load (fullfile (tempdir (), "oct-enum-save.text"));
%!   assert (s.x.ValueNames, {"Red"; "Blue"; "Green"});
%!   assert (size (s.x.Values), [3, 1]);
%!   assert (isstruct (s.x.Values));
%!   assert (fieldnames (s.x.Values), cell (0, 1));
%!   assert (s.x.ValueIndices, uint32 ([1, 3; 2, 1]));
%! unwind_protect_cleanup
%!   cd ("..");
%!   unlink (fullfile (tempdir (), "oct-enum-save.text"));
%! end_unwind_protect
%!warning <load: enumeration class 'SaveColor' has no member 'Green'.  Element loaded as struct>
%! clear classes;
%! x = [SaveColor.Red, SaveColor.Green; SaveColor.Blue, SaveColor.Red];
%! save ("-v6", fullfile (tempdir (), "oct-enum-save.mat"), "x");
%! unwind_protect
%!   cd ("changed-enum");
%!   clear classes;
%!   s = load (fullfile (tempdir (), "oct-enum-save.mat"));
%!   assert (s.x.ValueNames, {"Red"; "Blue"; "Green"});
%!   assert (size (s.x.Values), [3, 1]);
%!   assert (isstruct (s.x.Values));
%!   assert (fieldnames (s.x.Values), cell (0, 1));
%!   assert (s.x.ValueIndices, uint32 ([1, 3; 2, 1]));
%! unwind_protect_cleanup
%!   cd ("..");
%!   unlink (fullfile (tempdir (), "oct-enum-save.mat"));
%! end_unwind_protect
%!warning <load: enumeration class 'SaveRank' has no member 'High'.  Element loaded as struct>
%! clear classes;
%! x = [SaveRank.High, SaveRank.Low, SaveRank.High];
%! save ("-text", fullfile (tempdir (), "oct-enum-save.text"), "x");
%! unwind_protect
%!   cd ("changed-enum");
%!   clear classes;
%!   s = load (fullfile (tempdir (), "oct-enum-save.text"));
%!   assert (s.x.ValueNames, {"High"; "Low"});
%!   assert (s.x.Values, int32 ([10; 1]));
%!   assert (s.x.ValueIndices, uint32 ([1, 2, 1]));
%! unwind_protect_cleanup
%!   cd ("..");
%!   unlink (fullfile (tempdir (), "oct-enum-save.text"));
%! end_unwind_protect
%!warning <load: enumeration class 'SaveRank' has no member 'High'.  Element loaded as struct>
%! clear classes;
%! x = [SaveRank.High, SaveRank.Low, SaveRank.High];
%! save ("-v6", fullfile (tempdir (), "oct-enum-save.mat"), "x");
%! unwind_protect
%!   cd ("changed-enum");
%!   clear classes;
%!   s = load (fullfile (tempdir (), "oct-enum-save.mat"));
%!   assert (s.x.ValueNames, {"High"; "Low"});
%!   assert (s.x.Values, int32 ([10; 1]));
%!   assert (s.x.ValueIndices, uint32 ([1, 2, 1]));
%! unwind_protect_cleanup
%!   cd ("..");
%!   unlink (fullfile (tempdir (), "oct-enum-save.mat"));
%! end_unwind_protect
%!warning <load: enumeration class 'SaveColor' has no member 'Green'.  Element loaded as struct>
%! clear classes;
%! o = SaveHolder ();
%! o.c = SaveColor.Green;
%! o.n = 3;
%! save ("-text", fullfile (tempdir (), "oct-enum-save.text"), "o");
%! unwind_protect
%!   cd ("changed-enum");
%!   clear classes;
%!   s = load (fullfile (tempdir (), "oct-enum-save.text"));
%!   assert (class (s.o), "SaveHolder");
%!   assert (s.o.c.ValueNames, {"Green"});
%!   assert (s.o.n, 3);
%! unwind_protect_cleanup
%!   cd ("..");
%!   unlink (fullfile (tempdir (), "oct-enum-save.text"));
%! end_unwind_protect
%!warning <load: enumeration class 'SaveColor' has no member 'Green'.  Element loaded as struct>
%! clear classes;
%! x = [SaveColor.Red, SaveColor.Green; SaveColor.Blue, SaveColor.Red];
%! save ("-binary", fullfile (tempdir (), "oct-enum-save.binary"), "x");
%! unwind_protect
%!   cd ("changed-enum");
%!   clear classes;
%!   s = load (fullfile (tempdir (), "oct-enum-save.binary"));
%!   assert (s.x.ValueNames, {"Red"; "Blue"; "Green"});
%!   assert (size (s.x.Values), [3, 1]);
%!   assert (isstruct (s.x.Values));
%!   assert (fieldnames (s.x.Values), cell (0, 1));
%!   assert (s.x.ValueIndices, uint32 ([1, 3; 2, 1]));
%! unwind_protect_cleanup
%!   cd ("..");
%!   unlink (fullfile (tempdir (), "oct-enum-save.binary"));
%! end_unwind_protect
%!warning <load: enumeration class 'SaveRank' has no member 'High'.  Element loaded as struct>
%! clear classes;
%! x = [SaveRank.High, SaveRank.Low, SaveRank.High];
%! save ("-binary", fullfile (tempdir (), "oct-enum-save.binary"), "x");
%! unwind_protect
%!   cd ("changed-enum");
%!   clear classes;
%!   s = load (fullfile (tempdir (), "oct-enum-save.binary"));
%!   assert (s.x.ValueNames, {"High"; "Low"});
%!   assert (s.x.Values, int32 ([10; 1]));
%!   assert (s.x.ValueIndices, uint32 ([1, 2, 1]));
%! unwind_protect_cleanup
%!   cd ("..");
%!   unlink (fullfile (tempdir (), "oct-enum-save.binary"));
%! end_unwind_protect
%!warning <load: enumeration class 'SaveColor' has no member 'Green'.  Element loaded as struct>
%! clear classes;
%! o = SaveHolder ();
%! o.c = SaveColor.Green;
%! o.n = 3;
%! save ("-binary", fullfile (tempdir (), "oct-enum-save.binary"), "o");
%! unwind_protect
%!   cd ("changed-enum");
%!   clear classes;
%!   s = load (fullfile (tempdir (), "oct-enum-save.binary"));
%!   assert (class (s.o), "SaveHolder");
%!   assert (s.o.c.ValueNames, {"Green"});
%!   assert (s.o.n, 3);
%! unwind_protect_cleanup
%!   cd ("..");
%!   unlink (fullfile (tempdir (), "oct-enum-save.binary"));
%! end_unwind_protect

## A member whose value has changed loads by its name, with its new value.
%!warning <load: the value of member 'High' of the enumeration class 'SaveLevel' differs from the saved value; loaded with the current value>
%! clear classes;
%! x = SaveLevel.High;
%! save ("-text", fullfile (tempdir (), "oct-enum-save.text"), "x");
%! unwind_protect
%!   cd ("changed-enum");
%!   clear classes;
%!   s = load (fullfile (tempdir (), "oct-enum-save.text"));
%!   assert (s.x == SaveLevel.High);
%!   assert (int32 (s.x), int32 (20));
%! unwind_protect_cleanup
%!   cd ("..");
%!   unlink (fullfile (tempdir (), "oct-enum-save.text"));
%! end_unwind_protect
%!warning <load: the value of member 'High' of the enumeration class 'SaveLevel' differs from the saved value; loaded with the current value>
%! clear classes;
%! x = SaveLevel.High;
%! save ("-v6", fullfile (tempdir (), "oct-enum-save.mat"), "x");
%! unwind_protect
%!   cd ("changed-enum");
%!   clear classes;
%!   s = load (fullfile (tempdir (), "oct-enum-save.mat"));
%!   assert (s.x == SaveLevel.High);
%!   assert (int32 (s.x), int32 (20));
%! unwind_protect_cleanup
%!   cd ("..");
%!   unlink (fullfile (tempdir (), "oct-enum-save.mat"));
%! end_unwind_protect
%!warning <load: the value of member 'High' of the enumeration class 'SaveLevel' differs from the saved value; loaded with the current value>
%! clear classes;
%! x = SaveLevel.High;
%! save ("-binary", fullfile (tempdir (), "oct-enum-save.binary"), "x");
%! unwind_protect
%!   cd ("changed-enum");
%!   clear classes;
%!   s = load (fullfile (tempdir (), "oct-enum-save.binary"));
%!   assert (s.x == SaveLevel.High);
%!   assert (int32 (s.x), int32 (20));
%! unwind_protect_cleanup
%!   cd ("..");
%!   unlink (fullfile (tempdir (), "oct-enum-save.binary"));
%! end_unwind_protect

## A class that is an enumeration class on saving but not on loading, or the
## other way round, is not the class that was saved.
%!error <load: the file holds members of class 'SaveWasEnum', which is not an enumeration class>
%! clear classes;
%! x = SaveWasEnum.A;
%! save ("-text", fullfile (tempdir (), "oct-enum-save.text"), "x");
%! unwind_protect
%!   cd ("changed-enum");
%!   clear classes;
%!   s = load (fullfile (tempdir (), "oct-enum-save.text"));
%! unwind_protect_cleanup
%!   cd ("..");
%!   unlink (fullfile (tempdir (), "oct-enum-save.text"));
%! end_unwind_protect
%!error <load: the file holds objects of the enumeration class 'SaveNowEnum' that are not members>
%! clear classes;
%! x = SaveNowEnum ();
%! save ("-text", fullfile (tempdir (), "oct-enum-save.text"), "x");
%! unwind_protect
%!   cd ("changed-enum");
%!   clear classes;
%!   s = load (fullfile (tempdir (), "oct-enum-save.text"));
%! unwind_protect_cleanup
%!   cd ("..");
%!   unlink (fullfile (tempdir (), "oct-enum-save.text"));
%! end_unwind_protect
%!error <load: the file holds members of class 'SaveWasEnum', which is not an enumeration class>
%! clear classes;
%! x = SaveWasEnum.A;
%! save ("-binary", fullfile (tempdir (), "oct-enum-save.binary"), "x");
%! unwind_protect
%!   cd ("changed-enum");
%!   clear classes;
%!   s = load (fullfile (tempdir (), "oct-enum-save.binary"));
%! unwind_protect_cleanup
%!   cd ("..");
%!   unlink (fullfile (tempdir (), "oct-enum-save.binary"));
%! end_unwind_protect
%!error <load: the file holds objects of the enumeration class 'SaveNowEnum' that are not members>
%! clear classes;
%! x = SaveNowEnum ();
%! save ("-binary", fullfile (tempdir (), "oct-enum-save.binary"), "x");
%! unwind_protect
%!   cd ("changed-enum");
%!   clear classes;
%!   s = load (fullfile (tempdir (), "oct-enum-save.binary"));
%! unwind_protect_cleanup
%!   cd ("..");
%!   unlink (fullfile (tempdir (), "oct-enum-save.binary"));
%! end_unwind_protect

## Members in MAT-files written by Matlab R2024a, from the classes in this
## folder and the commands:
##   r = [Color.Red, Color.Red; Color.Blue, Color.Green];
##   d = [Level.High, Level.Low, Level.High];
##   a = [LevelAlias.Off, LevelAlias.None];
##   e = Color.empty(0, 3);
##   n = repmat(Color.Red, [1 2 2]); n(1, 2, 2) = Color.Blue;
##   p = enumpk.PColor.Down;  h = HidEnum.Y;  hs = HState.On;  hs.Count = 5;
##   st.c = Color.Blue;  k = {Color.Red, 5};
##   o = SaveHolder;  o.c = SaveColor.Green;  o.n = 3;
##   save('mat-enum-v6.mat', 'r', 'd', 'a', 'e', 'n', 'p', 'h', 'hs', ...
##        'st', 'k', 'o', '-v6');
##   save('mat-enum-v7.mat', 'r', 'd', '-v7');
## and, each as x saved with '-v6', [SaveColor.Red, SaveColor.Green;
## SaveColor.Blue, SaveColor.Red] in mat-enum-color.mat, [SaveRank.High,
## SaveRank.Low, SaveRank.High] in mat-enum-rank.mat, SaveLevel.High in
## mat-enum-level.mat, NoSuchEnum.B (a class not here) in mat-enum-missing.mat,
## SaveWasEnum.A in mat-enum-wasenum.mat and SaveNowEnum in
## mat-enum-nowenum.mat; o in mat-enum-holder.mat.
%!test
%! s = load ("mat-enum-v6.mat");
%! assert (isequal (s.r, [Color.Red, Color.Red; Color.Blue, Color.Green]));
%! assert (isequal (s.d, [Level.High, Level.Low, Level.High]));
%! assert (int32 (s.d), int32 ([10, 1, 10]));
%! assert (s.a, [LevelAlias.Off, LevelAlias.Off]);
%! assert (class (s.e), "Color");
%! assert (size (s.e), [0, 3]);
%! assert (size (s.n), [1, 2, 2]);
%! assert (s.n(:).' == [Color.Red, Color.Red, Color.Red, Color.Blue]);
%! assert (s.p == enumpk.PColor.Down);
%! assert (s.h == HidEnum.Y);
%! assert (s.hs == HState.On);
%! assert (s.st.c == Color.Blue);
%! assert (s.k{1} == Color.Red);
%! assert (s.k{2}, 5);
%! assert (s.o.c == SaveColor.Green);
%! assert (s.o.n, 3);
%!testif HAVE_ZLIB
%! s = load ("mat-enum-v7.mat");
%! assert (isequal (s.r, [Color.Red, Color.Red; Color.Blue, Color.Green]));
%! assert (isequal (s.d, [Level.High, Level.Low, Level.High]));

## A member the class no longer has, a changed value, a missing class, and a
## class that changed kind, in Matlab's files.  The changed definitions are
## in changed-enum.
%!warning <load: enumeration class 'SaveColor' has no member 'Green'.  Element loaded as struct>
%! clear classes;
%! unwind_protect
%!   cd ("changed-enum");
%!   clear classes;
%!   s = load (fullfile ("..", "mat-enum-color.mat"));
%!   assert (s.x.ValueNames, {"Red"; "Blue"; "Green"});
%!   assert (size (s.x.Values), [3, 1]);
%!   assert (fieldnames (s.x.Values), cell (0, 1));
%!   assert (s.x.ValueIndices, uint32 ([1, 3; 2, 1]));
%! unwind_protect_cleanup
%!   cd ("..");
%! end_unwind_protect
%!warning <load: enumeration class 'SaveRank' has no member 'High'.  Element loaded as struct>
%! clear classes;
%! unwind_protect
%!   cd ("changed-enum");
%!   clear classes;
%!   s = load (fullfile ("..", "mat-enum-rank.mat"));
%!   assert (s.x.ValueNames, {"High"; "Low"});
%!   assert (s.x.Values, int32 ([10; 1]));
%!   assert (s.x.ValueIndices, uint32 ([1, 2, 1]));
%! unwind_protect_cleanup
%!   cd ("..");
%! end_unwind_protect
%!warning <load: enumeration class 'SaveColor' has no member 'Green'.  Element loaded as struct>
%! clear classes;
%! unwind_protect
%!   cd ("changed-enum");
%!   clear classes;
%!   s = load (fullfile ("..", "mat-enum-holder.mat"));
%!   assert (class (s.o), "SaveHolder");
%!   assert (s.o.c.ValueNames, {"Green"});
%!   assert (s.o.n, 3);
%! unwind_protect_cleanup
%!   cd ("..");
%! end_unwind_protect
%!warning <load: the value of member 'High' of the enumeration class 'SaveLevel' differs from the saved value; loaded with the current value>
%! clear classes;
%! unwind_protect
%!   cd ("changed-enum");
%!   clear classes;
%!   s = load (fullfile ("..", "mat-enum-level.mat"));
%!   assert (s.x, SaveLevel.High);
%!   assert (int32 (s.x), int32 (20));
%! unwind_protect_cleanup
%!   cd ("..");
%! end_unwind_protect
%!warning <load: the file holds members of class 'SaveWasEnum', which is not an enumeration class.  Element loaded as struct>
%! clear classes;
%! unwind_protect
%!   cd ("changed-enum");
%!   clear classes;
%!   s = load (fullfile ("..", "mat-enum-wasenum.mat"));
%!   assert (isfield (s.x, "EnumerationInstanceTag"));
%! unwind_protect_cleanup
%!   cd ("..");
%! end_unwind_protect
%!warning <load: the file holds objects of the enumeration class 'SaveNowEnum' that are not members.  Element loaded as uint32>
%! clear classes;
%! unwind_protect
%!   cd ("changed-enum");
%!   clear classes;
%!   s = load (fullfile ("..", "mat-enum-nowenum.mat"));
%!   assert (class (s.x), "uint32");
%! unwind_protect_cleanup
%!   cd ("..");
%! end_unwind_protect
%!warning <load: class 'NoSuchEnum' not found.  Element loaded as struct>
%! s = load ("mat-enum-missing.mat");
%! assert (isfield (s.x, "EnumerationInstanceTag"));

## Members cannot be saved to an HDF5 file.  The failed save leaves no file
## behind and does not keep the file open, also when the member is nested:
## the second test sees an open file through /proc on Linux.
%!testif HAVE_HDF5
%! s.c = Color.Red;
%! a = 1;
%! f = tempname ();
%! msg = ["save: saving members of the enumeration class 'Color' ", ...
%!        "is not supported"];
%! fail ("save ('-hdf5', f, 's')", msg);
%! assert (! exist ([f, ".saving_in_progress"], "file"));
%! unwind_protect
%!   save ("-hdf5", f, "a");
%!   x = load (f);
%!   assert (x.a, 1);
%! unwind_protect_cleanup
%!   unlink (f);
%! end_unwind_protect
%!testif HAVE_HDF5; exist ("/proc/self/fd", "dir")
%! s.c = Color.Red;
%! f = tempname ();
%! msg = ["save: saving members of the enumeration class 'Color' ", ...
%!        "is not supported"];
%! fail ("save ('-hdf5', f, 's')", msg);
%! fds = readdir ("/proc/self/fd");
%! links = cellfun (@(fd) readlink (fullfile ("/proc/self/fd", fd)), fds,
%!                  "UniformOutput", false);
%! assert (! any (strncmp (links, f, numel (f))));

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

## Arithmetic is not defined for members, nor are ordering operators for
## members of a value class.  Members of a handle class are ordered as handle
## objects.
%!error <plus method not defined for Color class> x = Color.Red + 1;
%!error <lt method not defined for Color class> x = Color.Red < Color.Blue;
%!assert (islogical (HColor.Red < HColor.Blue))

## sort, unique and sortrows order members in the order in which their class
## defines them; issorted is not defined for them.  Values from Matlab R2024a.
%!assert (cellstr (sort ([Color.Blue, Color.Red, Color.Green])),
%!        {"Red", "Green", "Blue"})
%!assert (cellstr (sort ([Color.Blue, Color.Red, Color.Green], "descend")),
%!        {"Blue", "Green", "Red"})
%!assert (size (sort ([Color.Blue; Color.Red])), [2, 1])
%!test
%! m = [Color.Blue, Color.Red; Color.Green, Color.Red];
%! assert (cellstr (sort (m)), {"Green", "Red"; "Blue", "Red"});
%! assert (cellstr (sort (m, 2)), {"Red", "Blue"; "Red", "Green"});
%!test
%! [s, i] = sort ([Color.Blue, Color.Red, Color.Green, Color.Red]);
%! assert (cellstr (s), {"Red", "Red", "Green", "Blue"});
%! assert (i, [2, 4, 3, 1]);
%!assert (size (sort (Color.empty)), [0, 0])
%!assert (sort (Color.Red) == Color.Red)
%!assert (cellstr (unique ([Color.Blue, Color.Red, Color.Blue])),
%!        {"Red", "Blue"})
%!assert (cellstr (unique ([Color.Blue, Color.Red, Color.Blue], "stable")),
%!        {"Blue", "Red"})
%!test
%! [u, i, j] = unique ([Color.Blue, Color.Red, Color.Blue]);
%! assert (i, [2; 1]);
%! assert (j, [2; 1; 2]);
%!assert (size (unique ([Color.Blue; Color.Red; Color.Blue])), [2, 1])
%!assert (cellstr (sortrows ([Color.Blue; Color.Red])), {"Red"; "Blue"})
%!assert (cellstr (sortrows ([Color.Blue; Color.Red], -1)), {"Blue"; "Red"})
%!assert (cellstr (sortrows ([Color.Blue, Color.Red; Color.Blue, Color.Green],
%!                          [1, -2])), {"Blue", "Green"; "Blue", "Red"})
%!assert (cellstr (sortrows ([Color.Blue, Color.Red; Color.Red, Color.Green])),
%!        {"Red", "Green"; "Blue", "Red"})
%!test
%! [s, i] = sortrows ([Color.Blue; Color.Red; Color.Green]);
%! assert (i, [2; 3; 1]);
%!error <issorted: not defined for members of the enumeration class 'Color'>
%! issorted ([Color.Red, Color.Blue])
%!error <issorted: not defined for members of the enumeration class 'Color'>
%! issorted ([Color.Red; Color.Blue], "rows")

## Members of a handle class sort in the order of their handles, which is the
## order of the definition.
%!test
%! s = sort ([HColor.Blue, HColor.Red]);
%! assert (cellstr (s), {"Red", "Blue"});
%! assert (s(1) < s(2));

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

## The printf family prints a member for %s by what char returns, its name
## unless the class defines char, and a member of a class derived from a
## built-in class by its value for any other conversion but %c.
%!assert (sprintf ("%s", Color.Red), "Red")
%!assert (sprintf ("%s|", [Color.Red, Color.Green; Color.Blue, Color.Red]),
%!        "Red|Blue|Green|Red|")
%!assert (sprintf ("%.3s", Color.Green), "Gre")
%!assert (sprintf ("[%s]", Color.empty), "[]")
%!assert (sprintf ("%s", Coin.Heads), "coin")
%!assert (sprintf ("%s", DerivedEnum.A), "base char")
%!assert (sprintf ("%s", Level.High), "High")
%!assert (sprintf ("%d|%s|", [Level.Low, Level.High]), "1|High|")
%!assert (sprintf ("%x %g", Level.High, Level.High), "a 10")
%!assert (sprintf ("%*d|", Level.Low, 7), "7|")
%!assert (sprintf ("%s|", Color.Red, "x", 7), ["Red|x|", char(7), "|"])
%!error <Red and High> error ("%s and %s", Color.Red, Level.High)
%!error <sprintf: conversion to number from Color is not possible>
%! sprintf ("%d", Color.Red);
%!error <sprintf: conversion to number from Color is not possible>
%! sprintf ("%*d|", Color.Red, 7);
%!error <sprintf: unable to convert Level element to one character>
%! sprintf ("%c", Level.High);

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

## Display.  The blank lines follow the spacing of format, which a user may
## have set to compact, so the tests that show them fix it to loose.
%!function str = evalc_loose (code)
%!  [~, spacing] = format ();
%!  unwind_protect
%!    format loose;
%!    str = evalc (code);
%!  unwind_protect_cleanup
%!    format (spacing);
%!  end_unwind_protect
%!endfunction

%!assert (evalc ("disp (Color.Red)"), "    Red\n")
%!assert (evalc_loose ("x = Color.Red"),
%!        "x =\n\n  Color enumeration\n\n    Red\n\n")
%!test
%! str = evalc_loose ("x = [Color.Red, Color.Blue; Color.Green, Color.Red]");
%! assert (str, ["x =\n\n  2x2 Color enumeration array\n\n", ...
%!               "    Red      Blue\n    Green    Red\n\n"]);
%!assert (evalc_loose ("x = Color.empty"),
%!        "x =\n\n  0x0 empty Color enumeration.\n\n")
%!test
%! str = evalc_loose ("x = cat (3, Color.Red, Color.Blue)");
%! assert (str, ["x =\n\n  1x1x2 Color enumeration array\n\n", ...
%!               "ans(:,:,1) =\n\n    Red\n\nans(:,:,2) =\n\n    Blue\n\n"]);
%!assert (evalc_loose ("x = DispEnum.A"), "x =\n\ncustom disp\n\n")

## An enumeration class may derive from a numeric or logical class.  Each
## member is an object of the class whose value is of the built-in class.
%!assert (class (Level.High), "Level")
%!assert (isobject (Level.High))
%!assert (isenum (Level.High))
%!assert (isa (Level.High, "int32"))
%!assert (isa (Level.High, "integer"))
%!assert (isa (Level.High, "numeric"))
%!assert (isa (Level.High, "float"), false)
%!assert (isa (Ratio.Half, "float"))
%!assert (isinteger (Level.High))
%!assert (isnumeric (Level.High))
%!assert (islogical (OnOff.On))
%!assert (isnumeric (Color.Red), false)
%!assert (isa (DblEnum.Half, "double"))
%!assert (isfloat (DblEnum.Half))
%!assert (isa (inputParser (), {""}), false)
%!test
%! mc = ?Level;
%! assert (mc.SuperclassList.Name, "int32");
%!assert (evalc_loose ("x = Level.High"),
%!        "x =\n\n  Level enumeration\n\n    High\n\n")
%!assert (hello (IntMixin.A), "hello")

## The value of a member is its argument converted by the built-in class, or
## what the constructor gives the built-in class with obj@int32 (...).  A
## member with the value of a member defined before it is that member.
%!assert (int32 (Level.High), int32 (10))
%!assert (int32 (LevelAlias.On), int32 (1))
%!assert (int32 (CtorSum.B), int32 (4))
%!assert (LevelAlias.None == LevelAlias.Off)
%!assert (char (LevelAlias.None), "Off")
%!assert (char (CtorSum.C), "B")
%!assert (LevelAlias.None == "None", false)
%!test
%! [m, s] = enumeration ("LevelAlias");
%! assert (cellstr (m), {"Off"; "Off"; "On"});
%! assert (s, {"Off"; "None"; "On"});
%!assert (evalc ("enumeration LevelAlias"),
%!        "enumerations for class LevelAlias:\n\n  Off\n  On\n\n")

%!error <in definition of enumeration member 'A' in class 'IntTwoArgs': too many input arguments: a member of an enumeration class derived from a built-in class has one value>
%! IntTwoArgs.A;
%!error <in definition of enumeration member 'A' in class 'IntVecArg': the value of a member of an enumeration class must be a scalar>
%! IntVecArg.A;
%!error <in definition of enumeration member 'A' in class 'IntNoValue': no value provided: an enumeration class derived from a built-in class needs one value for each member>
%! IntNoValue.A;
%!error <in definition of enumeration member 'A' in class 'IntCtorNoSuper': no value provided: an enumeration class derived from a built-in class needs one value for each member>
%! IntCtorNoSuper.A;
%!error <in definition of enumeration member 'A' in class 'IntCtorTwice': the constructor of the built-in class 'int32' can be called only once>
%! IntCtorTwice.A;
%!error <'IntNotEnum' cannot subclass the built-in class 'int32' because only an enumeration class can>
%! IntNotEnum ();
%!error <'CharEnum' cannot inherit from 'char', because it is sealed>
%! CharEnum.A;
%!error <non handle-compatible class: cannot mix handle and non-HandleCompatible classes>
%! IntHandle.A;
%!error <'IntSingle' cannot subclass both 'int32' and 'single' because a class can derive from only one built-in class>
%! IntSingle.A;
%!error <'IntProp' cannot define or inherit properties because it is an enumeration class derived from the built-in class 'int32'>
%! IntProp.A;
%!error <'IntPropMixin' cannot define or inherit properties because it is an enumeration class derived from the built-in class 'int32'>
%! IntPropMixin.A;
%!error <in definition of enumeration member 'A' in class 'DblComplex': the value of a member of an enumeration class must be real>
%! DblComplex.A;
%!error <in definition of enumeration member 'A' in class 'IntCtorEarly': the value of an object of the enumeration class 'IntCtorEarly' is not set yet>
%! IntCtorEarly.A;
%!error <in definition of enumeration member 'A' in class 'IntCtorOtherVar': cannot call superclass constructor with variable 'y'>
%! IntCtorOtherVar.A;
%!assert (int64 (Int64Enum.B) - int64 (Int64Enum.A), int64 (1))
%!assert (Int64Enum.B == Int64Enum.A, false)

## NaN is the value of a member whose value is NaN, so a later NaN member is
## an alias and NaN converts to that member.  Members compare as their values
## do, so a NaN member equals nothing, as in Matlab.
%!assert (char (DblNaNEnum.Bad2), "Bad")
%!assert (char (DblNaNEnum (NaN)), "Bad")
%!test
%! y = [DblNaNEnum.One, NaN];
%! assert (char (y(2)), "Bad");
%!assert (DblNaNEnum.Bad == DblNaNEnum.Bad, false)
%!assert (isequal (DblNaNEnum.Bad, DblNaNEnum.Bad), false)
%!assert (isequaln (DblNaNEnum.Bad, DblNaNEnum.Bad))
%!assert (ismember (DblNaNEnum.Bad, [DblNaNEnum.One, DblNaNEnum.Bad]), false)
%!test
%! s = sort ([DblNaNEnum.Bad, DblNaNEnum.Two, DblNaNEnum.One]);
%! assert (cellstr (s), {"One", "Two", "Bad"});
%!test
%! m = median ([DblNaNEnum.One, DblNaNEnum.Two, DblNaNEnum.Bad]);
%! assert (char (m), "Bad");
%!assert (median ([DblNaNEnum.One, DblNaNEnum.Two, DblNaNEnum.Bad], "omitnan"),
%!        1.5)
%!test
%! m = median ([DblNaNEnum.One, DblNaNEnum.Bad, DblNaNEnum.Two, DblNaNEnum.Two],
%!             "omitnan");
%! assert (class (m), "DblNaNEnum");
%! assert (char (m), "Two");

## Functions and operators that the class does not define work on the
## values, and give values of the built-in class.
%!assert (double (Level.High), 10)
%!assert (double ([Level.Low, Level.High]), [1, 10])
%!assert (logical (Level.Low), true)
%!assert (sprintf ("%d", Level.High), "10")
%!assert (num2str ([Level.Low, Level.High]), num2str (int32 ([1, 10])))
%!assert (Level.High + 1, int32 (11))
%!assert (Level.High * 2.5, int32 (25))
%!assert (Level.High + Level.Low, int32 (11))
%!assert (-Level.High, int32 (-10))
%!assert (Level.High > Level.Low)
%!assert (Level.High > 5)
%!assert (! Level.Low, false)
%!assert (OnOff.On & true, true)
%!assert (Byte.Big + 100, uint8 (255))
%!assert (Ratio.Half + 1, single (1.5))
%!assert (DblEnum.Half + 1, 1.5)
%!assert (twice (Level.High), int32 (20))
%!assert (mod (Level.High, 3), int32 (1))
%!assert (abs (Level.High), int32 (10))
%!assert (max ([Level.Low, Level.High]), int32 (10))
%!assert (min ([Level.Low, Level.High]), int32 (1))
%!assert (cumsum ([Level.Low, Level.High]), int32 ([1, 11]))
%!assert (nnz ([Level.Low, Level.High]), 2)
%!test
%! x = (1:20) * 10;
%! assert (x(Level.High), 100);
%! assert (x([Level.Low, Level.High]), [10, 100]);
%!test
%! ok = false;
%! if (Level.Low)
%!   ok = true;
%! endif
%! assert (ok);
%!test
%! a = zeros (1, 3);
%! a(2) = Level.High;
%! assert (a, [0, 10, 0]);
%!test
%! a = zeros (1, 2, "int8");
%! a(1) = Level.High;
%! assert (a, int8 ([10, 0]));
%!assert (logical (OnOff.On), true)
%!test
%! a = false (1, 2);
%! a(1) = OnOff.On;
%! assert (a, [true, false]);
%!error <binary operator '\+' not implemented for 'int32 scalar' by 'int8 scalar' operations>
%! x = Level.High + int8 (1);
%!error <colon method not defined for class Level>
%! x = 1:Level.High;
%!error <colon method not defined for class Level>
%! x = Level.Low:Level.High;
%!error <colon method not defined for class Color>
%! x = 1:Color.Red;
%!assert (IntColon.A:IntColon.B, "own colon")

## The logical method of the class comes before the value of the member
%!assert <*69085> (IntLogical.Zero && true, true)
%!assert <*69085> (IntLogical.One && true, false)
%!error <invalid conversion from Color object to logical value>
%! Color.Red && true;

## The bit functions work on the values, as the methods of the built-in class
## do in Matlab.
%!assert (bitand (Level.High, 2), int32 (2))
%!assert (bitor (Level.High, 1), int32 (11))
%!assert (bitxor (Level.High, 3), int32 (9))
%!assert (bitshift (Level.High, 1), int32 (20))
%!assert (bitcmp (Byte.Big), uint8 (55))
%!assert (bitset (Level.High, 1), int32 (11))

## Members stay members in concatenation, indexing, sort, unique, mode, and
## the median of an odd number of members.  They sort by value.
%!test
%! s = sort ([Level.High, Level.Low]);
%! assert (class (s), "Level");
%! assert (s, [Level.Low, Level.High]);
%!test
%! [~, i] = sort ([Level.High, Level.Low]);
%! assert (i, [2, 1]);
%!assert (sort ([Level.Low, Level.High], "descend"), [Level.High, Level.Low])
%!assert (sort ([Rank.Three, Rank.One, Rank.Two]),
%!        [Rank.One, Rank.Two, Rank.Three])
%!test
%! m = [Level.High, Level.Low; Level.Low, Level.High];
%! assert (sort (m), [Level.Low, Level.Low; Level.High, Level.High]);
%! assert (sort (m, 2), [Level.Low, Level.High; Level.Low, Level.High]);
%!assert (issorted ([Level.Low, Level.High]))
%!assert (issorted ([Level.High, Level.Low]), false)

## sort and issorted take members by value, MissingPlacement and the strict
## modes included; values from Matlab R2024a
%!assert (issorted ([Level.Low, Level.High], "strictascend"))
%!test
%! [s, i] = sort ([DblNaNEnum.Two, DblNaNEnum.Bad, DblNaNEnum.One],
%!                "MissingPlacement", "first");
%! assert (cellstr (s), {"Bad", "One", "Two"});
%! assert (i, [2, 3, 1]);
%!assert (cellstr (sort ([DblNaNEnum.Two, DblNaNEnum.Bad, DblNaNEnum.One],
%!                       "descend", "MissingPlacement", "last")),
%!        {"Two", "One", "Bad"})
%!assert (issorted ([DblNaNEnum.One, DblNaNEnum.Bad]))
%!assert (! issorted ([DblNaNEnum.One, DblNaNEnum.Bad], "strictascend"))
%!assert (issorted ([DblNaNEnum.Bad, DblNaNEnum.One],
%!                  "MissingPlacement", "first"))
%!assert (! issorted ([DblNaNEnum.One, DblNaNEnum.Two;
%!                     DblNaNEnum.Two, DblNaNEnum.One], 1))
%!error <'MissingPlacement' is not supported for objects of class 'Color'>
%! sort ([Color.Red, Color.Blue], "MissingPlacement", "first");
%!assert (cellstr (sort ([DblNaNEnum.Two, DblNaNEnum.Bad, DblNaNEnum.One],
%!                       "ComparisonMethod", "abs")), {"One", "Two", "Bad"})
%!assert (issorted ([DblNaNEnum.One, DblNaNEnum.Two], "ComparisonMethod", "abs"))
%!error <'ComparisonMethod' is not supported for objects of class 'Color'>
%! sort ([Color.Red, Color.Blue], "ComparisonMethod", "abs");
%!error <'ComparisonMethod' is not supported for objects of class 'Color'>
%! issorted ([Color.Red, Color.Blue], "ComparisonMethod", "abs");
%!error <'MissingPlacement' is not supported for objects of class 'Color'>
%! sortrows ([Color.Blue; Color.Red], "MissingPlacement", "first");
%!assert (cellstr (sortrows ([DblNaNEnum.Two; DblNaNEnum.Bad; DblNaNEnum.One],
%!                           "MissingPlacement", "first")),
%!        {"Bad"; "One"; "Two"})
%!assert (sortrows ([Level.High; Level.Low]), [Level.Low; Level.High])
%!assert (sortrows ([Level.High; Level.Low], -1), [Level.High; Level.Low])
%!test
%! x = cat (3, Level.High, Level.Low);
%! [s, i] = sort (x, 3);
%! assert (class (s), "Level");
%! assert (s(1,1,1), Level.Low);
%! assert (s(1,1,2), Level.High);
%! assert (i, cat (3, 2, 1));
%!test
%! c = num2cell ([Level.Low, Level.High]);
%! assert (class (c{1}), "Level");
%! assert (c{2}, Level.High);
%!test
%! q = unique ([Level.High, Level.Low, Level.High]);
%! assert (class (q), "Level");
%! assert (q, [Level.Low, Level.High]);
%!test
%! [m, f, c] = mode ([Level.High, Level.Low, Level.High]);
%! assert (class (m), "Level");
%! assert (m, Level.High);
%! assert (f, 2);
%! assert (class (c{1}), "Level");
%!assert (mode ([Level.Low, Level.High]), Level.Low)
%!assert (mode ([10, 10, 1], Level.Low), [10, 10, 1])
%!test
%! m = median ([Level.High, Level.Low, Level.High]);
%! assert (class (m), "Level");
%! assert (m, Level.High);
%!assert (median ([Level.Low, Level.High]), int32 (6))
%!assert (median ([Rank.One, Rank.Three]), int32 (2))
%!test
%! w = [Rank.One, Rank.Three; Rank.Three, Rank.Three; Rank.One, Rank.One];
%! assert (class (median (w)), "Rank");
%! assert (median (w, 2), int32 ([2; 3; 1]));
%! assert (median (w, "all"), int32 (2));
%! assert (median (w, [1, 2]), int32 (2));
%!assert (median ([1, 2, 3], Level.Low), [1, 2, 3])
%!assert (median ([Level.High, Level.Low, Level.High], "double"), 10)
%!test
%! v = [Level.Low, Level.High];
%! assert (class (v), "Level");
%! assert (class (v'), "Level");
%! assert (class (v(2)), "Level");
%! assert (class (repmat (Level.Low, 1, 2)), "Level");
%!test
%! x = Level.High;
%! x(3) = Level.High;
%! assert (x, [Level.High, Level.Low, Level.High]);

## Calling the class converts a number to the member with that value, once
## the built-in class has converted it, and so do concatenation and indexed
## assignment.  A member of the class converts to itself.
%!assert (Level (10) == Level.High)
%!assert (Level (int8 (10)) == Level.High)
%!assert (Level (10.4) == Level.High)
%!assert (Level ([1, 10]) == [Level.Low, Level.High])
%!assert (Level ("High") == Level.High)
%!assert (Level (Level.High) == Level.High)
%!assert (Color (Color.Red) == Color.Red)
%!assert (OnOff (true) == OnOff.On)
%!test
%! y = [Level.Low, 10];
%! assert (class (y), "Level");
%! assert (y, [Level.Low, Level.High]);
%!test
%! e = [Level.Low, Level.Low];
%! e(2) = 10;
%! assert (e, [Level.Low, Level.High]);
%!error <input does not correspond to a member of the enumeration class 'Level'>
%! x = Level (3);
%!error <input does not correspond to a member of the enumeration class 'Level'>
%! x = [Level.Low, 5];
%!error <input does not correspond to a member of the enumeration class 'Level'>
%! e = [Level.Low, Level.Low];
%! e(2) = 5;

## A member equals a number with its value, and text with its name.
%!assert (Level.High == 10)
%!assert (Level.High == 5, false)
%!assert (Level.High == [1, 10], [false, true])
%!assert (Level.High == "High")
%!assert (Level.High == "Low", false)
%!assert (Level.High != 10, false)
%!assert (Level.High != "High", false)
%!assert (isequal (Level.High, 10))
%!assert (isequal (10, Level.High))
%!assert (isequal (Level.High, int32 (10)))
%!assert (isequal (Level.High, "High"))
%!assert (isequal ([Level.Low, Level.High], [1, 10]))
%!assert (isequal ([Level.Low, Level.High], {"Low", "High"}))
%!assert (isequaln (Level.High, 10))
%!assert (isequaln (Level.High, "High"))
%!assert (ismember (Level.High, [1, 10]))
%!assert (ismember (10, [Level.Low, Level.High]))
%!assert (ismember (5, [Level.Low, Level.High]), false)
%!assert (ismember (Level.High, {"High"}))
%!test
%! [tf, loc] = ismember (10, [Level.Low, Level.High]);
%! assert (tf);
%! assert (loc, 2);
%!assert (strcmp (Level.High, "High"))
%!assert (strcmp (Level.High, 10), false)

## switch matches a member, as the value or as a label, with eq.
%!test
%! x = "";
%! switch (Level.High)
%!   case 10
%!     x = "ten";
%! endswitch
%! assert (x, "ten");
%!test
%! x = "";
%! switch (10)
%!   case Level.High
%!     x = "member";
%! endswitch
%! assert (x, "member");
%!test
%! x = "";
%! switch ("High")
%!   case Level.High
%!     x = "member";
%! endswitch
%! assert (x, "member");
%!test
%! x = "";
%! switch ("Red")
%!   case Color.Red
%!     x = "member";
%! endswitch
%! assert (x, "member");
%!test
%! x = "";
%! switch ([10, 10])
%!   case Level.High
%!     x = "member";
%! endswitch
%! assert (x, "");

## The set functions take numbers that are values of members, and return
## members sorted by value, or in the order of their arguments with "stable".
## Given text, they return names.
%!assert (union (Level.High, Level.Low), [Level.Low, Level.High])
%!assert (union ([Rank.Three, Rank.One], Rank.Two),
%!        [Rank.One, Rank.Two, Rank.Three])
%!assert (union ([Rank.Three, Rank.One], Rank.Two, "stable"),
%!        [Rank.Three, Rank.One, Rank.Two])
%!assert (union ([Level.High, Level.Low], [1, 10]), [Level.Low, Level.High])
%!assert (intersect ([Level.High, Level.Low], 10),  Level.High)
%!assert (setdiff ([Level.Low, Level.High], 1), Level.High)
%!test
%! s = setxor ([Level.Low, Level.High], [10, 1]);
%! assert (class (s), "Level");
%! assert (size (s), [1, 0]);
%!test
%! [c, ia, ib] = intersect ([Level.High, Level.Low], [1, 10]);
%! assert (c, [Level.Low, Level.High]);
%! assert (ia, [2; 1]);
%! assert (ib, [1; 2]);
%!assert (union (Level.High, "Low"), {"High", "Low"})
%!error <input does not correspond to a member of the enumeration class 'Level'>
%! union (Level.High, 5);
%!error <union: members of different enumeration classes>
%! union (Level.High, Rank.One);
%!test
%! [~, spacing] = format ();
%! unwind_protect
%!   format compact;
%!   assert (evalc ("x = Color.Red"), "x =\n  Color enumeration\n    Red\n\n");
%! unwind_protect_cleanup
%!   format (spacing);
%! end_unwind_protect
