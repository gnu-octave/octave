## The same handle is equal to itself, and handles that refer to each other
## are compared without endless recursion
%!test <*44643>
%! a = bug44643 ();
%! b = bug44643 ();
%! a.parent = b;
%! b.child  = a;
%!
%! assert (isequal (a, a));
%! assert (! isequal (a, b));
%! assert (isequaln (a, a));
%! assert (isequal ([a, b], [a, b]));
%! assert (isequal (struct ("h", a), struct ("h", a)));
%! assert (isequal (a, a, a));
%! assert (! isequal (a, a, b));

## Two cycles of the same shape are equal
%!test <*44643>
%! a = bug44643 ();
%! b = bug44643 ();
%! a.parent = b;
%! b.child  = a;
%! c = bug44643 ();
%! d = bug44643 ();
%! c.parent = d;
%! d.child  = c;
%! assert (isequal (a, c));
%! assert (isequaln (a, c));

## A handle is equal to itself whatever its properties hold
%!test <*44643>
%! h = bug44643 ();
%! h.child = NaN;
%! assert (isequal (h, h));

## Distinct handles are compared by their properties
%!test <*44643>
%! h = bug44643 ();
%! k = bug44643 ();
%! assert (isequal (h, k));
%! h.child = 1;
%! assert (! isequal (h, k));

## The eq method of the class is not called
%!test <*44643>
%! h = bug44643_eq ();
%! assert (isequal (h, h));
%! assert (isequal (h, bug44643_eq ()));
