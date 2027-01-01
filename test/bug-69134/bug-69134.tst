## A method that overloads an operator is called for the number of outputs
## requested from the expression, as when it is called by name.

## Returns whether the caller uses its first output.
%!function r = wanted_bug69134 ()
%!  r = isargout (1);
%!endfunction

## An error if the caller does not use the output.
%!function r = needed_bug69134 ()
%!  assert (isargout (1), true);
%!  r = 1;
%!endfunction

## Binary operators
%!test <*69134>
%! x = class_bug69134 ();
%! [a, b, c] = x + 1;
%! assert ([a, b, c], [3, 3, 3]);
%!test <*69134>
%! x = class_bug69134 ();
%! [a, b, c] = x - 1;
%! assert ([a, b, c], [3, 3, 3]);
%!test <*69134>
%! x = class_bug69134 ();
%! [a, b, c] = x .* 2;
%! assert ([a, b, c], [3, 3, 3]);
%!test <*69134>
%! x = class_bug69134 ();
%! [a, b, c] = x ./ 2;
%! assert ([a, b, c], [3, 3, 3]);
%!test <*69134>
%! x = class_bug69134 ();
%! [a, b, c] = x .\ 2;
%! assert ([a, b, c], [3, 3, 3]);
%!test <*69134>
%! x = class_bug69134 ();
%! [a, b, c] = x \ 1;
%! assert ([a, b, c], [3, 3, 3]);
%!test <*69134>
%! x = class_bug69134 ();
%! [a, b, c] = 1 \ x;
%! assert ([a, b, c], [3, 3, 3]);
%!test <*69134>
%! x = class_bug69134 ();
%! [a, b, c] = x .^ 2;
%! assert ([a, b, c], [3, 3, 3]);
%!test <*69134>
%! x = class_bug69134 ();
%! [n, wanted] = x ^ 2;
%! assert (n, 2);
%! assert (wanted, true);
%!test <*69134>
%! x = class_bug69134 ();
%! [a, b, c] = x < 1;
%! assert ([a, b, c], [3, 3, 3]);
%!test <*69134>
%! x = class_bug69134 ();
%! [a, b, c] = x <= 1;
%! assert ([a, b, c], [3, 3, 3]);
%!test <*69134>
%! x = class_bug69134 ();
%! [a, b, c] = x > 1;
%! assert ([a, b, c], [3, 3, 3]);
%!test <*69134>
%! x = class_bug69134 ();
%! [a, b, c] = x >= 1;
%! assert ([a, b, c], [3, 3, 3]);
%!test <*69134>
%! x = class_bug69134 ();
%! [a, b, c] = x == 1;
%! assert ([a, b, c], [3, 3, 3]);
%!test <*69134>
%! x = class_bug69134 ();
%! [a, b, c] = x != 1;
%! assert ([a, b, c], [3, 3, 3]);
%!test <*69134>
%! x = class_bug69134 ();
%! [a, b, c] = x & 1;
%! assert ([a, b, c], [3, 3, 3]);
%!test <*69134>
%! x = class_bug69134 ();
%! [a, b, c] = x | 1;
%! assert ([a, b, c], [3, 3, 3]);
%!test <*69134>
%! x = class_bug69134 ();
%! [n, val] = x * 7;
%! assert ([n, val], [2, 7]);

## Unary operators
%!test <*69134>
%! x = class_bug69134 ();
%! [a, b, c] = !x;
%! assert ([a, b, c], [3, 3, 3]);
%!test <*69134>
%! x = class_bug69134 ();
%! [a, b, c] = +x;
%! assert ([a, b, c], [3, 3, 3]);
%!test <*69134>
%! x = class_bug69134 ();
%! [a, b, c] = -x;
%! assert ([a, b, c], [3, 3, 3]);
%!test <*69134>
%! x = class_bug69134 ();
%! [a, b, c] = x';
%! assert ([a, b, c], [3, 3, 3]);
%!test <*69134>
%! x = class_bug69134 ();
%! [wanted, n] = x.';
%! assert (wanted, true);
%! assert (n, 2);

## Colon operator
%!test <*69134>
%! x = class_bug69134 ();
%! [a, b, c] = x:3;
%! assert ([a, b, c], [3, 3, 3]);
%!test <*69134>
%! x = class_bug69134 ();
%! [a, b, c] = x:2:3;
%! assert ([a, b, c], [3, 3, 3]);

## Old-style class
%!test <*69134>
%! x = old_bug69134 ();
%! [a, b, c] = x \ 1;
%! assert ([a, b, c], [3, 3, 3]);
%!test <*69134>
%! x = old_bug69134 ();
%! [a, b, c] = -x;
%! assert ([a, b, c], [3, 3, 3]);
%!test <*69134>
%! x = old_bug69134 ();
%! [a, b, c] = x:3;
%! assert ([a, b, c], [3, 3, 3]);

## One output
%!test
%! x = class_bug69134 ();
%! a = x \ 1;
%! assert (a, 1);
%!test
%! x = class_bug69134 ();
%! assert (-x, 1);

## A statement asks for no output, and leaves ans alone if there is none.
%!test <*69134>
%! x = class_bug69134 ();
%! ans = 5;
%! x \ 1;
%! assert (ans, 5);
%!test <*69134>
%! x = class_bug69134 ();
%! ans = 5;
%! -x;
%! assert (ans, 5);
%!test <*69134>
%! x = class_bug69134 ();
%! ans = 5;
%! x';
%! assert (ans, 5);
%!test <*69134>
%! x = class_bug69134 ();
%! ans = 5;
%! x:3;
%! assert (ans, 5);
%!test <*69134>
%! x = class_bug69134 ();
%! ans = 5;
%! x' * x;
%! assert (ans, 0);
%!test <*69134>
%! x = class_bug69134 ();
%! ans = 5;
%! eval ("-x;");
%! assert (ans, 5);
%!test <*69134>
%! x = class_bug69134 ();
%! f = @() -x;
%! ans = 5;
%! f ();
%! assert (ans, 5);
%!test <*69134>
%! x = old_bug69134 ();
%! ans = 5;
%! x .* 2;
%! assert (ans, 5);

## Parentheses
%!test <*69134>
%! x = class_bug69134 ();
%! [a, b, c] = (x \ 1);
%! assert ([a, b, c], [3, 3, 3]);

## Comma-separated list
%!test <*69134>
%! x = class_bug69134 ();
%! c = cell (1, 3);
%! [c{:}] = x \ 1;
%! assert (c, {3, 3, 3});

## Anonymous functions
%!test <*69134>
%! x = class_bug69134 ();
%! f = @() x \ 1;
%! [a, b, c] = f ();
%! assert ([a, b, c], [3, 3, 3]);
%!test <*69134>
%! x = class_bug69134 ();
%! f = @() -x;
%! [a, b, c] = f ();
%! assert ([a, b, c], [3, 3, 3]);

## An operand is evaluated for one output.
%!test <*69134>
%! x = class_bug69134 ();
%! [n, val] = (x + 1) * x;
%! assert ([n, val], [2, 1]);
%!test <*69134>
%! x = class_bug69134 ();
%! [n, val] = x * -x;
%! assert ([n, val], [2, 1]);

## A transpose and a product, which are evaluated as one operation
%!test <*69134>
%! x = class_bug69134 ();
%! [n, val] = x' * x;
%! assert ([n, val], [2, 1]);

## The method knows which of its outputs are ignored.
%!test <*69134>
%! x = class_bug69134 ();
%! [~, wanted] = x ^ 2;
%! assert (wanted, false);

## The operator uses its operands, whichever of its own outputs are ignored.
%!test <*69134>
%! x = class_bug69134 ();
%! [~, val] = wanted_bug69134 () * x;
%! assert (val, true);
%!test <*69134>
%! x = class_bug69134 ();
%! [~, val] = wanted_bug69134 ()' * x;
%! assert (val, true);
%!test <*69134>
%! x = class_bug69134 ();
%! [~, val] = x.' * x;
%! assert (val, true);
%!test <*69134>
%! x = class_bug69134 ();
%! [~, val] = x * x.';
%! assert (val, true);
%!test <*69134> [~] = needed_bug69134 () + 1;
%!test <*69134> [~] = needed_bug69134 ()' * pi;
%!test <*69134> [~] = -needed_bug69134 ();
%!test <*69134> [~] = needed_bug69134 ()';
%!test <*69134> [~] = needed_bug69134 ():3;
%!test <*69134> [~] = 0:needed_bug69134 ():3;
%!test <*69134> [~] = 0:needed_bug69134 ();

## Concatenation has one output, as in Matlab.
%!test
%! x = class_bug69134 ();
%! a = [x, 1];
%! assert (a, 1);
%!error <element number 2 undefined in return list>
%! x = class_bug69134 ();
%! [a, b] = [x, 1];

## A method with fewer outputs
%!error <mrdivide: function called with too many outputs>
%! x = class_bug69134 ();
%! [a, b] = x / 2;

## Operands that are not objects
%!error <element number 2 undefined in return list> [a, b] = 1 + 2;
%!error <element number 2 undefined in return list> [a, b] = -pi;
%!error <element number 2 undefined in return list> [a, b] = pi:5;
