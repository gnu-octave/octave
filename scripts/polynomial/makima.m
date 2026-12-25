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

## -*- texinfo -*-
## @deftypefn  {} {@var{pp} =} makima (@var{x}, @var{y})
## @deftypefnx {} {@var{yi} =} makima (@var{x}, @var{y}, @var{xi})
## Return the modified Akima piecewise cubic Hermite interpolant of points
## @var{x} and @var{y}.
##
## If called with two arguments, return the piecewise polynomial @var{pp}
## that may be used with @code{ppval} to evaluate the polynomial at specific
## points.
##
## When called with a third input argument, @code{makima} evaluates the
## interpolant at the points @var{xi}.  The third calling form is equivalent to
## @code{ppval (makima (@var{x}, @var{y}), @var{xi})}, so points outside the
## range of @var{x} are extrapolated with the first and the last piece.
##
## The slope of the interpolant at each point is a weighted average of the
## slopes of the two neighboring segments, with the weights of the modified
## Akima formula.  The interpolant has a continuous first derivative.  It
## overshoots less than @code{spline} and flattens local extrema less than
## @code{pchip}.  With only two points, it is the line through them.
##
## The variable @var{x} must be a vector of @var{n} distinct values, in any
## order, with @var{n} at least 2.
##
## @var{y} can be either a vector or array.  If @var{y} is a vector then it must
## be the same length @var{n} as @var{x}.  If @var{y} is an array then the size
## of @var{y} must have the form
## @tex
## $$[s_1, s_2, \cdots, s_k, n]$$
## @end tex
## @ifnottex
## @code{[@var{s1}, @var{s2}, @dots{}, @var{sk}, @var{n}]}
## @end ifnottex
## and each of the
## @tex
## $$s_1 s_2 \cdots s_k$$
## @end tex
## @ifnottex
## @code{@var{s1} * @var{s2} * @dots{} * @var{sk}}
## @end ifnottex
## series along its last dimension is interpolated separately.  The real and
## imaginary parts of complex values are interpolated separately.
##
## @var{x} and @var{y} must be double or single.  The result is single if any
## input is single.
##
## A point where @var{x} or any series of @var{y} is NaN is left out of the fit,
## with a warning.
##
## @seealso{pchip, spline, interp1, ppval, mkpp}
## @end deftypefn

function yi = makima (x, y, xi)

  if (nargin < 2)
    print_usage ();
  endif

  if (! (isfloat (x) && isfloat (y)))
    error ("makima: X and Y must be of type double or single");
  endif

  x = x(:);
  n = numel (x);
  szy = size (y);
  if (isvector (y))
    if (numel (y) != n)
      error ("makima: the number of sample points X, %d, is incompatible with the number of values Y, %d", n, numel (y));
    endif
    d = 1;
    y = y(:).';  # force row vector
  else
    if (szy(end) != n)
      error ("makima: the number of sample points X, %d, is incompatible with the number of values Y, %d", n, szy(end));
    endif
    d = szy(1:end-1);
    y = reshape (y, [], n);
  endif

  ## Each column of Y is a point, each row a series.
  nan_pts = isnan (x).' | any (isnan (y), 1);
  if (any (nan_pts))
    warning ("makima: NaN entries in X and Y were ignored");
    x(nan_pts) = [];
    y(:, nan_pts) = [];
    n = numel (x);
  endif

  if (n < 2)
    error ("makima: X and Y must have at least two elements");
  endif

  if (isa (x, "single") || isa (y, "single"))
    x = single (x);
    y = single (y);
  endif

  if (! issorted (x))
    [x, idx] = sort (x);
    y = y(:, idx);
  endif

  h = diff (x).';
  if (any (h == 0))
    error ("makima: X must contain unique values");
  endif

  if (iscomplex (y))
    [c3, c2, c1] = makima_coefs (real (y), h);
    [c3i, c2i, c1i] = makima_coefs (imag (y), h);
    c3 = complex (c3, c3i);
    c2 = complex (c2, c2i);
    c1 = complex (c1, c1i);
  else
    [c3, c2, c1] = makima_coefs (y, h);
  endif
  c0 = y(:, 1:end-1);

  yi = mkpp (x, [c3(:), c2(:), c1(:), c0(:)], d);

  if (nargin == 3)
    yi = ppval (yi, xi);
  endif

endfunction

## Coefficients of the cubic pieces for real Y, one series per row, and the
## lengths H of the intervals.
function [c3, c2, c1] = makima_coefs (y, h)

  delta = diff (y, 1, 2) ./ h;

  if (columns (delta) == 1)
    c3 = zeros (size (delta), class (delta));
    c2 = c3;
    c1 = delta;
    return;
  endif

  ## Extend the slopes by two segments at each end, as in Akima's method.
  m0 = 2 * delta(:, 1) - delta(:, 2);
  mn = 2 * delta(:, end) - delta(:, end-1);
  m = [2*m0 - delta(:, 1), m0, delta, mn, 2*mn - delta(:, end)];

  ## Weight of each pair of adjacent slopes.
  w = abs (diff (m, 1, 2)) + abs (m(:, 1:end-1) + m(:, 2:end)) / 2;
  w1 = w(:, 3:end);
  w2 = w(:, 1:end-2);
  m_left = m(:, 2:end-2);
  m_right = m(:, 3:end-1);

  ## Weighted average of the slopes on either side of each point, scaled by
  ## a power of 2 so that the weights neither overflow nor underflow.
  [f, e] = log2 (w1 + w2);
  s = (pow2 (w1, -e) .* m_left + pow2 (w2, -e) .* m_right) ./ f;
  no_weight = (f == 0);
  s(no_weight) = (m_left(no_weight) + m_right(no_weight)) / 2;

  s0 = s(:, 1:end-1);
  s1 = s(:, 2:end);
  c3 = (s0 + s1 - 2*delta) ./ h.^2;
  c2 = (3*delta - 2*s0 - s1) ./ h;
  c1 = s0;

endfunction


%!demo
%! x = 0:8;
%! y = [1, 1, 1, 1, 0.5, 0, 0, 0, 0];
%! xi = 0:0.01:8;
%! yspline = spline (x, y, xi);
%! ypchip = pchip (x, y, xi);
%! ymakima = makima (x, y, xi);
%! plot (xi,yspline, xi,ypchip, xi,ymakima, x,y,"+");
%! legend ("spline", "pchip", "makima", "data");
%! title ("spline, pchip, and makima fit to a step");

## Values from Matlab R2024a.
%!assert (makima ([1 2 3 4], [2 4 6 8], [1.5 2.5 3.5]), [3 5 7], 1e-14)
%!assert (makima ([0 1 2 3 4], [0 1 0 1 0], [0.5 1.5 2.5 3.5]),
%!        [0.72916666666666663, 0.45833333333333337, ...
%!         0.45833333333333337, 0.72916666666666663], 1e-14)
%!assert (makima (linspace (-1, 1, 7), 1 ./ (1 + 25 * linspace (-1, 1, 7).^2),
%!                [-0.5 0.1 0.5]),
%!        [0.14869038598272916, 0.85773454951600892, 0.14869038598272918],
%!        1e-14)
%!assert (makima ([1 2 3 4 5 6], [0 0 1 1 0 0], [2.5 3.5 4.5]),
%!        [0.5 1.125 0.5], 1e-14)
%!assert (makima ([1 2 3 4 5], [1 1 1 1 1], 3.5), 1)
%!assert (makima ([1 2 3], [5 10 15], [0 4]), [0 20], 1e-14)
%!assert (makima ([1 5], [10 30], [0 3 6]), [5 20 35], 1e-14)
%!assert (makima ([3 1 2 4], [9 1 4 16], [1.5 2.5]),
%!        [2.229166666666667, 6.2395833333333339], 1e-14)
%!assert (makima ([1 3 5], [1 3 2; 2 4 6], 2), [2.3040865384615383; 3], 1e-14)
%!assert (makima ([1 2 4], [1+2i 2+3i 4+8i], 3), 3 + 5.0976720647773277i, 1e-14)
%!assert (makima ([1 2 3], [1+2i 3 2; 2 4 6+1i], [1.5 2.5]),
%!        [2.3040865384615383+0.76875000000000004i, 2.78125-0.1875i; ...
%!         3-0.09375i, 5+0.38437500000000002i], 1e-14)
%!assert (makima (1:4, reshape (1:24, [2 3 4]), [1.5 2.5 3.5]),
%!        reshape (4:21, [2 3 3]), 1e-13)
%!assert (size (makima (1:4, reshape (1:24, [2 3 4]), [1.5 2.5; 3.5 1.5])),
%!        [2 3 2 2])
%!assert (makima ([1 2 3 4 5], [10 20 15 5 25], [1.5 2.5; 3.5 4.5]),
%!        [16.858974358974358, 18.229166666666668; ...
%!         9.8118279569892479, 10.845223325062035], 1e-13)
%!assert (size (makima ([1 2 3 4 5], [10 20 15 5 25], 2.5 * ones (2, 2, 2))),
%!        [2 2 2])
%!assert (size (makima ([1 2 3], [4 5 6], [])), [0 0])
%!assert (size (makima ([1 2 3], [4 5 6], zeros (1, 0))), [1 0])
%!assert (size (makima ([1 2 3], [4 5 6]', [1.5 2.5])), [1 2])
%!assert (size (makima ([1 2 3]', [4 5 6], [1.5; 2.5])), [2 1])
%!assert (makima (1:5, [0 1 4 9 16] * 1e160, 2.5) / 1e160,
%!        2.2291666666666665, 1e-14)
%!assert (makima (1:5, [0 1 4 9 16] * 1e-20, 2.5) / 1e-20,
%!        2.2291666666666665, 1e-14)

## Class of the result.
%!assert (makima (single ([1 2 3]), single ([10 20 30]), single (1.5)),
%!        single (15))
%!assert (class (makima ([1 2 3], single ([10 20 30]), 1.5)), "single")
%!assert (class (makima (single ([1 2 3]), [10 20 30], 1.5)), "single")
%!assert (class (makima ([1 2 3 4], [1 4 9 16], single (2.5))), "single")
## A single XI does not make X single, so close break points stay unique.
%!assert (class (makima (1e5 + [0 1e-3 2e-3 3e-3], [1 2 4 8], single (1e5))),
%!        "single")

## Piecewise polynomial.
%!test
%! pp = makima ([1 2 3 4], [2 4 6 8]);
%! assert (pp.breaks, [1 2 3 4]);
%! assert (pp.pieces, 3);
%! assert (pp.order, 4);
%! assert (pp.dim, 1);
%! assert (pp.coefs, [0 0 2 2; 0 0 2 4; 0 0 2 6], 1e-14);
%!test
%! pp = makima ([1 3 5], [1 3 2; 2 4 6]);
%! assert (pp.dim, 2);
%! assert (size (pp.coefs), [4 4]);
%! assert (ppval (pp, 2), [2.3040865384615383; 3], 1e-14);
%!test
%! pp = makima (1:4, reshape (1:24, [2 3 4]));
%! assert (pp.dim, [2 3]);
%! assert (ppval (pp, 2.5), [10 12 14; 11 13 15], 1e-13);
%!test
%! pp = makima ([1 5], [10 30]);
%! assert (pp.pieces, 1);
%! assert (pp.order, 4);
%! assert (pp.coefs, [0 0 5 10], 1e-14);
%!assert (ppval (makima ([1 2 3], [1 4 9] + 1i * [2 8 18]), 1.5),
%!        2.229166666666667 + 4.4583333333333339i, 1e-14)

## Points with NaN.
%!warning <makima: NaN entries in X and Y were ignored>
%! yi = makima ([1 2 3 4 5], [1 NaN 3 4 5], [1.5 2.5 3.5 4.5]);
%! assert (yi, [1.5 2.5 3.5 4.5], 1e-14);
%!warning <makima: NaN entries in X and Y were ignored>
%! assert (makima ([1 2 NaN 4 5], [1 2 3 4 5], 1.5), 1.5, 1e-14);
%!warning <makima: NaN entries in X and Y were ignored>
%! yi = makima (1:5, [0 0 10 0 0; 1 NaN 3 4 5], [2.5 3.5]);
%! assert (yi, [10.639935661764707, 4.9886877828054299; 2.5, 3.5], 1e-13);

## Points with Inf.
%!assert (makima ([1 2 Inf], [1 2 3], 2), 2)
%!assert (makima ([1 2 3], [1 2 Inf], 1.5), NaN)

## Test input validation
%!error <Invalid call> makima ()
%!error <Invalid call> makima (1)
%!error <makima: X and Y must be of type double or single>
%! makima (int8 ([1 2 3]), [1 2 3], 2);
%!error <makima: X and Y must be of type double or single>
%! makima ([1 2 3], {1 2 3}, 2);
%!error <makima: the number of sample points X, 4, is incompatible with the number of values Y, 5>
%! makima ([1 2 3 4], [1 2 3 4 5], 2);
%!error <makima: the number of sample points X, 3, is incompatible with the number of values Y, 4>
%! makima ([1 2 3], ones (2, 4), 2);
%!warning <NaN entries in X and Y were ignored>
%! makima ([1 NaN 2], [3 NaN 4], 1.5);
%!error <makima: X and Y must have at least two elements> makima (1, 2, 1.5)
%!error <makima: X must contain unique values> makima ([1 1 2], [3 4 5], 1.5)
