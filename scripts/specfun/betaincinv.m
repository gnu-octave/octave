########################################################################
##
## Copyright (C) 2017-2026 The Octave Project Developers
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
## @deftypefn  {} {@var{x} =} betaincinv (@var{y}, @var{a}, @var{b})
## @deftypefnx {} {@var{x} =} betaincinv (@var{y}, @var{a}, @var{b}, "lower")
## @deftypefnx {} {@var{x} =} betaincinv (@var{y}, @var{a}, @var{b}, "upper")
## Compute the inverse of the normalized incomplete beta function.
##
## The normalized incomplete beta function is defined as
## @tex
## $$
##  I_x (a, b) = {1 \over {B(a,b)}} \displaystyle{\int_0^x t^{a-1} (1-t)^{b-1} dt}
## $$
## @end tex
## @ifnottex
##
## @example
## @group
##                           x
##                          /
##                  1       |
## I_x (a, b) = ----------  | t^(a-1) (1-t)^(b-1) dt
##              beta (a,b)  |
##                          /
##                         0
## @end group
## @end example
##
## @end ifnottex
##
## If two inputs are scalar, then @code{betaincinv (@var{y}, @var{a}, @var{b})}
## is returned for each of the other inputs.
##
## If two or more inputs are not scalar, the sizes of them must agree, and
## @code{betaincinv} is applied element-by-element.
##
## The variable @var{y} must be in the interval [0,1], while @var{a} and
## @var{b} must be real and strictly positive.
##
## By default, @var{tail} is @qcode{"lower"} and the inverse of the incomplete
## beta function integrated from 0 to @var{x} is computed.  If @var{tail} is
## @qcode{"upper"} then the complementary function integrated from @var{x} to 1
## is inverted.
##
## The inverse is computed using the smaller tail probability.  The general
## iteration uses Newton steps in the logarithm of the distance to the nearer
## endpoint, with a bisection fallback.  The attainable accuracy depends on
## the forward tail evaluation and the spacing of floating-point values.  For
## subnormal probabilities, several quantiles may give the same rounded tail.
## @seealso{betainc, beta, betaln}
## @end deftypefn

function x = betaincinv (y, a, b, tail = "lower")

  if (nargin < 3)
    print_usage ();
  endif

  [err, y, a, b] = common_size (y, a, b);
  if (err > 0)
    error ("betaincinv: Y, A, and B must be of common size or scalars");
  endif

  if (! (isfloat (y) && isfloat (a) && isfloat (b)
         && isreal (y) && isreal (a) && isreal (b)))
    error ("betaincinv: Y, A, and B must be real, floating point values");
  endif

  ## Remember original shape of data, but convert to column vector for calcs.
  orig_sz = size (y);
  y = y(:);
  a = a(:);
  b = b(:);

  if (any ((y < 0) | (y > 1)))
    error ("betaincinv: Y must be in the range [0, 1]");
  endif

  if (any (a <= 0))
    error ("betaincinv: A must be strictly positive");
  endif

  if (any (b <= 0))
    error ("betaincinv: B must be strictly positive");
  endif

  if (strcmpi (tail, "lower"))
    upper_tail = false;
  elseif (strcmpi (tail, "upper"))
    upper_tail = true;
  else
    error ("betaincinv: invalid value for TAIL");
  endif

  ## Keep the input probabilities and do the iteration in double precision.
  ## Round only the final quantile when a single precision result is wanted.
  single_result = isa (y, "single") || isa (a, "single") || isa (b, "single");
  y = double (y);
  a = double (a);
  b = double (b);
  up = xor (upper_tail, y > 0.5);
  t = min (y, 1 - y);

  x = NaN (size (y));
  k = (y == 0 | y == 1);
  x(k) = up(k);
  valid = (t > 0 & isfinite (a) & isfinite (b));

  ## Exact median and the elementary inverses I_x(1,b) = 1-(1-x)^b and
  ## I_x(a,1) = x^a.  Use the supplied tail even when 1-t rounds to 1.
  symmetric_median = (t == 0.5 & a == b);
  x(valid & symmetric_median) = 0.5;
  uniform = valid & a == 1 & b == 1;
  x(uniform) = y(uniform);
  if (upper_tail)
    x(uniform) = 1 - y(uniform);
  endif
  k = valid & a == 1 & b != 1;
  l = k & ! up;
  u = k & up;
  x(l) = -expm1 (log1p (-t(l)) ./ b(l));
  x(u) = -expm1 (log (t(u)) ./ b(u));
  k = valid & b == 1 & a != 1;
  l = k & ! up;
  u = k & up;
  x(l) = t(l) .^ (1 ./ a(l));
  x(u) = exp (log1p (-t(u)) ./ a(u));

  ## For binary64 probabilities the normal deviate is smaller than 39 in
  ## magnitude.  With both shapes >= 1e20 even the leading skew correction,
  ## relative to the smaller mean, is below (39^2 + 1) / (3 * 1e20).
  k = valid & ! symmetric_median & min (a, b) >= 1e20;
  if (any (k))
    x(k) = normal_guess (t(k), a(k), b(k), up(k));
  endif

  k = find (valid & ! symmetric_median & a != 1 & b != 1 & min (a, b) < 1e20);
  if (! isempty (k))
    x(k) = newton_bisect (t(k), a(k), b(k), up(k));
  endif

  if (single_result)
    x = single (x);
  endif
  x = reshape (x, orig_sz);

endfunction


function x = newton_bisect (t, a, b, up)

  ## For very small b the lower tail is proportional to b, and likewise the
  ## upper tail to a.  Scale a subnormal target and that shape together by an
  ## exact power of two.  The relative change in the normalized integral stays
  ## below roundoff because the scaled shape is tiny even relative to the
  ## other shape and the logarithmic factors at the endpoints.
  scale = 2^64;
  tiny = (t < realmin);
  l = tiny & ! up & scale * b < eps^2 * min (a, 1);
  u = tiny & up & scale * a < eps^2 * min (b, 1);
  b(l) *= scale;
  a(u) *= scale;
  t(l | u) *= scale;

  ## By symmetry we can solve for the distance to the nearer endpoint in
  ## [0, 0.5].  In particular, a distance smaller than eps/2 is representable
  ## until the final subtraction from 1.
  xmin = eps (0);
  lb = betaln (a, b);
  lt = log (t);
  gh = -log (2) - lt;
  gh(up) *= -1;
  k = (a != b);
  if (any (k))
    gh(k) = tail_residual (0.5 * ones (nnz (k), 1), a(k), b(k), up(k),
                           t(k), lt(k), lb(k));
  endif
  reflect = (gh < 0);
  [a(reflect), b(reflect)] = deal (b(reflect), a(reflect));
  up(reflect) = ! up(reflect);
  gh = abs (gh);

  ## Starting points from the power laws at the endpoints.
  x = zeros (size (t));
  l = ! up;
  x(l) = exp ((lt(l) + log (a(l)) + lb(l)) ./ a(l));
  x(up) = -expm1 ((lt(up) + log (b(up)) + lb(up)) ./ b(up));
  k = up & a < 1 & b >= 1;
  x(k) = max (x(k), exp ((log1p (-t(k)) + log (a(k)) + lb(k)) ./ a(k)));

  k = find (a > 1 & b > 1);
  if (! isempty (k))
    guess = normal_guess (t(k), a(k), b(k), up(k));
    use = (guess > 0 & guess <= 0.5);
    x(k(use)) = guess(use);
  endif
  x = min (max (x, xmin), 0.5);

  xl = zeros (size (t));
  xh = 0.5 * ones (size (t));
  gl = -Inf (size (t));
  gl(up) = lt(up);
  active = find (gh != 0);
  x(gh == 0) = 0.5;
  for it = 1:100
    if (isempty (active))
      break;
    endif
    xx = x(active);
    aa = a(active);
    bb = b(active);
    uu = up(active);
    tt = t(active);

    [g, logp] = tail_residual (xx, aa, bb, uu, tt, lt(active), lb(active));

    below = (g < 0);
    above = (g > 0);
    xl(active(below)) = xx(below);
    gl(active(below)) = g(below);
    xh(active(above)) = xx(above);
    gh(active(above)) = g(above);
    lo = xl(active);
    hi = xh(active);
    done = (g == 0);
    adjacent = (hi - lo <= eps (lo)) & ! done;
    x(active(adjacent)) = hi(adjacent);
    k = adjacent & -gl(active) < gh(active);
    x(active(k)) = lo(k);

    ## At the bottom of the subnormal range the midpoint may be half an
    ## ulp from either bound.  Use I_mid/I_hi ~ (mid/hi)^a where b*hi is
    ## negligible.  This also compares with half the smallest subnormal.
    k = adjacent & hi < realmin & bb .* hi <= 4*eps;
    if (any (k))
      change = aa(k) .* log1p (-0.5 * ((hi(k) - lo(k)) ./ hi(k)));
      g_hi = gh(active(k));
      g_mid = g_hi + change;
      u = uu(k);
      ## S_mid = S_hi + (1-S_hi) * (1 - (mid/hi)^a) in the upper tail.
      target = tt(k & uu);
      prob = target .* exp (-g_hi(u));
      g_mid(u) = target .* -expm1 (-g_hi(u)) + (1 - prob) .* expm1 (change(u));
      left = (g_mid > 0 | (g_mid == 0 & rem (lo(k) / xmin, 2) == 0));
      x(active(k)) = hi(k) - left .* (hi(k) - lo(k));
    endif
    x(active(isnan (g))) = NaN;
    done |= (adjacent | isnan (g));

    ## Bisect geometrically across widely separated exponents, then
    ## arithmetically down to adjacent floating-point values.
    xn = lo + (hi - lo) / 2;
    pos = max (lo, xmin);
    k = (hi > 4 * pos);
    xn(k) = sqrt (pos(k)) .* sqrt (hi(k));

    ## d log(p) / d log(x) = +/- x * density / p.  Try Newton for the first
    ## few steps, always requiring a point strictly inside the updated bracket.
    ## Geometric bisection needs at most 10 halvings of the exponent range, then
    ## arithmetic bisection needs at most 55 more.
    if (it <= 8)
      log_slope = aa .* log (xx) + (bb - 1) .* log1p (-xx) - lb(active) - logp;
      step = -g .* exp (-log_slope);
      candidate = xx .* exp (step);
      k = (candidate == xx);
      candidate(k) -= sign (g(k)) .* eps (xx(k));
      k = (lo < candidate & candidate < hi);
      xn(k) = candidate(k);
    endif
    active = active(! done);
    x(active) = xn(! done);
  endfor
  if (! isempty (active))
    warning ("Octave:betaincinv:no-convergence",
             "betaincinv: no convergence for %d element(s)", numel (active));
  endif
  x(reflect) = 1 - x(reflect);

endfunction


function x = normal_guess (t, a, b, up)

  ## First two terms of the Cornish-Fisher quantile expansion.  Use the
  ## smaller shape to compute the mean and variance without overflow.
  small = min (a, b);
  r = small ./ max (a, b);
  mu = r ./ (1 + r);
  q = 1 ./ (1 + r);
  sigma = mu .* sqrt (q ./ (small + mu));
  z = sqrt (2) * erfcinv (2 * max (t, realmin));
  ## Refine small normal tails in log space, including subnormal t.
  k = (t < sqrt (eps));
  if (any (k))
    lt = log (t(k));
    for j = 1:3
      v = erfcx (z(k) / sqrt (2));
      z(k) += (log (v/2) - z(k).^2/2 - lt) .* (sqrt (pi/2) * v);
    endfor
  endif
  flip = (a > b);
  z(! xor (up, flip)) *= -1;
  skew = ((q - mu) / 3) .* (mu ./ (small + 2*mu));
  x = mu + (sigma .* z + skew .* (z.^2 - 1));
  x(flip) = 1 - x(flip);

endfunction


function [g, lp] = tail_residual (x, a, b, up, t, lt, lb)

  p = zeros (size (x));
  if (any (! up))
    p(! up) = betainc (x(! up), a(! up), b(! up));
  endif
  if (any (up))
    p(up) = betainc (x(up), a(up), b(up), "upper");
  endif
  lp = log (p);
  g = lp - lt;
  near = (abs (p - t) <= t / 2);
  g(near) = log1p ((p(near) - t(near)) ./ t(near));
  k = (p < realmin & t < realmin);
  if (any (k))
    lp(k) = log_small_tail (x(k), a(k), b(k), up(k), lb(k), p(k));
    g(k) = lp(k) - lt(k);
  endif
  g(up) *= -1;  # signed residual increases with x

endfunction


function lp = log_small_tail (x, a, b, up, lb, p)

  ## The three-argument continued fraction is B(a,b)*I_x/(x^a*(1-x)^b).
  ## Taking its logarithm before exponentiating retains information lost
  ## when an entire interval of x values rounds to the same subnormal tail.
  ## Only use the direct, convergent side of the fraction.
  lnx = log (x);
  lny = log1p (-x);
  z = x;
  z(up) = 1 - x(up);
  [a(up), b(up)] = deal (b(up), a(up));
  [lnx(up), lny(up)] = deal (lny(up), lnx(up));
  lp = log (p);
  k = (z < 1 & (b .* z <= a .* (1 - z) + 1 - 2*z));
  if (any (k))
    j = find (k);
    f = __betainc__ (z(j), a(j), b(j));
    ax = a(j) .* lnx(j);
    by = b(j) .* lny(j);
    v = ax + by - lb(j) + log (f);
    ## When normalization involves very large terms, the forward tail can
    ## carry more information than this difference of logarithms.
    err = eps * (abs (ax) + abs (by) + abs (lb(j)));
    use = (f > 0 & isfinite (v) & err < eps (0) ./ p(j)
           & abs (exp (v) - p(j)) <= eps (0));
    lp(j(use)) = v(use);
  endif

endfunction


%!test
%! x = linspace (0.1, 0.9, 11);
%! a = [2, 3, 4];
%! [x,a,b] = ndgrid (x,a,a);
%! xx = betaincinv (betainc (x, a, b), a, b);
%! assert (xx, x, 3e-15);

%!test
%! x = linspace (0.1, 0.9, 11);
%! a = [2, 3, 4];
%! [x,a,b] = ndgrid (x,a,a);
%! xx = betaincinv (betainc (x, a, b, "upper"), a, b, "upper");
%! assert (xx, x, 3e-15);

%!test
%! x = linspace (0.1, 0.9, 11);
%! a = [0.1:0.1:1];
%! [x,a,b] = ndgrid (x,a,a);
%! xx = betaincinv (betainc (x, a, b), a, b);
%! assert (xx, x, 5e-15);

%!test
%! x = linspace (0.1, 0.9, 11);
%! a = [0.1:0.1:1];
%! [x,a,b] = ndgrid (x,a,a);
%! xx = betaincinv (betainc (x, a, b, "upper"), a, b, "upper");
%! assert (xx, x, 24*eps);

## Test the conservation of the input class
%!assert (class (betaincinv (0.5, 1, 1)), "double")
%!assert (class (betaincinv (single (0.5), 1, 1)), "single")
%!assert (class (betaincinv (0.5, single (1), 1)), "single")
%!assert (class (betaincinv (0.5, 1, single (1))), "single")

## Extreme values for y, a, b that really test the algorithm
%!assert (betaincinv ([0, 1], 1, 3), [0, 1])
%!assert <*60528> (betaincinv (1e-6, 1, 3), 3.3333344444450617e-7, 2*eps)
%!assert <*60528> (betaincinv (1-1e-6, 3, 1), 0.9999996666665555, 2*eps)
%!assert (betainc (betaincinv (0.9, 1e-3, 1), 1e-3, 1), 0.9, 2*eps)
%!assert (betainc (betaincinv (.01, 1, 1e-3), 1, 1e-3), .01, 6*eps)
%!assert (betainc (betaincinv (0.5, 100, 1), 100, 1), 0.5, 8*eps)
%!assert (betainc (betaincinv (0.5, 1, 100), 1, 100), 0.5, 22*eps)
%!assert (betaincinv ([0, 1], 1, 3, "upper"), [1, 0])
%!assert <*60528> (betaincinv (1e-6, 1, 3, "upper"), 0.99, 2*eps)
## The root for the rounded value of 1-1e-6 is (1-Y)^(1/3).
%!assert <*60528> (betaincinv (1-1e-6, 3, 1,"upper"),
%!                 0.0100000000000958522, 2*eps)
%!assert (betainc (betaincinv (0.1, 1e-3, 1, "upper"), 1e-3, 1, "upper"),
%!        0.1, 2*eps)
%!assert (betainc (betaincinv (.99, 1, 1e-3, "upper"), 1, 1e-3, "upper"),
%!        .99, 6*eps)
%!assert (betainc (betaincinv (0.5, 100, 1, "upper"), 100, 1, "upper"),
%!        0.5, 8*eps)
%!assert (betainc (betaincinv (0.5, 1, 100, "upper"), 1, 100, "upper"),
%!        0.5, 22*eps)

## Small Y in either tail (bug #68964)
%!test <*68964>
%! ## Exact root 0.00700201285664514640...
%! x = betaincinv (1e-12, 5, 0.2);
%! assert (x, 0.00700201285664514640, -4*eps);
%! x = betaincinv (1e-12, 0.2, 5, "upper");
%! assert (1 - x, 0.00700201285664514640, eps);
%!test <*68964>
%! y = [1e-300, 1e-200, 1e-100, 1e-50, 1e-20, 1e-10];
%! [y, a, b] = ndgrid (y, [2, 5, 50], [0.1, 0.5, 2, 5, 50]);
%! x = betaincinv (y, a, b);
%! assert (betainc (x, a, b), y, -1e-12);
%! assert (betaincinv (y, b, a, "upper"), 1 - x, eps);
%!test <*68964>
%! y = [1e-20, 1e-10, 1e-5];
%! [y, a, b] = ndgrid (y, [0.1, 0.5], [0.1, 0.5, 2, 5, 50]);
%! x = betaincinv (y, a, b);
%! assert (betainc (x, a, b), y, -1e-13);
%! assert (betaincinv (y, b, a, "upper"), 1 - x, eps);
%!test <*68964>
%! ## Y close to 1, where 1-Y is exact
%! y = 1 - [1e-15, 1e-10, 1e-5];
%! [y, a, b] = ndgrid (y, [0.1, 2, 50], [0.1, 2, 50]);
%! x = betaincinv (y, a, b, "upper");
%! assert (betainc (x, a, b), 1 - y, -1e-13);
%! assert (betaincinv (y, b, a), 1 - x, eps);
## Results close to 0, close to 1, and outside the range of floating point
%!assert <*68964> (betaincinv (1e-300, 1, 1), 1e-300, eps (1e-300))
%!assert <*68964> (betaincinv (0.5, 1e-3, 1), 0.5^1000, -1e-12)
%!assert <*68964> (betaincinv (0.5, 1e-3, 1, "upper"), 0.5^1000, -1e-12)
%!assert <*68964> (betaincinv (1e-300, 1e-3, 1), 0)
%!assert <*68964> (betaincinv (1e-300, 1, 1e-3, "upper"), 1)
%!assert <*68964> (betaincinv (0.5, 1, 1e-3), 1)
%!assert <*68964> (betaincinv (0.1, 1, 1e-2), 1 - 0.9^100, eps)
## Single precision output in either tail.
%!test <*68964>
%! y = [1e-30, 1e-10, 0.1, 0.5, 0.9];
%! x = betaincinv (single (y), 2, 3);
%! assert (class (x), "single");
%! assert (x, single (betaincinv (y, 2, 3)), -1e-5);
%! x = betaincinv (single (y), 2, 3, "upper");
%! assert (x, single (betaincinv (y, 2, 3, "upper")), -1e-5);
## NaN handling
%!assert (betaincinv ([NaN, 0.5, 0.5], [1, NaN, 1], [1, 1, NaN]),
%!        [NaN, NaN, NaN])

## Uniform quantiles at the last representable values and on either side
## of the rounding midpoint between 1-eps/2 and 1.
%!test
%! h = eps (0);
%! y = [h, 1 - eps/2];
%! assert (betaincinv (y, 1, 1), y);
%! y = [eps/2, 3*eps/8, eps/4];
%! assert (betaincinv (y, 1, 1, "upper"), 1 - y);

## I_x(1/2,2) = sqrt(x)*(3-x)/2.  Its inverse here rounds to the
## nearest multiple of the smallest subnormal, and by symmetry near 1.
%!test
%! h = eps (0);
%! y = 1.5 * sqrt (h) * [0.6, 0.8, 1, 1.2, 1.3, 1.6];
%! assert (betaincinv (y, 0.5, 2), h * [0, 1, 1, 1, 2, 3]);
%! y = 1.5 * sqrt (eps/4) * [0.9, 1.1];
%! assert (betaincinv (y, 2, 0.5, "upper"), [1, 1-eps/2]);

## An exactly known median even when the forward tail rounds to 1/2
## over most of the interval.
%!test
%! a = [1e-20, 0.01, 1, 2, 1e308];
%! assert (betaincinv (0.5, a, a), 0.5 * ones (size (a)));
%! assert (betaincinv (0.5, a, a, "upper"), 0.5 * ones (size (a)));

## Concentrated distributions.  Check x directly, since the forward
## probabilities at neighboring representable x can differ appreciably.
%!test
%! x = betaincinv (1e-4, 1e20, 1e20, "upper");
%! assert (x, 0.50000000013148708881, eps (x));
%! x = betaincinv (eps (0), 2e20, 8e20);
%! assert (x, 0.19999999951342153058, eps (x));
%! x = betaincinv (single (1e-10), 1e8, 1e8);
%! assert (x, single (0.4997750926466915));

## High-precision reference inverses at binary64 subnormal probabilities.
%!test
%! y = eps (0) * [1, 2, 5, 100];
%! ref = [0.00015151088513525811542, 0.00015256488432341616834, ...
%!        0.00015396945842351639182, 0.00015865248392671829388];
%! assert (betaincinv (y, 100, 100), ref, -16*eps);
%! assert (betaincinv (y, 100, 100, "upper"), 1-ref, eps/2);

## For a tending to zero, the upper tail of Beta(a,2) divided by a
## tends to x-1-log(x).  At the smallest a the correction is subnormal.
%!test
%! h = eps (0);
%! assert (betaincinv (h, h, 2, "upper"), 0.15859433956303936215, -16*eps);
%! assert (betaincinv (h, 1, h), -expm1 (-1), eps);

## A double probability may underflow in single precision before its
## quantile does.
%!assert (betaincinv (1e-60, single (2), 1), single (1e-30))

## Test input validation
%!error <Invalid call> betaincinv ()
%!error <Invalid call> betaincinv (1)
%!error <Invalid call> betaincinv (1,2)
%!error <must be of common size or scalars>
%! betaincinv (ones (2,2), ones (1,2), 1);
%!error <must be .* floating point> betaincinv ('a', 1, 2)
%!error <must be .* floating point> betaincinv (0, int8 (1), 1)
%!error <must be .* floating point> betaincinv (0, 1, true)
%!error <must be real> betaincinv (0.5i, 1, 2)
%!error <must be real> betaincinv (0, 1i, 1)
%!error <must be real> betaincinv (0, 1, 1i)
%!error <Y must be in the range \[0, 1\]> betaincinv (-0.1,1,1)
%!error <Y must be in the range \[0, 1\]> betaincinv (1.1,1,1)
%!error <Y must be in the range \[0, 1\]>
%! y = ones (1, 1, 2);
%! y(1,1,2) = -1;
%! betaincinv (y,1,1);
%!error <A must be strictly positive> betaincinv (0.5,0,1)
%!error <A must be strictly positive>
%! a = ones (1, 1, 2);
%! a(1,1,2) = 0;
%! betaincinv (1,a,1);
%!error <B must be strictly positive> betaincinv (0.5,1,0)
%!error <B must be strictly positive>
%! b = ones (1, 1, 2);
%! b(1,1,2) = 0;
%! betaincinv (1,1,b);
%!error <invalid value for TAIL> betaincinv (1,2,3, "foobar")
