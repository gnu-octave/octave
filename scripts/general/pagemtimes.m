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
## @deftypefn  {} {@var{C} =} pagemtimes (@var{A}, @var{B})
## @deftypefnx {} {@var{C} =} pagemtimes (@var{A}, @var{transpA}, @var{B}, @var{transpB})
## Return the page-wise matrix product of the N-dimensional arrays @var{A} and
## @var{B}.
##
## The pages of an array are the matrices in its first two dimensions.  The
## result holds the matrix products of corresponding pages, so that
## @code{@var{C}(:,:,k) = @var{A}(:,:,k) * @var{B}(:,:,k)} for each page
## @code{k}.
##
## For example, multiply each of the three pages of @var{A} by the matrix
## @var{B}:
##
## @example
## @group
## A = reshape (1:12, 2, 2, 3);
## B = [0, 1; 2, 3];
## pagemtimes (A, B)
##   @xresult{} ans(:,:,1) =
##
##         6   10
##         8   14
##
##      ans(:,:,2) =
##
##        14   26
##        16   30
##
##      ans(:,:,3) =
##
##        22   42
##        24   46
## @end group
## @end example
##
## The first two dimensions must allow a matrix product, or the pages of one
## array must be scalars.  Each further dimension must have the same size in
## both arrays or be 1 in one of them, which is then expanded:
##
## @example
## @group
## A = rand (9, 8, 1, 3);
## B = rand (8, 7, 4, 1);
## size (pagemtimes (A, B))
##   @xresult{} 9   7   4   3
## @end group
## @end example
##
## With four arguments, the pages of @var{A} and @var{B} are transposed before
## they are multiplied.  The options @var{transpA} and @var{transpB} must be
## one of @qcode{"none"}, @qcode{"transpose"}, or @qcode{"ctranspose"}:
##
## @example
## @group
## pagemtimes (A, "ctranspose", B, "none")   # page-wise A' * B
## pagemtimes (A, "none", B, "transpose")    # page-wise A * B.'
## @end group
## @end example
##
## The pages are multiplied with the operator @code{*}, so objects can be used
## if their class supports it as well as the functions @code{size},
## @code{reshape}, @code{permute}, and @code{repmat}.
##
## @seealso{mtimes, pagetranspose, pagectranspose}
## @end deftypefn

function C = pagemtimes (A, varargin)

  if (nargin == 2)
    B = varargin{1};
  elseif (nargin == 4)
    A = transpose_pages (A, varargin{1});
    B = transpose_pages (varargin{2}, varargin{3});
  else
    print_usage ();
  endif

  if (isscalar (A) || isscalar (B) || (ismatrix (A) && ismatrix (B)))
    ## No need for pagemtimes, use regular operator.
    C = A * B;
    return;
  endif

  ## Sizes of the pages, and the numbers of pages along each further dimension
  [m, k, szA] = page_size (A, max (ndims (A), ndims (B)));
  [l, n, szB] = page_size (B, max (ndims (A), ndims (B)));

  if (any (szA != szB & szA != 1 & szB != 1))
    error ("Octave:nonconformant-args",
           "pagemtimes: dimensions of A and B after the second must be equal or 1");
  endif

  sz = szA;
  sz(szA == 1) = szB(szA == 1);
  npages = prod (sz);

  scalar_pages = ((m == 1 && k == 1) || (l == 1 && n == 1));

  if (npages == 0)
    if (scalar_pages)
      ## The other array determines the size.
      C = repmat (A(:)(1:0).' * B(:)(1:0), [m*l, k*n, sz]);
    else
      ## The * operator checks the sizes and determines the class.
      C = reshape (reshape (A, [], k) * reshape (B, l, []), [m, n, sz]);
    endif
    return;
  endif

  if (k == l && ! scalar_pages)
    ## One matrix by many pages, or the reverse, is a single matrix product.
    if (all (szA == 1))
      C = reshape (A * reshape (B, [l, n*npages]), [m, n, sz]);
      return;
    elseif (all (szB == 1))
      nd = numel (sz) + 2;
      C = reshape (permute (A, [1, 3:nd, 2]), [m*npages, k]) * B;
      C = permute (reshape (C, [m, sz, n]), [1, nd, 2:nd-1]);
      return;
    endif
  endif

  ## For each page of the result, the linear index of the page of A and of B.
  ## Adding the zeros broadcasts the indices to the size of the result, which
  ## repeats them along each dimension that is expanded from 1.
  idxA = reshape (1:prod (szA), [szA, 1]) + zeros ([sz, 1]);
  idxB = reshape (1:prod (szB), [szB, 1]) + zeros ([sz, 1]);

  ## The first product checks the sizes and determines the class.
  C = repmat (A(:,:,1) * B(:,:,1), [1, 1, sz]);
  for i = 2:npages
    C(:,:,i) = A(:,:,idxA(i)) * B(:,:,idxB(i));
  endfor

endfunction


## Transpose the pages of A as OPTION says.
function A = transpose_pages (A, opt)

  if (! (ischar (opt) && isrow (opt)) && ! (isstring (opt) && isscalar (opt)))
    error ("pagemtimes: transpose option must be a character vector or a string scalar");
  endif

  switch (tolower (char (opt)))
    case 'none'
      return;
    case 'transpose'
      A = pagetranspose (A);
    case 'ctranspose'
      A = pagectranspose (A);
    otherwise
      error ("pagemtimes: transpose option must be 'none', 'transpose', or 'ctranspose'");
  endswitch

endfunction

## Return the numbers of rows and columns of A, and the sizes of the dimensions
## from the third to dimension ND.
function [nr, nc, sz] = page_size (A, nd)

  sz = size (A);
  sz(end+1:nd) = 1;
  nr = sz(1);
  nc = sz(2);
  sz = sz(3:end);

endfunction


%!test
%! A = magic (3);
%! M = magic (4);
%! B = M(1:3, :);
%! assert (pagemtimes (A, B), A * B, -2*eps);

## 3-D by 3-D matches a loop over the pages
%!test
%! A = reshape (1:24, 2, 3, 4);
%! B = reshape (1:24, 3, 2, 4);
%! Z = pagemtimes (A, B);
%! assert (size (Z), [2, 2, 4]);
%! for i = 1:4
%!   assert (Z(:,:,i), A(:,:,i) * B(:,:,i), -2*eps);
%! endfor

## 2-D by 3-D: the matrix multiplies every page
%!test
%! A = [1, 2; 3, 4];
%! B = reshape (1:12, 2, 2, 3);
%! Z = pagemtimes (A, B);
%! assert (size (Z), [2, 2, 3]);
%! for i = 1:3
%!   assert (Z(:,:,i), A * B(:,:,i), -2*eps);
%! endfor

%!test
%! A = rand (9, 8, 1, 3, 5, 2);
%! B = rand (8, 7, 4, 1, 5, 2);
%! C = pagemtimes (A, B);
%! assert (size (C), [9, 7, 4, 3, 5, 2]);

## 3-D by 2-D
%!test
%! A = reshape (1:12, 2, 2, 3);
%! B = [1, 2; 3, 4];
%! Z = pagemtimes (A, B);
%! assert (size (Z), [2, 2, 3]);
%! for i = 1:3
%!   assert (Z(:,:,i), A(:,:,i) * B, -2*eps);
%! endfor

## scalar operands scale every page
%!test
%! B = reshape (1:12, 2, 2, 3);
%! assert (pagemtimes (2, B), 2 * B);
%! assert (pagemtimes (B, 2), 2 * B);
%! assert (size (pagemtimes (2, B)), size (B));
%! assert (pagemtimes (2, "transpose", B, "none"), 2 * B);

## page-wise transpose
%!test
%! A = reshape (1:6, 3, 2);
%! B = reshape (1:12, 3, 4);
%! assert (pagemtimes (A, "transpose", B, "none"), A.' * B, -2*eps);
%! A = reshape (1:6, 2, 3);
%! B = reshape (1:12, 4, 3);
%! assert (pagemtimes (A, "none", B, "transpose"), A * B.', -2*eps);

%!test
%! A = reshape (1:24, 2, 3, 4) + 1i * reshape (25:48, 2, 3, 4);
%! B = reshape (1:40, 2, 5, 4);
%! assert (pagemtimes (A, "transpose", B, "none"),
%!         pagemtimes (pagetranspose (A), B), -2*eps);
%! assert (pagemtimes (A, "ctranspose", B, "none"),
%!         pagemtimes (pagectranspose (A), B), -2*eps);
%! C = reshape (1:60, 5, 3, 4);
%! assert (pagemtimes (A, "none", C, "transpose"),
%!         pagemtimes (A, pagetranspose (C)), -2*eps);

%!test
%! A = [1+2i, 3-1i; 0-1i, 2+2i];
%! B = [2, 1i; 3, 4-1i];
%! assert (pagemtimes (A, "ctranspose", B, "none"), A' * B, -2*eps);
%! assert (pagemtimes (A, "none", B, "ctranspose"), A * B', -2*eps);

%!test
%! A = reshape (1:6, 3, 2) + 1i * reshape (7:12, 3, 2);
%! B = reshape (1:8, 2, 4) - 2i * reshape (9:16, 2, 4);
%! Z = pagemtimes (A, B);
%! assert (Z, A * B);
%! assert (! isreal (Z));

%!test
%! X = reshape (1:18, 3, 3, 2) + 1i * reshape (19:36, 3, 3, 2);
%! Z = pagemtimes (X, "ctranspose", X, "none");
%! assert (size (Z), [3, 3, 2]);
%! for i = 1:2
%!   assert (Z(:,:,i), Z(:,:,i)', -2*eps);
%!   assert (Z(:,:,i), X(:,:,i)' * X(:,:,i), -2*eps);
%! endfor

%!test
%! X = ones (3, 3, 2);
%! Y = cat (4, eye (3), 2*eye (3), 3*eye (3), 4*eye (3));
%! Z = pagemtimes (X, Y);
%! assert (size (Z), [3, 3, 2, 4]);
%! for i = 1:2
%!   for j = 1:4
%!     assert (Z(:,:,i,j), X(:,:,i) * Y(:,:,1,j), -2*eps);
%!   endfor
%! endfor
%! assert (Z(:,:,2,4), 4*ones (3), -eps);

%!test
%! A = reshape (1:24, 2, 3, 2, 2);
%! B = reshape (1:12, 3, 2, 2, 1);
%! Z = pagemtimes (A, B);
%! assert (size (Z), [2, 2, 2, 2]);
%! for i = 1:2
%!   for j = 1:2
%!     assert (Z(:,:,i,j), A(:,:,i,j) * B(:,:,i,1,1), -2*eps);
%!   endfor
%! endfor

## three page dimensions, both sides expanded
%!test
%! A = reshape (1:24, 2, 3, 2, 1, 2);
%! B = reshape (1:36, 3, 2, 1, 3, 2);
%! Z = pagemtimes (A, B);
%! assert (size (Z), [2, 2, 2, 3, 2]);
%! for i = 1:2
%!   for j = 1:3
%!     for k = 1:2
%!       assert (Z(:,:,i,j,k), A(:,:,i,1,k) * B(:,:,1,j,k), -2*eps);
%!     endfor
%!   endfor
%! endfor

%!test
%! X = rand (9, 8, 1, 3);
%! Y = rand (8, 7, 4, 1);
%! assert (size (pagemtimes (X, Y)), [9, 7, 4, 3]);

## transposition changes the matrix dimensions too
%!test
%! X = rand (10, 8, 1, 3);
%! Y = rand (10, 10, 4, 1);
%! assert (size (pagemtimes (X, "transpose", Y, "none")), [8, 10, 4, 3]);
%! Y = rand (4, 8, 4, 1);
%! assert (size (pagemtimes (X, "none", Y, "transpose")), [10, 4, 4, 3]);

## 4-D by 4-D against a doubly nested loop
%!test
%! A = reshape (1:840, 4, 5, 6, 7);
%! B = reshape (1:420, 2, 5, 6, 7);
%! Z = pagemtimes (A, "none", B, "transpose");
%! assert (size (Z), [4, 2, 6, 7]);
%! for p = 1:6
%!   for q = 1:7
%!     assert (Z(:,:,p,q), A(:,:,p,q) * B(:,:,p,q).', -2*eps);
%!   endfor
%! endfor

%!test
%! A = single (reshape (1:8, 2, 2, 2));
%! Z = pagemtimes (A, A);
%! assert (class (Z), "single");
%! assert (Z(:,:,2), A(:,:,2) * A(:,:,2), -2*eps);
%! assert (class (pagemtimes (single (2), A)), "single");

## empty pages keep their shape
%!test
%! Z = pagemtimes (zeros (0, 3, 2), zeros (3, 4, 2));
%! assert (size (Z), [0, 4, 2]);
%! assert (isempty (Z));

%!test
%! Z = pagemtimes (zeros (2, 2, 0, 3), zeros (2, 2, 1, 3));
%! assert (size (Z), [2, 2, 0, 3]);
%! assert (isempty (Z));

%!test
%! Z = pagemtimes (zeros (2, 2, 1, 3), zeros (2, 2, 0, 3));
%! assert (size (Z), [2, 2, 0, 3]);
%! assert (isempty (Z));

## trailing unit dimensions don't persist
%!test
%! Z = pagemtimes (zeros (2, 2, 3, 1, 1), zeros (2, 2, 3, 1, 1));
%! assert (size (Z), [2, 2, 3]);

## empty pages take their class from *
%!test
%! Z = pagemtimes (zeros (2, 2, 0, 3, 1, "double"),
%!                 zeros (2, 2, 0, 1, 5, "single"));
%! assert (size (Z), [2, 2, 0, 3, 5]);
%! assert (class (Z), "single");
%! assert (isempty (Z));

## transpose options are case insensitive
%!test
%! A = reshape (1:6, 3, 2);
%! B = reshape (1:12, 3, 4);
%! assert (pagemtimes (A, "TRANSPOSE", B, "None"), A.' * B);

## sparse matrices, only in the trivial case
%!test
%! A = speye (2);
%! assert (pagemtimes (A, A), A * A);

## One matrix by many pages, and many pages by one matrix
%!test
%! A = reshape (1:48, 2, 3, 2, 4);
%! B = [1, 2; 3, 4; 5, 6];
%! C = pagemtimes (A, B);
%! assert (size (C), [2, 2, 2, 4]);
%! D = pagemtimes (B, A);
%! assert (size (D), [3, 3, 2, 4]);
%! for i = 1:8
%!   assert (C(:,:,i), A(:,:,i) * B);
%!   assert (D(:,:,i), B * A(:,:,i));
%! endfor

## Pages that are scalars, with the values of Matlab R2024a
%!test
%! A = reshape (1:3, 1, 1, 3);
%! B = reshape (1:18, 2, 3, 3);
%! assert (pagemtimes (A, B), A .* B);
%! assert (pagemtimes (B, A), A .* B);
%! assert (pagemtimes (A, ones (2, 3)), A .* ones (2, 3));
%! assert (pagemtimes (A, 1:4), A .* (1:4));
%! assert (pagemtimes ((1:4)', A), A .* (1:4)');
%!assert (pagemtimes (zeros (1, 1, 0), ones (2, 3)), zeros (2, 3, 0))
%!assert (pagemtimes (ones (2, 3), zeros (1, 1, 0)), zeros (2, 3, 0))
%!assert (pagemtimes (single (zeros (1, 1, 0)), ones (2, 3, 0)),
%!        single (zeros (2, 3, 0)))
%!assert (pagemtimes (ones (2, 3, 0), ones (1, 1, 1, 2)), zeros (2, 3, 0, 2))
%!assert (pagemtimes (ones (1, 1, 3), zeros (0, 3)), zeros (0, 3, 3))

## Empty matrices in the pages give zeros
%!assert (pagemtimes (zeros (2, 0, 3), zeros (0, 4, 3)), zeros (2, 4, 3))
%!assert (pagemtimes (zeros (2, 0, 3), zeros (0, 4)), zeros (2, 4, 3))
%!assert (pagemtimes (zeros (2, 0), zeros (0, 4, 3)), zeros (2, 4, 3))
%!assert (pagemtimes (zeros (2, 0, 0), zeros (0, 3)), zeros (2, 3, 0))

## A page that is complex after one that is real
%!test
%! A = reshape (1:12, 2, 2, 3);
%! A(1,1,2) = 1i;
%! B = reshape (1:12, 2, 2, 3);
%! C = pagemtimes (A, B);
%! assert (iscomplex (C));
%! for i = 1:3
%!   assert (C(:,:,i), A(:,:,i) * B(:,:,i));
%! endfor

## Test input validation
%!error <Invalid call> pagemtimes ()
%!error <Invalid call> pagemtimes (1)
%!error <Invalid call> pagemtimes (1, "none", 1)
%!error <Invalid call> pagemtimes (1, "none", 1, "none", 1)
%!error <must be a character vector or a string scalar>
%! pagemtimes (1, 1, 1, "none");
%!error <must be a character vector or a string scalar>
%! pagemtimes (1, {"none"}, 1, "none");
%!error <must be a character vector or a string scalar>
%! pagemtimes (1, ["none"; "none"], 1, "none");
%!error <transpose option must be 'none'> pagemtimes (1, "adjoint", 1, "none")
%!error <transpose option must be 'none'> pagemtimes (1, "none", 1, "T")
## Test shortcut path using normal '*' operator
%!error <nonconformant arguments> pagemtimes (ones (2, 3), ones (2, 3))
%!error <dimensions of A and B after the second must be equal or 1>
%! pagemtimes (ones (2, 2, 3), ones (2, 2, 4));
%!error <dimensions of A and B after the second must be equal or 1>
%! pagemtimes (ones (2, 2, 3, 2), ones (2, 2, 3, 3));
%!error <dimensions of A and B after the second must be equal or 1>
%! pagemtimes (ones (2, 2, 3), ones (2, 2, 0));
## Test normal '*' operator when npages == 0
%!error <nonconformant arguments>
%! pagemtimes (zeros (2, 3, 0, 3), zeros (4, 2, 0, 1));
## General test of '*' operator
%!error <not implemented for 'matrix' by 'cell' operations>
%! pagemtimes (ones (2, 2, 2), {1, 2; 3, 4});
## Verify first product checks the sizes and determines the class
%!error <nonconformant arguments> pagemtimes (ones (2, 3, 4), ones (4, 3, 4))
%!error <op1 is 2x3, op2 is 2x3> pagemtimes (ones (2, 3), ones (2, 3, 4))
%!error <op1 is 2x3, op2 is 2x3> pagemtimes (ones (2, 3, 4), ones (2, 3))
