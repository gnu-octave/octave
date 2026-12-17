////////////////////////////////////////////////////////////////////////
//
// Copyright (C) 2008-2026 The Octave Project Developers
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

// Adapted from previous version of dlmread.occ as authored by Kai
// Habel, but core code has been completely re-written.

#if defined (HAVE_CONFIG_H)
#  include "config.h"
#endif

#include <cctype>
#include <clocale>
#include <cmath>
#include <cstdlib>

#include <algorithm>
#if defined (OCTAVE_HAVE_STD_FROM_CHARS_DOUBLE)
#  include <charconv>
#endif
#include <fstream>
#include <limits>
#include <sstream>
#include <string>
#include <string_view>
#include <system_error>
#include <utility>
#include <vector>

#if defined (OCTAVE_HAVE_FAST_FLOAT)
#  include <fast_float/fast_float.h>
#endif

#include "file-ops.h"
#include "lo-ieee.h"
#include "oct-sysdep.h"

#include "defun.h"
#include "error.h"
#include "interpreter.h"
#include "oct-stream.h"
#include "ovl.h"
#include "utils.h"

OCTAVE_BEGIN_NAMESPACE(octave)

static constexpr octave_idx_type IDX_MAX
  = std::numeric_limits<octave_idx_type>::max () - 1;

static constexpr double IDX_MAX_DBL = static_cast<double> (IDX_MAX);

// All characters for which std::isspace returns true in the "C" locale.
// '\n' is already stripped by std::getline but is included for completeness.
static constexpr std::string_view WS_CHARS = " \t\r\n\v\f";

static bool
starts_with_sign (std::string_view s)
{
  return s.starts_with ('+') || s.starts_with ('-');
}

static bool
is_imag_unit (char ch)
{
  return ch == 'i' || ch == 'j' || ch == 'I' || ch == 'J';
}

static std::string_view
trim_field (std::string_view s)
{
  std::size_t first = s.find_first_not_of (WS_CHARS);
  if (first == std::string_view::npos)
    return {};

  s.remove_prefix (first);
  return s.substr (0, s.find_last_not_of (WS_CHARS) + 1);
}

// Parse a number in the C locale, returning a pointer past it on success
// or s.data () on failure.  The caller trims the field before parsing.
static const char *
parse_double (std::string_view s, double& val)
{
  const char *const orig_start = s.data ();
  if (s.empty ())
    return orig_start;

  // from_chars accepts '-' but not '+'.
  bool negative = s.starts_with ('-');
  std::string_view unsigned_part = s;
  if (s.starts_with ('+') || negative)
    {
      unsigned_part.remove_prefix (1);
      if (unsigned_part.empty () || starts_with_sign (unsigned_part))
        return orig_start;
      if (! negative)
        s.remove_prefix (1);
    }

  // Match read_value's case-insensitive Inf, NaN, and NA prefixes, ignoring
  // the sign of NaN and NA.  Consume only the short form so that "Infinity"
  // is rejected by the caller and "nan(payload)" retains the NaN prefix.
  if (unsigned_part.size () >= 2
      && (unsigned_part[0] == 'n' || unsigned_part[0] == 'N')
      && (unsigned_part[1] == 'a' || unsigned_part[1] == 'A'))
    {
      if (unsigned_part.size () >= 3
          && (unsigned_part[2] == 'n' || unsigned_part[2] == 'N'))
        {
          val = lo_ieee_nan_value ();
          return unsigned_part.data () + 3;
        }

      val = lo_ieee_na_value ();
      return unsigned_part.data () + 2;
    }
  else if (unsigned_part.size () >= 3
           && (unsigned_part[0] == 'i' || unsigned_part[0] == 'I')
           && (unsigned_part[1] == 'n' || unsigned_part[1] == 'N')
           && (unsigned_part[2] == 'f' || unsigned_part[2] == 'F'))
    {
      val = negative ? -lo_ieee_inf_value () : lo_ieee_inf_value ();
      return unsigned_part.data () + 3;
    }

  auto [p, ec]
#if defined (OCTAVE_HAVE_STD_FROM_CHARS_DOUBLE)
    = std::from_chars (s.data (), s.data () + s.size (), val);
#elif defined (OCTAVE_HAVE_FAST_FLOAT)
    = fast_float::from_chars (s.data (), s.data () + s.size (), val);
#else
#  error "Cannot convert string to floating-point number.  This should be unreachable."
#endif

  if (ec == std::errc::result_out_of_range)
    {
      // Both overflow and underflow report result_out_of_range.  On this
      // rare path, strtod distinguishes them and preserves the sign of zero.
      // Copy only the consumed number to provide a terminating NUL without
      // reading past the view.  Do not rely on the value left by from_chars.
      std::string number (s.data (), p - s.data ());
      val = std::strtod (number.c_str (), nullptr);
    }
  else if (ec != std::errc {})
    return orig_start;

  // from_chars stops before an incomplete exponent; read_value rejected it.
  // An extra e/E after a complete exponent is trailing text, not another
  // exponent (e.g. "1e5e" retains the numeric prefix 1e5).
  if (p != s.data () + s.size () && (*p == 'e' || *p == 'E'))
    {
      std::string_view number (s.data (), p - s.data ());
      if (number.find_first_of ("eE") == std::string_view::npos)
        return orig_start;
    }

  return p;
}

// importdata tries numeric input first.  A table with text fields or
// row labels needs one value per source field for text recovery.
enum class read_mode
{
  delimited,
  numeric_table,
  mixed_table
};

// Parse the suffix of a real number.  Only an adjacent signed coefficient
// and unit form a single complex number.  A separate numeric token is left
// for the next output column.  Return false for an invalid field.
static bool
parse_suffix (std::string_view tail, double& y, std::string_view& remaining,
              read_mode mode)
{
  bool adjacent_sign = starts_with_sign (tail);
  bool spaced = WS_CHARS.find (tail.front ()) != std::string_view::npos;
  std::string_view rest = trim_field (tail);
  double coeff = 0.0;
  const char *p = parse_double (rest, coeff);

  // Only a signed adjacent coefficient followed by a terminal unit
  // completes the original number.
  if (adjacent_sign && p != rest.data ()
      && p == rest.data () + rest.size () - 1 && is_imag_unit (*p))
    {
      y = coeff;
      return true;
    }

  if (mode == read_mode::mixed_table)
    return false;

  if (p == rest.data ())
    {
      // A detached unit or sign is an invalid numeric token.  Defer the
      // diagnostic until the caller actually needs that column.
      if ((spaced && rest.size () == 1 && is_imag_unit (rest.front ()))
          || (rest.size () > 1
              && starts_with_sign (rest)
              && WS_CHARS.find (rest[1]) != std::string_view::npos))
        remaining = rest;

      return ! remaining.empty () || mode == read_mode::delimited;
    }

  std::string_view suffix = rest.substr (p - rest.data ());
  std::string_view marker = trim_field (suffix);
  if (! marker.empty () && is_imag_unit (marker.front ()))
    {
      if (marker.size () != 1)
        return false;  // Text after an imaginary unit.
    }
  else if (! suffix.empty ()
           && WS_CHARS.find (suffix.front ()) == std::string_view::npos)
    return mode == read_mode::delimited;  // Numeric prefix of "1+2x".

  if (spaced || adjacent_sign || tail.starts_with ('.'))
    remaining = rest;

  return ! remaining.empty () || mode == read_mode::delimited;
}

static bool
read_cell_spec (std::istream& is, octave_idx_type& row, octave_idx_type& col)
{
  bool stat = false;

  if (is.peek () == std::istream::traits_type::eof ())
    stat = true;
  else
    {
      if (::isalpha (is.peek ()))
        {
          col = 0;
          while (is && ::isalpha (is.peek ()))
            {
              char ch = is.get ();
              col *= 26;
              if (ch >= 'a')
                col += ch - 'a' + 1;
              else
                col += ch - 'A' + 1;
            }
          col--;

          if (is)
            {
              is >> row;
              row--;
              if (is)
                stat = true;
            }
        }
    }

  return stat;
}

static bool
parse_range_spec (const octave_value& range_spec,
                  octave_idx_type& rlo, octave_idx_type& clo,
                  octave_idx_type& rup, octave_idx_type& cup)
{
  bool stat = true;

  if (range_spec.is_string ())
    {
      std::istringstream is (range_spec.string_value ());
      char ch = is.peek ();

      if (ch == '.' || ch == ':')
        {
          rlo = 0;
          clo = 0;
          ch = is.get ();
          if (ch == '.')
            {
              ch = is.get ();
              if (ch != '.')
                stat = false;
            }
        }
      else
        {
          stat = read_cell_spec (is, rlo, clo);

          if (stat)
            {
              ch = is.peek ();

              if (ch == '.' || ch == ':')
                {
                  ch = is.get ();
                  if (ch == '.')
                    {
                      ch = is.get ();
                      if (! is || ch != '.')
                        stat = false;
                    }

                  rup = IDX_MAX;
                  cup = IDX_MAX;
                }
              else
                {
                  rup = rlo;
                  cup = clo;
                  if (! is || ! is.eof ())
                    stat = false;
                }
            }
        }

      if (stat && is && ! is.eof ())
        stat = read_cell_spec (is, rup, cup);

      if (! is || ! is.eof ())
        stat = false;
    }
  else if (range_spec.is_real_matrix () && range_spec.numel () == 4)
    {
      NDArray range (range_spec.array_value ());
      if (range.any_element_is_nan ())
        error ("dlmread: NaN is not a valid row or column specifier");

      // Reject negative indices
      for (octave_idx_type k = 0; k < 4; k++)
        {
          if (range(k) < 0)
            error ("dlmread: RANGE indices must be non-negative");
        }
      // Safe type converter double to octave_idx_type
      auto safe_idx_cast = [] (double val)
        {
          if (val >= IDX_MAX_DBL)
            return IDX_MAX;
          else
            return static_cast<octave_idx_type> (val);
        };

      rlo = safe_idx_cast (range(0));
      clo = safe_idx_cast (range(1));
      rup = safe_idx_cast (range(2));
      cup = safe_idx_cast (range(3));
    }
  else
    stat = false;

  return stat;
}

static octave_value_list
dlmread_internal (interpreter& interp, const octave_value_list& args,
                  read_mode mode);

DEFMETHOD (__importdata_ascii__, interp, args, ,
           doc: /* -*- texinfo -*-
@deftypefn {} {[@var{data}, @var{mixed}] =} __importdata_ascii__ (@var{file}, @var{sep}, @var{r0}, @var{c0})
Internal function for reading numeric and mixed tables in @code{importdata}.
@end deftypefn */)
{
  if (args.length () != 4 || ! args(0).is_string ())
    print_usage ();

  if (args(3).idx_type_value () == 0)
    {
      // An empty result list signals text in the data.  Retry with
      // one column per field so importdata can recover the source text.
      octave_value_list result
        = dlmread_internal (interp, args, read_mode::numeric_table);
      if (result.length ())
        return ovl (result(0), false);
    }

  octave_value_list result
    = dlmread_internal (interp, args, read_mode::mixed_table);
  return ovl (result(0), true);
}

DEFMETHOD (dlmread, interp, args, ,
           doc: /* -*- texinfo -*-
@deftypefn  {} {@var{data} =} dlmread (@var{file})
@deftypefnx {} {@var{data} =} dlmread (@var{file}, @var{sep})
@deftypefnx {} {@var{data} =} dlmread (@var{file}, @var{sep}, @var{r0}, @var{c0})
@deftypefnx {} {@var{data} =} dlmread (@var{file}, @var{sep}, @var{range})
@deftypefnx {} {@var{data} =} dlmread (@dots{}, "emptyvalue", @var{EMPTYVAL})
Read numeric data from the text file @var{file} which uses the delimiter
@var{sep} between data values.

If @var{sep} is not defined the separator between fields is determined from
the file itself.  A row ending in a non-whitespace delimiter includes
a final empty field.

Write complex numbers without internal whitespace, for example @code{4+4i}
or @code{-2j}.  Separate numbers within a field can consume subsequent
columns.  The widest delimited line determines the number of columns.
Extra values wrap to the next output row, up to the number of data lines.
For example, @code{9,4 +4i,8} alone reads as @code{[9, 4, 4i]}.  If a
second line contains @code{1,2,3}, the result is @code{[9, 4, 4i; 8, 0, 0]}.

The optional scalar arguments @var{r0} and @var{c0} define the starting row
and column of the data to be read.  These values are indexed from zero,
i.e., the first data row corresponds to an index of zero.

The @var{range} parameter specifies exactly which data elements are read.
The first form of the parameter is a 4-element vector containing the upper
left and lower right corners @code{[@var{R0},@var{C0},@var{R1},@var{C1}]}
where the indices are zero-based.  To specify the last column---the equivalent
of @code{end} when indexing---use the specifier @code{Inf}.  Alternatively,
use a spreadsheet range such as @qcode{"A2..Q15"}.  As an Octave extension,
a colon may replace the two periods, as in @qcode{"A2:Q15"}.  Both forms
select the same cells.  The first column is @qcode{'A'} and the first row
is 1.

@var{file} should be a filename or a file id given by @code{fopen}.  In the
latter case, the file is read until end of file is reached.

The @qcode{"emptyvalue"} option may be used to specify the value used to
fill empty fields.  The default is zero.  Note that any non-numeric values,
such as text, are also replaced by the @qcode{"emptyvalue"}.
An isolated imaginary unit or a detached sign encountered while reading
another number from the same field raises an error unless @qcode{"emptyvalue"}
was specified.
@seealso{csvread, textscan, dlmwrite}
@end deftypefn */)
{
  return dlmread_internal (interp, args, read_mode::delimited);
}

static octave_value_list
dlmread_internal (interpreter& interp, const octave_value_list& args,
                  read_mode mode)
{
  int nargin = args.length ();

  bool numeric_table = mode == read_mode::numeric_table;
  double empty_value = (mode == read_mode::delimited
                        ? 0.0 : lo_ieee_na_value ());
  bool have_empty_value = false;

  if (mode == read_mode::delimited && nargin > 2
      && args(nargin-2).is_string ()
      && args(nargin-2).string_value () == "emptyvalue")
    {
      empty_value = args(nargin-1).double_value ();
      have_empty_value = true;

      nargin -= 2;
    }

  if (nargin < 1 || nargin > 4)
    print_usage ();

  std::istream *input = nullptr;
  std::ifstream input_file;

  if (args(0).is_string ())
    {
      // Filename.
      std::string fname (args(0).string_value ());

      std::string tname = sys::file_ops::tilde_expand (fname);

      tname = find_data_file_in_load_path ("dlmread", tname);

#if defined (OCTAVE_USE_WINDOWS_API)
      std::wstring wname = sys::u8_to_wstring (tname);
      input_file.open (wname.c_str (), std::ios::in);
#else
      input_file.open (tname.c_str (), std::ios::in);
#endif

      if (! input_file)
        error ("dlmread: unable to open file '%s'", fname.c_str ());

      input = &input_file;
    }
  else if (args(0).is_scalar_type ())
    {
      stream_list& streams = interp.get_stream_list ();

      stream is = streams.lookup (args(0), "dlmread");

      input = is.input_stream ();

      if (! input)
        error ("dlmread: stream FILE not open for input");
    }
  else
    error ("dlmread: FILE argument must be a string or file id");

  // Set default separator.
  std::string sep;
  if (nargin > 1)
    {
      if (args(1).is_sq_string ())
        sep = do_string_escapes (args(1).string_value ());
      else
        sep = args(1).string_value ();
    }

  // Take a subset if a range was given.
  octave_idx_type r0 = 0;
  octave_idx_type c0 = 0;
  octave_idx_type r1 = IDX_MAX;
  octave_idx_type c1 = IDX_MAX;
  if (nargin > 2)
    {
      if (nargin == 3)
        {
          if (! parse_range_spec (args(2), r0, c0, r1, c1))
            error ("dlmread: error parsing RANGE");
        }
      else if (nargin == 4)
        {
          r0 = args(2).idx_type_value ();
          c0 = args(3).idx_type_value ();
        }

      if (r0 < 0 || c0 < 0)
        error ("dlmread: left (R0) and top (C0) must be positive");

      // Short-circuit and return if range is empty
      if (r1 < r0 || c1 < c0)
        return ovl (Matrix (0, 0));
    }

  octave_idx_type i = 0;
  octave_idx_type j = 0;
  octave_idx_type r = 1;
  octave_idx_type c = 1;
  // Start with a reasonable size to avoid constant resizing of matrix.
  octave_idx_type rmax = 32;
  octave_idx_type cmax = 0;

  Matrix rdata (rmax, cmax, empty_value);
  ComplexMatrix cdata;

  bool iscmplx = false;
  bool sep_is_wspace = (sep.find_first_of (WS_CHARS) != std::string::npos);
  bool auto_sep_is_wspace = false;

  if (r0 == 0)
    {
      // Peek into stream and potentially strip Byte Order Mark (BOM)
      const char BOM[3] = {'\xEF', '\xBB', '\xBF'};
      char buf[3];
      int i_bom;
      bool found_bom = true;
      for (i_bom = 0; i_bom < 3; i_bom++)
        {
          char ch_p = input->peek ();
          if (ch_p == BOM[i_bom])
            buf[i_bom] = input->get ();
          else
            {
              found_bom = false;
              break;
            }
        }
      // Put back read characters if it wasn't a BOM
      if (! found_bom)
        {
          for (int i_ret = i_bom-1; i_ret >= 0; i_ret--)
            input->putback (buf[i_ret]);
        }
    }

  // Use the C locale for strtod on out-of-range numbers and for isalpha.
  char *prev_locale = std::setlocale (LC_ALL, nullptr);
  std::string old_locale (prev_locale ? prev_locale : "");
  std::setlocale (LC_ALL, "C");
  unwind_action act ([old_locale] ()
    {
      std::setlocale (LC_ALL, old_locale.c_str ());
    });

  std::string line;

  // Skip the r0 leading lines
  octave_idx_type rcnt = r0;
  while (rcnt > 0 && getline (*input, line))
    rcnt--;

  if (rcnt > 0)
    return ovl (Matrix (0, 0)); // Not enough lines in file to satisfy RANGE
  else
    r1 -= r0;

  auto read_line = [&input, &sep, &sep_is_wspace, &auto_sep_is_wspace] (std::string& text)
    {
      while (getline (*input, text))
        {
          // Treat CRLF like LF, including after an explicit separator.
          if (text.ends_with ('\r') && sep.find ('\r') == std::string::npos)
            text.pop_back ();

          if ((sep_is_wspace && ! auto_sep_is_wspace)
              || text.find_first_not_of (WS_CHARS) != std::string::npos)
            return true;
        }

      return false;
    };

  auto first_field = [&auto_sep_is_wspace] (const std::string& text)
    {
      return auto_sep_is_wspace ? text.find_first_not_of (WS_CHARS) : 0;
    };

  // Advance to the next field, using the same rules when counting
  // columns and reading the data.  Only a non-whitespace separator
  // at the end of the line contributes a final empty field.
  auto next_field = [&sep, &auto_sep_is_wspace] (const std::string& text, std::size_t& pos)
    {
      std::size_t start = pos;
      std::size_t end = (sep.size () == 1
                         ? text.find (sep[0], start)
                         : text.find_first_of (sep, start));

      if (end == std::string::npos)
        pos = std::string::npos;
      else if (auto_sep_is_wspace)
        pos = text.find_first_not_of (WS_CHARS, end);
      else if (end + 1 == text.size ()
               && WS_CHARS.find (text[end]) != std::string_view::npos)
        pos = std::string::npos;
      else
        pos = end + 1;

      return std::string_view (text).substr (start, end - start);
    };

  auto count_fields = [&next_field] (const std::string& text, std::size_t pos)
    {
      octave_idx_type n = 0;
      while (pos != std::string::npos)
        {
          next_field (text, pos);
          n++;
        }
      return n;
    };

  // Most inputs need only one pass.  If a field contains a second number, the
  // widest line determines whether extra values wrap.  The number of input
  // lines limits dlmread's output.  Numeric importdata tables can instead grow
  // beyond the number of input lines.
  octave_idx_type width = IDX_MAX;
  std::vector<std::string> pending;
  std::size_t cursor = 0;

  auto seek_input = [&input] (std::streampos pos)
    {
      input->clear ();
      input->seekg (pos);
      if (! *input)
        error ("dlmread: unable to restore file position");
    };

  unwind_action_safe restore_position;

  auto measure_input = [&] (std::size_t pos)
    {
      // Before the first extra token, j is also the field count so far.
      width = std::max (cmax, j + count_fields (line, pos));
      octave_idx_type last = i;
      if (last < r1 && ! input->eof ())
        {
          // Only buffer lines when the stream cannot be rewound.
          std::streampos restart = input->tellg ();
          if (restart == std::streampos (-1))
            input->clear ();

          std::string text;
          while (last < r1 && read_line (text))
            {
              octave_quit ();
              last++;
              width = std::max (width, count_fields (text, first_field (text)));
              if (restart == std::streampos (-1))
                pending.push_back (std::move (text));
            }

          if (restart != std::streampos (-1))
            {
              // Wrapped rows may fill the output before the last line
              // is read again.  Keep the end position for a caller's fid.
              if (! input_file.is_open ())
                {
                  bool at_eof = input->eof ();
                  input->clear ();
                  std::streampos resume = input->tellg ();
                  if (resume != std::streampos (-1))
                    restore_position.set ([&seek_input, &input, resume, at_eof] ()
                      {
                        seek_input (resume);
                        if (at_eof)
                          input->peek ();
                      });
                }
              seek_input (restart);
            }
        }

      if (! numeric_table)
        r1 = last;
      c = width;
    };

  // Read the data one field at a time, growing the matrix as needed.
  while (cursor < pending.size () || read_line (line))
    {
      if (cursor < pending.size ())
        line = std::move (pending[cursor++]);

      // Infer separator from file if delimiter is blank.
      if (sep.empty ())
        {
          // Skip leading whitespace.
          std::size_t pos1 = line.find_first_not_of (WS_CHARS);

          // For Matlab compatibility, blank delimiter should
          // correspond to whitespace (space and tab).
          std::size_t n = line.find_first_of (",:; \t", pos1);
          if (n == std::string::npos)
            {
              sep = " \t";
              auto_sep_is_wspace = true;
            }
          else
            {
              char ch = line.at (n);

              switch (ch)
                {
                case ' ':
                case '\t':
                  sep = " \t";
                  auto_sep_is_wspace = true;
                  break;

                default:
                  sep = ch;
                  break;
                }
            }
        }

      std::size_t pos = first_field (line);

      if (cmax == 0)
        {
          cmax = count_fields (line, pos);
          rdata.resize (rmax, cmax, empty_value);
        }

      r = (r > i + 1 ? r : i + 1);
      j = 0;
      bool wrapped = false;
      bool incomplete = false;

      std::string_view remaining;
      while (pos != std::string::npos || ! remaining.empty ())
        {
          octave_quit ();

          if (j == width)
            {
              if (i == r1)
                break;

              i++;
              r = i + 1;
              j = 0;
              wrapped = true;
            }

          bool continuation = ! remaining.empty ();
          std::string_view str_v
            = (continuation ? remaining : trim_field (next_field (line, pos)));
          remaining = {};

          c = (c > j + 1 ? c : j + 1);
          if (r > rmax || c > cmax)
            {
              // Use resize_and_fill for the case of unequal length rows.
              // Keep rmax a power of 2.
              rmax = std::max (2*(r-1), rmax);
              cmax = std::max (c, cmax);
              if (iscmplx)
                cdata.resize (rmax, cmax, empty_value);
              else
                rdata.resize (rmax, cmax, empty_value);
            }

          // Every field consumes one column, even if it is empty or invalid.
          octave_idx_type col = j++;
          if (str_v.empty ())
            continue;

          double x = 0.0;
          const char *ptr = parse_double (str_v, x);
          if (ptr == str_v.data ())
            {
              if (numeric_table)
                {
                  if (! continuation)
                    return ovl ();  // Text field, retry as a mixed table.

                  // A malformed extra token ends the numeric scan.
                  // Retain the values read so far and pad this row.
                  j = col;
                  incomplete = true;
                  break;
                }

              if (continuation && ! have_empty_value)
                error ("dlmread: unable to parse numeric field at row %"
                       OCTAVE_IDX_TYPE_FORMAT ", field %" OCTAVE_IDX_TYPE_FORMAT,
                       i + 1, col + 1);
              continue;
            }

          const char *str_end = str_v.data () + str_v.size ();
          double y = 0.0;
          bool pure_imag = false;
          if (ptr != str_end)
            {
              if (is_imag_unit (*ptr))
                {
                  if (ptr + 1 != str_end)
                    {
                      if (numeric_table)
                        return ovl ();
                      continue;  // Reject text after the marker, e.g. "2infi".
                    }

                  pure_imag = true;
                  y = x;
                  x = 0.0;
                }
              else if (std::isalpha (static_cast<unsigned char> (*ptr))
                       && ! std::isfinite (x))
                {
                  if (numeric_table)
                    return ovl ();
                  continue;  // Reject alphabetic suffixes on Inf, NA and NaN.
                }
              else
                {
                  std::string_view tail = str_v.substr (ptr - str_v.data ());
                  if (! parse_suffix (tail, y, remaining, mode))
                    {
                      if (numeric_table)
                        return ovl ();
                      continue;
                    }

                  if (! remaining.empty () && width == IDX_MAX)
                    measure_input (pos);
                }
            }

          if (! iscmplx && (pure_imag || y != 0.0))
            {
              iscmplx = true;
              cdata = ComplexMatrix (rdata);
            }

          if (iscmplx)
            cdata(i, col) = Complex (x, y);
          else
            rdata(i, col) = x;
        }

      // Pad the last row of a wrapped or incomplete numeric record
      // without consuming any values from the following line.
      if (numeric_table && (wrapped || incomplete))
        for (; j < width; j++)
          {
            if (iscmplx)
              cdata(i, j) = lo_ieee_nan_value ();
            else
              rdata(i, j) = lo_ieee_nan_value ();
          }

      if (incomplete || i == r1)
        break;

      i++;
    }

  // Clip selection indices to actual size of data
  if (r1 >= r)
    r1 = r - 1;
  if (c1 >= c)
    c1 = c - 1;

  if (iscmplx)
    {
      if ((i == 0 && j == 0) || (c0 > c1))
        return ovl (ComplexMatrix (0, 0));

      cdata = cdata.extract (0, c0, r1, c1);
      return ovl (cdata);
    }
  else
    {
      if ((i == 0 && j == 0) || (c0 > c1))
        return ovl (Matrix (0, 0));

      rdata = rdata.extract (0, c0, r1, c1);
      return ovl (rdata);
    }
}

/*
%!test
%! file = tempname ();
%! unwind_protect
%!   fid = fopen (file, "wt");
%!   fwrite (fid, "1, 2, 3\n4, 5, 6\n7, 8, 9\n10, 11, 12");
%!   fclose (fid);
%!
%!   assert (dlmread (file), [1, 2, 3; 4, 5, 6; 7, 8, 9;10, 11, 12]);
%!   assert (dlmread (file, ","), [1, 2, 3; 4, 5, 6; 7, 8, 9; 10, 11, 12]);
%!   assert (dlmread (file, ",", [1, 0, 2, 1]), [4, 5; 7, 8]);
%!   assert (dlmread (file, ",", "B1..C2"), [2, 3; 5, 6]);
%!   assert (dlmread (file, ",", "B1:C2"), [2, 3; 5, 6]);
%!   assert (dlmread (file, ",", "..C2"), [1, 2, 3; 4, 5, 6]);
%!   assert (dlmread (file, ",", 0, 1), [2, 3; 5, 6; 8, 9; 11, 12]);
%!   assert (dlmread (file, ",", "B1.."), [2, 3; 5, 6; 8, 9; 11, 12]);
%!   assert (dlmread (file, ",", 10, 0), []);
%!   assert (dlmread (file, ",", 0, 10), []);
%!   fail ('dlmread (file, ",", [0 1])', "error parsing RANGE");
%! unwind_protect_cleanup
%!   unlink (file);
%! end_unwind_protect

%!test <*47413>
%! file = tempname ();
%! unwind_protect
%!   fid = fopen (file, "wt");
%!   fwrite (fid, "1, 2, 3\n4+4i, 5, 6\n7, 8, 9\n10, 11, 12");
%!   fclose (fid);
%!
%!   assert (dlmread (file), [1, 2, 3; 4 + 4i, 5, 6; 7, 8, 9; 10, 11, 12]);
%!   assert (dlmread (file, ","), [1,2,3; 4 + 4i, 5, 6; 7, 8, 9; 10, 11, 12]);
%!   assert (dlmread (file, ",", [1, 0, 2, 1]), [4 + 4i, 5; 7, 8]);
%!   assert (dlmread (file, ",", "A2..B3"), [4 + 4i, 5; 7, 8]);
%!   assert (dlmread (file, ",", "A2:B3"), [4 + 4i, 5; 7, 8]);
%!   assert (dlmread (file, ",", "..B3"), [1, 2; 4 + 4i, 5; 7, 8]);
%!   assert (dlmread (file, ",", 1, 0), [4 + 4i, 5, 6; 7, 8, 9; 10, 11, 12]);
%!   assert (dlmread (file, ",", "A2.."), [4 + 4i, 5, 6; 7, 8, 9; 10, 11, 12]);
%!   assert (dlmread (file, ",", 10, 0), []);
%!   assert (dlmread (file, ",", 0, 10), []);
%! unwind_protect_cleanup
%!   unlink (file);
%! end_unwind_protect

%!test <*42025>
%! file = tempname ();
%! unwind_protect
%!   fid = fopen (file, "wt");
%!   fwrite (fid, "    \n 1 2\n11 22\n ");
%!   fclose (fid);
%!
%!   assert (dlmread (file), [1, 2; 11, 22]);
%!   assert (dlmread (file, " "), [ 0,  0, 0, 0
%!                                  0,  1, 2, 0
%!                                 11, 22, 0, 0
%!                                  0,  0, 0, 0]);
%! unwind_protect_cleanup
%!   unlink (file);
%! end_unwind_protect

%!test <*50589>
%! file = tempname ();
%! unwind_protect
%!   fid = fopen (file, "wt");
%!   fwrite (fid, "1;2;3\n");
%!   fwrite (fid, "1i;2I;3j;4J\n");
%!   fwrite (fid, "4;5;6\n");
%!   fwrite (fid, "-4i;+5I;-6j;+7J\n");
%!   fclose (fid);
%!
%!   assert (dlmread (file), [1, 2, 3, 0; 1i, 2i, 3i, 4i;
%!                            4, 5, 6, 0; -4i, 5i, -6i, 7i]);
%!   assert (dlmread (file, "", [0 0 0 3]), [1, 2, 3]);
%!   assert (dlmread (file, "", [1 0 1 3]), [1i, 2i, 3i, 4i]);
%! unwind_protect_cleanup
%!   unlink (file);
%! end_unwind_protect

## NA was not properly read from a file
%!test
%! file = tempname ();
%! unwind_protect
%!   fid = fopen (file, "wt");
%!   fwrite (fid, "1,NA,3");
%!   fclose (fid);
%!
%!   assert (dlmread (file), [1, NA, 3]);
%! unwind_protect_cleanup
%!   unlink (file);
%! end_unwind_protect

## "Name" was read as NA rather than parse error
%!test <*54029>
%! file = tempname ();
%! unwind_protect
%!   fid = fopen (file, "wt");
%!   fwrite (fid, "NaNe,bNa,Name,c\n1,NaN,3,Inftest\n-Inf,6,NA,8");
%!   fclose (fid);
%!
%!   assert (dlmread (file), [0, 0, 0, 0; 1, NaN, 3, 0; -Inf, 6, NA, 8]);
%! unwind_protect_cleanup
%!   unlink (file);
%! end_unwind_protect

## Infinity incorrectly changed matrix to complex, rather than parse error
%!test
%! file = tempname ();
%! unwind_protect
%!   fid = fopen (file, "wt");
%!   fwrite (fid, "1,Infinity,3");
%!   fclose (fid);
%!
%!   assert (dlmread (file), [1, 0, 3]);
%! unwind_protect_cleanup
%!   unlink (file);
%! end_unwind_protect

## Purely complex numbers with trailing garbage produced complex matrix
%!test
%! file = tempname ();
%! unwind_protect
%!   fid = fopen (file, "wt");
%!   fwrite (fid, "1,2jack,3");
%!   fclose (fid);
%!
%!   assert (dlmread (file), [1, 0, 3]);
%! unwind_protect_cleanup
%!   unlink (file);
%! end_unwind_protect

## Verify UTF-8 Byte Order Mark does not cause problems with reading
%!test <*58813>
%! file = tempname ();
%! unwind_protect
%!   fid = fopen (file, "wt");
%!   fwrite (fid, char ([0xEF, 0xBB, 0xBF]));  # UTF-8 BOM
%!   fwrite (fid, "1,2\n3,4");
%!   fclose (fid);
%!
%!   assert (dlmread (file), [1, 2; 3, 4]);
%! unwind_protect_cleanup
%!   unlink (file);
%! end_unwind_protect

## DOS line endings, blank lines, and trailing whitespace with auto separators
%!test
%! file = tempname ();
%! unwind_protect
%!   fid = fopen (file, "wb");  # binary mode to preserve \r
%!   fwrite (fid, "1 2 3 \r\n\r\n \t\r\n4 5 6\t \r\n");
%!   fclose (fid);
%!
%!   assert (dlmread (file), [1, 2, 3; 4, 5, 6]);
%! unwind_protect_cleanup
%!   unlink (file);
%! end_unwind_protect

## A final non-whitespace separator contributes one more field.
%!test
%! file = tempname ();
%! unwind_protect
%!   for eol = {"\n", "\r\n", ""}
%!     fid = fopen (file, "wb");
%!     fwrite (fid, ["1,2,", eol{1}]);
%!     fclose (fid);
%!     assert (dlmread (file), [1, 2, 0]);
%!     assert (dlmread (file, ","), [1, 2, 0]);
%!     assert (dlmread (file, ",", [0 2 0 2], "emptyvalue", -9), -9);
%!   endfor
%! unwind_protect_cleanup
%!   unlink (file);
%! end_unwind_protect

## Repeated delimiters, ragged rows, and expansion after a complex field.
%!test
%! file = tempname ();
%! unwind_protect
%!   fid = fopen (file, "wb");
%!   fwrite (fid, "1;2\n3i;4;;\n;6;7\r\n;;;");
%!   fclose (fid);
%!   expected = [1, 2, -9, -9; 3i, 4, -9, -9; -9, 6, 7, -9; -9, -9, -9, -9];
%!   assert (dlmread (file, "emptyvalue", -9), expected);
%!   assert (dlmread (file, ";", "emptyvalue", -9), expected);
%! unwind_protect_cleanup
%!   unlink (file);
%! end_unwind_protect

## Leading signs and incomplete exponents
%!test <*68174>
%! file = tempname ();
%! unwind_protect
%!   fid = fopen (file, "wt");
%!   fwrite (fid, ["+1.25,-2.5,+0,-0,+1e2,+,-,+-1,--1,-+1,++1,---1,", ...
%!                 "1e,1e+,1e-,1e+x,1ex,1exp\n"]);
%!   fclose (fid);
%!   x = dlmread (file, ",", "emptyvalue", -99);
%!   assert (x, [1.25, -2.5, 0, 0, 100, -99 * ones(1, 13)]);
%!   assert (signbit (x(3:4)), [false, true]);
%! unwind_protect_cleanup
%!   unlink (file);
%! end_unwind_protect

## An extra e/E after a complete exponent is trailing text
%!test <*68174>
%! file = tempname ();
%! unwind_protect
%!   fid = fopen (file, "wt");
%!   fwrite (fid, ["1e5e5,1e5e,1E5E5,2e3exp,1e51e999I-,", ...
%!                 "1e5e+,1e5e+x,1e5e-,+1e5E,-2E3e\n"]);
%!   fclose (fid);
%!   assert (dlmread (file, ",", "emptyvalue", -99), ...
%!           [1e5, 1e5, 1e5, 2e3, 1e51, 1e5, 1e5, 1e5, 1e5, -2e3]);
%! unwind_protect_cleanup
%!   unlink (file);
%! end_unwind_protect

## Overflow, underflow, and representable subnormals
%!test <*68174>
%! file = tempname ();
%! unwind_protect
%!   fid = fopen (file, "wt");
%!   fwrite (fid, ["1e999,-1e999,+1e309,1e-999,-1e-999,+1e-999,", ...
%!                 "1.7976931348623157e308,5e-324,-5e-324,2e-324\n"]);
%!   fclose (fid);
%!   x = dlmread (file, ",", "emptyvalue", -99);
%!   assert (x, [Inf, -Inf, Inf, 0, 0, 0, realmax, ...
%!               realmin * eps, -realmin * eps, 0]);
%!   assert (signbit (x(4:6)), [false, true, false]);
%! unwind_protect_cleanup
%!   unlink (file);
%! end_unwind_protect

## Out-of-range conversion must stop at the end of the number, not the field
%!test <*68174>
%! file = tempname ();
%! unwind_protect
%!   fid = fopen (file, "wt");
%!   fwrite (fid, "1e999i,-1e999j,1+1e999i,1-1e999j,1+1e-999i\n");
%!   ## Exercise an out-of-range token too long for a small fixed buffer.
%!   fwrite (fid, ["1e", repmat("9", 1, 1024), ",1e-", ...
%!                 repmat("9", 1, 1024), ",3,4,5\n"]);
%!   fclose (fid);
%!   x = dlmread (file, ",", "emptyvalue", -99);
%!   assert (real (x), [0, 0, 1, 1, 1; Inf, 0, 3, 4, 5]);
%!   assert (imag (x), [Inf, -Inf, Inf, -Inf, 0; 0, 0, 0, 0, 0]);
%! unwind_protect_cleanup
%!   unlink (file);
%! end_unwind_protect

## NA is case-insensitive and discards its sign, including in complex fields
%!test <*68174>
%! file = tempname ();
%! unwind_protect
%!   fid = fopen (file, "wt");
%!   fwrite (fid, "NA,na,nA,Na,+NA,-NA,+na,-nA,NA_,NA9\n");
%!   fclose (fid);
%!   x = dlmread (file, ",", "emptyvalue", -99);
%!   assert (isna (x), true (1, 10));
%!   assert (signbit (x), false (1, 10));
%!   fid = fopen (file, "wt");
%!   fwrite (fid, "NAi,-nAj,+naI,1+NAi,2-naJ\n");
%!   fclose (fid);
%!   x = dlmread (file, ",", "emptyvalue", -99);
%!   assert (real (x), [0, 0, 0, 1, 2]);
%!   assert (isna (imag (x)), true (1, 5));
%!   assert (signbit (imag (x)), false (1, 5));
%! unwind_protect_cleanup
%!   unlink (file);
%! end_unwind_protect

## NaN discards its sign and stops before an optional payload
%!test <*68174>
%! file = tempname ();
%! unwind_protect
%!   fid = fopen (file, "wt");
%!   fwrite (fid, "NaN,nan,-nan,+NaN,nAn,nan(123),-NaN(payload)\n");
%!   fclose (fid);
%!   x = dlmread (file, ",", "emptyvalue", -99);
%!   assert (isnan (x), true (1, 7));
%!   assert (isna (x), false (1, 7));
%!   assert (signbit (x), false (1, 7));
%! unwind_protect_cleanup
%!   unlink (file);
%! end_unwind_protect

## Preserve real prefixes with text suffixes and clip a final extra number.
%!test <*68174>
%! file = tempname ();
%! unwind_protect
%!   fid = fopen (file, "wt");
%!   fwrite (fid, "12abc,1.5kg,5%,1e5x,1/2,NaN9,1..2\n");
%!   fclose (fid);
%!   expected = [12, 1.5, 5, 1e5, 1, NaN, 1];
%!   x = dlmread (file, ",", "emptyvalue", -99);
%!   assert (x, expected);
%!   assert (isreal (x));
%!   fid = fopen (file, "wt");
%!   fwrite (fid, "1i,12abc,1.5kg,5%,1e5x,1/2,NaN9,1..2\n");
%!   fclose (fid);
%!   x = dlmread (file, ",", "emptyvalue", -99);
%!   assert (real (x), [0, expected]);
%!   assert (imag (x), [1, zeros(1, 7)]);
%! unwind_protect_cleanup
%!   unlink (file);
%! end_unwind_protect

## Text after a numeric prefix must not shift later fields.
%!test <*68174>
%! file = tempname ();
%! unwind_protect
%!   text = ["1,2,3;1..2..3;23nannan;1+2x;", ...
%!           "1e5e;1+2e3e5;1+2J\n"];
%!   expected = [1, 1, 23, 1, 1e5, 1, 1+2i];
%!   fid = fopen (file, "wt");
%!   fwrite (fid, text);
%!   fclose (fid);
%!   assert (dlmread (file, ";", "emptyvalue", -99), expected);
%!   ## Also exercise prefix retention after conversion to complex storage.
%!   fid = fopen (file, "wt");
%!   fwrite (fid, ["1i;", text]);
%!   fclose (fid);
%!   assert (dlmread (file, ";", "emptyvalue", -99), [1i, expected]);
%! unwind_protect_cleanup
%!   unlink (file);
%! end_unwind_protect

## An imaginary marker commits to that interpretation; trailing text is invalid
%!test <*68174>
%! file = tempname ();
%! unwind_protect
%!   fid = fopen (file, "wt");
%!   fwrite (fid, ["2infi,23Infj,1e5infj,.1e5Infj,2jack,1+2junk,", ...
%!                 "1+2ix,4+4ii,inf1e5i+,Infx,Infinity,-infinity,", ...
%!                 "NaNe,Name,NAinfi,1+2 Jx,1+2Ix\n"]);
%!   fclose (fid);
%!   assert (dlmread (file, ",", "emptyvalue", -99), -99 * ones (1, 17));
%! unwind_protect_cleanup
%!   unlink (file);
%! end_unwind_protect

## Surrounding whitespace is allowed, including after the imaginary unit.
%!test <*68174>
%! file = tempname ();
%! unwind_protect
%!   fid = fopen (file, "wb");
%!   fwrite (fid, "5i\r,99j\t, 4+4i ,4-4J,\v+5I\f\r\n");
%!   fclose (fid);
%!   assert (dlmread (file, ","), [5i, 99i, 4+4i, 4-4i, 5i]);
%! unwind_protect_cleanup
%!   unlink (file);
%! end_unwind_protect

## Each input was read separately in MATLAB R2026b.
%!test
%! file = tempname ();
%! unwind_protect
%!   fields = {"4+4i", "4 +4i", "4+4 i", "4\t-4j", "1 2 i", "1 2", ...
%!             "1..2i", "4+4", " 4+4i "};
%!   expected = [9, 4+4i, 8; 9, 4, 4i; 9, 4, 4; 9, 4, -4i;
%!               9, 1, 2; 9, 1, 2; 9, 1, 0.2i; 9, 4, 4; 9, 4+4i, 8];
%!   for k = 1:numel (fields)
%!     fid = fopen (file, "wb");
%!     fwrite (fid, ["9,", fields{k}, ",8"]);
%!     fclose (fid);
%!     assert (dlmread (file, ","), expected(k,:));
%!     assert (dlmread (file), expected(k,:));
%!   endfor
%!   fid = fopen (file, "wb");
%!   fwrite (fid, "9;4 +4i;8");
%!   fclose (fid);
%!   assert (dlmread (file, ";"), [9, 4, 4i]);
%!   fid = fopen (file, "wb");
%!   fwrite (fid, "9 4 +4i 8");
%!   fclose (fid);
%!   assert (dlmread (file), [9, 4, 4i, 8]);
%! unwind_protect_cleanup
%!   unlink (file);
%! end_unwind_protect

## Only report a malformed extra token when its column is actually read.
%!test
%! file = tempname ();
%! unwind_protect
%!   for field = {"4 + 4i", "4+ 4i", "5 i"}
%!     fid = fopen (file, "wb");
%!     fwrite (fid, ["9,", field{1}, ",8"]);
%!     fclose (fid);
%!     fail ('dlmread (file, ",")', "row 1, field 3");
%!     assert (dlmread (file, ",", "emptyvalue", -9), ...
%!             [9, str2double(field{1}(1)), -9]);
%!   endfor
%! unwind_protect_cleanup
%!   unlink (file);
%! end_unwind_protect

## MATLAB R2026b defers a detached sign until the next column is read.
%!test
%! file = tempname ();
%! unwind_protect
%!   for field = {"4 + 4i", "4+ 4i"}
%!     fid = fopen (file, "wb");
%!     fwrite (fid, field{1});
%!     fclose (fid);
%!     assert (dlmread (file, ","), 4);
%!     fid = fopen (file, "wb");
%!     fwrite (fid, [field{1}, ",8"]);
%!     fclose (fid);
%!     fail ('dlmread (file, ",")', "row 1, field 2");
%!   endfor
%! unwind_protect_cleanup
%!   unlink (file);
%! end_unwind_protect

## MATLAB R2026b counts output rows after the initial row offset.
%!test
%! file = tempname ();
%! unwind_protect
%!   fid = fopen (file, "wb");
%!   fwrite (fid, "1,2,3\n\n\n9,5 i,8");
%!   fclose (fid);
%!   fail ('dlmread (file, ",")', "row 2, field 3");
%!   fid = fopen (file, "wb");
%!   fwrite (fid, "9,4 +4i,8\n9,5 i,8\n1,2,3");
%!   fclose (fid);
%!   fail ('dlmread (file, ",")', "row 3, field 3");
%!   fid = fopen (file, "wb");
%!   fwrite (fid, "a,b,c\n9,5 i,8");
%!   fclose (fid);
%!   fail ('dlmread (file, ",", [1 0 1 2])', "row 1, field 3");
%! unwind_protect_cleanup
%!   unlink (file);
%! end_unwind_protect

## MATLAB R2026b uses the widest line and limits output to the line count.
%!test
%! file = tempname ();
%! unwind_protect
%!   cases = {
%!     "9,4 +4i,8\n1,2,3",   [9 4 4i; 8 0 0]
%!     "1,2,3\n9,4 +4i,8",   [1 2 3; 9 4 4i]
%!     "1,2,3,4\n9,4 +4i,8", [1 2 3 4; 9 4 4i 8]
%!     "9,4 +4i,8\n1,2,3,4", [9 4 4i 8; 1 2 3 4]
%!     "9,4 +4i,8,",         [9 4 4i 8]
%!     "9,5 i",              [9 5]
%!   };
%!   for k = 1:rows (cases)
%!     fid = fopen (file, "wb");
%!     fwrite (fid, cases{k,1});
%!     fclose (fid);
%!     assert (dlmread (file, ","), cases{k,2});
%!     assert (dlmread (file), cases{k,2});
%!     fid = fopen (file, "rb");
%!     x = dlmread (fid, ",");
%!     fclose (fid);
%!     assert (x, cases{k,2});
%!   endfor
%!   fid = fopen (file, "wb");
%!   fwrite (fid, "9,1 2 i,8,7");
%!   fclose (fid);
%!   fail ('dlmread (file, ",")', "row 1, field 4");
%! unwind_protect_cleanup
%!   unlink (file);
%! end_unwind_protect

## MATLAB R2026b returned [4, 4i] for B1..C1 and [0 1 0 2].
## 9,5 i,8 gave a field 3 error even for one- and two-column ranges.
%!test
%! file = tempname ();
%! unwind_protect
%!   fid = fopen (file, "wb");
%!   fwrite (fid, "9,4 +4i,8");
%!   fclose (fid);
%!   assert (dlmread (file, ",", "B1..C1"), [4, 4i]);
%!   assert (dlmread (file, ",", [0 1 0 2]), [4, 4i]);
%!   fid = fopen (file, "wb");
%!   fwrite (fid, "9,5 i,8");
%!   fclose (fid);
%!   fail ('dlmread (file, ",", [0 0 0 0])', "row 1, field 3");
%!   fail ('dlmread (file, ",", "A1..A1")', "row 1, field 3");
%!   fail ('dlmread (file, ",", [0 0 0 1])', "row 1, field 3");
%!   fail ('dlmread (file, ",", "A1..B1")', "row 1, field 3");
%! unwind_protect_cleanup
%!   unlink (file);
%! end_unwind_protect

## Octave's colon ranges are aliases for double-dot ranges.
%!test
%! file = tempname ();
%! unwind_protect
%!   cases = {
%!     "9,4 +4i,8",        [4, 4i]
%!     "9,4+4i,8",         [4+4i, 8]
%!     "9,4,8",            [4, 8]
%!     "9,4 +4i,8\n",      [4, 4i]
%!     "9,4 +4i,8\n1,2,3", [4, 4i]
%!   };
%!   for k = 1:rows (cases)
%!     fid = fopen (file, "wb");
%!     fwrite (fid, cases{k,1});
%!     fclose (fid);
%!     assert (dlmread (file, ",", "B1:C1"), cases{k,2});
%!     assert (dlmread (file, ",", "B1..C1"), cases{k,2});
%!     assert (dlmread (file, ",", "A1:C1"), [9, cases{k,2}]);
%!   endfor
%!   for text = {"9,5 i,8", "9,5 i,8\n"}
%!     fid = fopen (file, "wb");
%!     fwrite (fid, text{1});
%!     fclose (fid);
%!     fail ('dlmread (file, ",", "A1:B1")', "row 1, field 3");
%!   endfor
%! unwind_protect_cleanup
%!   unlink (file);
%! end_unwind_protect

## A failed read must leave a file ID after the rows read during look-ahead.
%!test
%! file = tempname ();
%! unwind_protect
%!   fid = fopen (file, "wb");
%!   fwrite (fid, "9,5 i,8\n1,2,3\n4,5,6\n");
%!   fclose (fid);
%!   fid = fopen (file, "rb");
%!   unwind_protect
%!     fail ('dlmread (fid, ",", [0 0 1 2])', "row 1, field 3");
%!     assert (fgetl (fid), "4,5,6");
%!   unwind_protect_cleanup
%!     fclose (fid);
%!   end_unwind_protect
%! unwind_protect_cleanup
%!   unlink (file);
%! end_unwind_protect

## Leave ordinary short rows padded, even when another line wraps.
%!test
%! file = tempname ();
%! unwind_protect
%!   fid = fopen (file, "wb");
%!   fwrite (fid, "1,2\r\n9,4 +4i,8\r\n\r\n3,4,5\r\n6,7,8");
%!   fclose (fid);
%!   expected = [1 2 -9; 9 4 4i; 8 -9 -9; 3 4 5];
%!   assert (dlmread (file, ",", "emptyvalue", -9), expected);
%!   fid = fopen (file, "rb");
%!   x = dlmread (fid, ",", [0 0 2 2], "emptyvalue", -9);
%!   tail = fgetl (fid);
%!   fclose (fid);
%!   assert (x, expected(1:3,:));
%!   assert (tail, "6,7,8");
%! unwind_protect_cleanup
%!   unlink (file);
%! end_unwind_protect

*/

OCTAVE_END_NAMESPACE(octave)
