////////////////////////////////////////////////////////////////////////
//
// Copyright (C) 2017-2026 The Octave Project Developers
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

#if ! defined (octave_gui_preferences_cs_h)
#define octave_gui_preferences_cs_h 1

#include <array>
#include <string_view>

#include "gui-preferences.h"

// Console preferences

extern gui_pref cs_font;

extern gui_pref cs_font_size;

inline constexpr std::array<std::string_view, 3> cs_cursor_types =
{
  "ibeam",
  "block",
  "underline"
};

extern gui_pref cs_cursor;

extern gui_pref cs_cursor_blinking;

extern gui_pref cs_cursor_use_fgcol;

extern gui_pref cs_hist_buffer;

extern gui_pref cs_color_mode;

const unsigned int cs_colors_count = 4;

extern gui_pref cs_colors[];

const QStringList
cs_color_names =
{
  QT_TRANSLATE_NOOP ("octave::settings_dialog", "Foreground"),
  QT_TRANSLATE_NOOP ("octave::settings_dialog", "Background"),
  QT_TRANSLATE_NOOP ("octave::settings_dialog", "Selection"),
  QT_TRANSLATE_NOOP ("octave::settings_dialog", "Cursor")
};

extern gui_pref cs_focus_cmd;

extern gui_pref cs_dbg_location;

extern gui_pref cs_wrap_lines;

// Text colors specific to the QScintilla command window.  An unset
// preference follows the current foreground and background.
enum cs_text_color
{
  cs_input, cs_output, cs_prompt, cs_error, cs_text_colors_count
};

extern gui_pref cs_text_colors[2][cs_text_colors_count];

const QStringList cs_text_color_names =
{
  QT_TRANSLATE_NOOP ("octave::settings_dialog", "Command input"),
  QT_TRANSLATE_NOOP ("octave::settings_dialog", "Output"),
  QT_TRANSLATE_NOOP ("octave::settings_dialog", "Prompt"),
  QT_TRANSLATE_NOOP ("octave::settings_dialog", "Error")
};

extern QColor cs_default_text_color (cs_text_color role, const QColor& fg,
                                     const QColor& bg);

#endif
