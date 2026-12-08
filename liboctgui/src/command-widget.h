////////////////////////////////////////////////////////////////////////
//
// Copyright (C) 2021-2026 The Octave Project Developers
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

#if ! defined (octave_command_widget_h)
#define octave_command_widget_h 1

#include <QByteArray>
#include <QFileSystemWatcher>
#include <QWidget>
#include <Qsci/qsciscintilla.h>
#include <QShortcut>
#include <QTemporaryFile>
#include <QtGlobal>

#include <map>
#include <optional>
#include <string>

#include "find-widget.h"
#include "gui-preferences-sc.h"
#include "console-lexer.h"

// FIXME: We need the following header for the fcn_callback and
// meth_callback typedefs.  Maybe it would be better to declare those in
// a separate file because inclding "event-manager.h" pulls in a lot of
// other unnecessary declarations.
#include "event-manager.h"

class QsciScintilla;

OCTAVE_BEGIN_NAMESPACE(octave)

class command_widget;
class qt_interpreter_events;

class console : public QsciScintilla
{
  Q_OBJECT

public:

  console (command_widget *p);

  void set_scrollback_lines (int lines);

  void append_string (const QString& string, int style = console_lexer::Default);
  void append_output_string (const QString& string,
                             int style = console_lexer::Default);

  void clear_command_window ();

Q_SIGNALS:

  void finished_input_from_terminal_signal (const QString& input);

  void interpreter_event (const fcn_callback& fcn);
  void interpreter_event (const meth_callback& meth);

public Q_SLOTS:

  void cursor_position_changed (int line, int col);

  void text_changed ();

  void move_cursor_to_end ();

  void new_command_line (const QString& command = QString ());

  void execute_command (const QString& command);

  void get_input_from_terminal (const QString& prompt);
  void finish_input_from_terminal ();

  void find_incremental (const QString&);

  void find (const QString&, bool);

protected:

  void keyPressEvent (QKeyEvent *e);

private:

  void trim_scrollback ();
  void accept_command_line ();

  int m_command_position;
  int m_cursor_position;
  bool m_text_changed;
  command_widget *m_command_widget;
  QString m_last_key_string;
  int m_scrollback_lines;
  bool m_find_result_available;
  bool m_find_direction;
  QString m_last_find_inc_result;
  bool m_process_command;
  QString m_input_prompt;
};

class command_widget : public QWidget
{
  Q_OBJECT

public:

  command_widget (QWidget *p);

  void start_listening (qt_interpreter_events& events);

  console * get_console ( ) { return m_console; };

  void init_command_prompt ();

  QString prompt ();

Q_SIGNALS:

  void clear_line_edit ();

  void interpreter_pause ();
  void interpreter_resume ();
  void interpreter_stop ();

  void update_prompt_signal (const QString& prompt);
  void new_command_line_signal (const QString& command = QString ());

  void interpreter_event (const fcn_callback& fcn);
  void interpreter_event (const meth_callback& meth);

public Q_SLOTS:

  void process_redirected_streams (const QByteArray& bytes, int fd);

  void process_input_line (const QString& input_line);

  void clear_command_window ();

  void update_prompt (const QString& prompt);

  void insert_interpreter_output (const QByteArray& bytes, int style);

  void notice_settings ();

private Q_SLOTS:

  void discard_pending_output ();

private:

  struct output_parser_state
  {
    QByteArray pending_bytes;
    // Second byte of an unfinished OSC, DCS, SOS, PM or APC, or NUL.
    char string_introducer = '\0';
  };

  void append_output_bytes (const QByteArray& bytes, int style,
                           output_parser_state& state);

  bool m_incomplete_parse;
  QString m_prompt;
  console *m_console;
  find_widget *m_find_widget;
  QShortcut *m_find_shortcut;

  std::map<int, output_parser_state> m_redirected_parser_states;
  std::map<int, output_parser_state> m_interpreter_parser_states;
};

OCTAVE_END_NAMESPACE(octave)

#endif
