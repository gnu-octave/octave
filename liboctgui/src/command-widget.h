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
#include <QInputMethodEvent>
#include <QSize>
#include <QStringList>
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
class QContextMenuEvent;
class QEvent;
class QMouseEvent;

OCTAVE_BEGIN_NAMESPACE(octave)

class command_widget;
class qt_interpreter_events;

class console : public QsciScintilla
{
  Q_OBJECT

public:

  console (command_widget *p);

  ~console ();

  void set_scrollback_lines (int lines);

  void set_wrap_lines (bool wrap);

  void append_string (const QString& string, int style = console_lexer::Default);
  void append_output_string (const QString& string,
                             int style = console_lexer::Default);

  void clear_command_window ();

Q_SIGNALS:

  void finished_input_from_terminal_signal (const QString& input);
  void set_screen_size_signal (int rows, int cols);

  // Queue console input through qt_interpreter_events.
  void readline_post_key_signal (int key);
  void readline_post_text_signal (const QString& text);
  void readline_edit_range_signal (const QString& line, int start, int length);
  void readline_insert_text_signal (const QString& text, int from = 0,
                                    int length = 0);
  void readline_end_finished_signal ();

  // Ctrl-C while a command is executing -- forwarded to
  // base_qobject::interpreter_interrupt so the interpreter can
  // unwind out of long-running output (rand(1000) etc.).
  void interrupt_signal ();

  void interpreter_event (const fcn_callback& fcn);
  void interpreter_event (const meth_callback& meth);

public Q_SLOTS:

  void init_terminal_size ();
  void update_terminal_size ();
  void cursor_position_changed (int line, int col);

  void text_changed ();

  void move_cursor_to_end ();

  void cutClipboard ();
  void copyClipboard ();
  void pasteClipboard ();
  void interrupt ();

  // Finish resetting composed text before the input queue is cleared.
  void reset_input_method ();

  void get_input_from_terminal (const QString& prompt);
  void finish_input_from_terminal ();

  // Display the interpreter's Readline session.
  void readline_begin (const QString& prompt);
  void readline_cursor_moved (int point);
  void readline_redisplay (const QString& prompt, const QString& line,
                           int point);
  void readline_display_matches (const QStringList& matches, int cols,
                                 bool horizontal);
  void readline_end (const QString& final_line, bool interrupted);

  void find_incremental (const QString&);

  void find (const QString&, bool);

protected:

  bool event (QEvent *e) override;
  void resizeEvent (QResizeEvent *e) override;
  bool focusNextPrevChild (bool next) override;
  void keyPressEvent (QKeyEvent *e) override;
  void inputMethodEvent (QInputMethodEvent *e) override;
  QVariant inputMethodQuery (Qt::InputMethodQuery query) const override;
  void contextMenuEvent (QContextMenuEvent *e) override;
  void mousePressEvent (QMouseEvent *e) override;
  void mouseReleaseEvent (QMouseEvent *e) override;

private:

  void trim_scrollback ();
  bool in_readline_input (int pos) const;
  void move_readline_cursor (int pos);
  bool can_cut_selection () const;
  void begin_internal_edit ();
  void end_internal_edit ();
  void delete_text_range (int start_pos, int end_pos);
  int translate_key_event (QKeyEvent *e);
  void post_readline_delete ();
  void post_readline_paste_text (const QString& text);

  void replace_readline_display (const QString& prompt,
                                 const QString& line, int point);
  void remove_readline_display ();

  QSize m_last_terminal_size;
  double m_cell_width;
  int m_command_position;
  int m_cursor_position;
  bool m_text_changed;
  int m_scrollback_lines;
  bool m_find_result_available;
  bool m_find_direction;
  QString m_last_find_inc_result;
  bool m_readline_active;
  bool m_first_readline_prompt;
  int m_readline_position;
  QString m_readline_session_prompt;
  QString m_readline_prompt;
  QString m_readline_line;
  int m_readline_point;

  // An interrupted prompt leaves its line open, as in a terminal.  The
  // REPL's interrupt handler, other output, or the next prompt ends it.
  bool m_interrupted_line_open;

  std::optional<QInputMethodEvent> m_preedit;
  int m_internal_edit_depth;
};

class command_widget : public QWidget
{
  Q_OBJECT

public:

  command_widget (QWidget *p);

  void start_listening (qt_interpreter_events& events);

  console * get_console ( ) { return m_console; };

  void readline_begin (const QString& prompt);
  void init_command_prompt ();

  QString prompt ();

Q_SIGNALS:

  void clear_line_edit ();

  void interpreter_pause ();
  void interpreter_resume ();
  void interpreter_stop ();

  void update_prompt_signal (const QString& prompt);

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
