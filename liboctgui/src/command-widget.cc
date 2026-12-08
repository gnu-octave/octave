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

#if defined (HAVE_CONFIG_H)
#  include "config.h"
#endif

#if defined (HAVE_QSCINTILLA)

#include <algorithm>
#include <array>
#include <string>
#include <string_view>

#include <QByteArray>
#include <QDir>
#include <QGroupBox>
#include <QHBoxLayout>
#include <QLabel>
#include <QLineEdit>
#include <QMessageBox>
#include <QPushButton>
#include <QTextEdit>
#include <QTextBlock>
#include <QVBoxLayout>

#include "Qsci/qscistyle.h"
#include "Qsci/qscistyledtext.h"
#include <Qsci/qscilexeroctave.h>

#include "unistd-wrappers.h"

#include "command-widget.h"
#include "self-listener.h"
#include "qt-interpreter-events.h"

#include "cmd-edit.h"
#include "event-manager.h"
#include "gui-preferences-cs.h"
#include "gui-preferences-global.h"
#include "gui-settings.h"
#include "gui-utils.h"
#include "input.h"
#include "interpreter.h"
#include "oct-env.h"
#include "version.h"

OCTAVE_BEGIN_NAMESPACE(octave)

static const int stdout_fileno = octave_stdout_fileno ();
static const int stderr_fileno = octave_stderr_fileno ();

static constexpr int max_escape_bytes = 4096;

static constexpr std::array<std::string_view, 4> terminal_clear_sequences
  = {"\033[H\033[2J", "\033[2J\033[H", "\033[H\033[J", "\033[2J"};

static int
terminal_clear_sequence_length (std::string_view bytes)
{
  for (std::string_view seq : terminal_clear_sequences)
    if (bytes.starts_with (seq))
      return static_cast<int> (seq.size ());

  return 0;
}

// A two-escape clear such as "\033[H\033[J" may span two reads.  Keep
// its strict prefix until the next chunk arrives so the leading "\033[H"
// is not consumed as a complete cursor movement.

static bool
terminal_is_clear_sequence_prefix (std::string_view bytes)
{
  return std::ranges::any_of
    (terminal_clear_sequences, [bytes] (std::string_view seq)
     {
       return bytes.size () < seq.size () && seq.starts_with (bytes);
     });
}

// OSC, DCS, SOS, PM and APC can span arbitrarily many reads.  Consume
// their payload up to BEL, CAN, SUB or ST (ESC followed by backslash).
// A missing terminator must not hide all later output, so any other
// escape also ends the payload, and so does a newline except in a DCS,
// which can have more than one line.  Leave both for the text scanner.
static std::optional<std::size_t>
terminal_string_end (std::string_view bytes, char introducer)
{
  std::size_t i = bytes.find_first_of (introducer == 'P'
                                       ? "\a\030\032\033"
                                       : "\a\030\032\033\n");

  // An ESC at the end may be the first byte of ST.
  if (i == std::string_view::npos
      || (bytes[i] == '\033' && i + 1 == bytes.size ()))
    return std::nullopt;

  if (bytes[i] == '\033')
    return bytes[i + 1] == '\\' ? i + 2 : i;

  return bytes[i] == '\n' ? i : i + 1;
}

// Scan a simple escape or CSI.  Leave an invalid continuation
// for the text scanner, including a newline or the start of another escape.
static std::optional<std::size_t>
terminal_escape_length (std::string_view bytes)
{
  auto seq = bytes.substr (0, max_escape_bytes);
  bool csi = seq.starts_with ("\033[");
  std::size_t i = 1;

  if (csi)
    {
      i = 2;
      while (i < seq.size () && seq[i] >= '0' && seq[i] <= '?')
        i++;
    }

  while (i < seq.size () && seq[i] >= ' ' && seq[i] <= '/')
    i++;

  if (i < seq.size ())
    {
      if (seq[i] >= (csi ? '@' : '0') && seq[i] <= '~')
        return i + 1;

      return i;
    }

  if (seq.size () < max_escape_bytes)
    return std::nullopt;

  // An overlong CSI or simple escape may just be ordinary output.
  // Resume at its payload so the printable bytes are still displayed.
  return csi ? 2 : 1;
}

// Console output arrives in blocks of limited size (see output_block_size
// in qt-interpreter-events.cc), so a multi-byte UTF-8 character can be
// split across two blocks.  Return the number of trailing bytes that form an
// incomplete (truncated) UTF-8 sequence so the caller can hold them back
// and prepend them to the next chunk; otherwise QString::fromUtf8 would
// turn the split character into replacement glyphs.  Returns 0 when the
// buffer already ends on a character boundary or ends with bytes we
// can't interpret (let fromUtf8 substitute in that case).
static int
terminal_incomplete_utf8_tail_length (const QByteArray& bytes)
{
  int n = bytes.size ();

  // Walk back over up to three trailing continuation bytes (10xxxxxx).
  int cont = 0;
  while (cont < 3 && cont < n
         && (static_cast<unsigned char> (bytes[n - 1 - cont]) & 0xc0) == 0x80)
    cont++;

  int lead_pos = n - 1 - cont;
  if (lead_pos < 0)
    return 0;  // nothing but continuation bytes: malformed, don't hold

  unsigned char lead = static_cast<unsigned char> (bytes[lead_pos]);

  int expected;
  if ((lead & 0x80) == 0x00)
    expected = 1;             // ASCII -- already complete
  else if ((lead & 0xe0) == 0xc0)
    expected = 2;
  else if ((lead & 0xf0) == 0xe0)
    expected = 3;
  else if ((lead & 0xf8) == 0xf0)
    expected = 4;
  else
    return 0;                 // not a valid lead byte; don't hold

  int have = cont + 1;        // lead byte plus its trailing continuations
  return have < expected ? have : 0;
}

command_widget::command_widget (QWidget *p)
  : QWidget (p), m_incomplete_parse (false),
    m_prompt (QString ()),
    m_console (new console (this)),
    m_find_widget (new find_widget (false, this)),
    m_find_shortcut (new QShortcut (this)),
    m_redirected_parser_states (),
    m_interpreter_parser_states ()
{
  QPushButton *pause_button = new QPushButton (tr("Pause"), this);
  QPushButton *stop_button = new QPushButton (tr("Stop"), this);
  QPushButton *resume_button = new QPushButton (tr("Continue"), this);

  connect (m_find_widget, &find_widget::find_signal,
           m_console, &console::find);
  connect (m_find_widget, &find_widget::find_incremental_signal,
           m_console, &console::find_incremental);

  QWidget *input_widget = new QWidget;
  QHBoxLayout *input_layout = new QHBoxLayout;
  input_layout->addWidget (pause_button);
  input_layout->addWidget (stop_button);
  input_layout->addWidget (resume_button);
  input_layout->addStretch ();
  input_layout->addWidget (m_find_widget);
  input_layout->setContentsMargins (0, 0, 0, 0);
  input_widget->setLayout (input_layout);
  input_widget->setContentsMargins (0, 0, 0, 0);

  QVBoxLayout *main_layout = new QVBoxLayout ();
  main_layout->addWidget (m_console);
  main_layout->addWidget (input_widget);
  main_layout->setSpacing (0);
  main_layout->setContentsMargins (2, 2, 2, 0);

  setLayout (main_layout);

  setFocusProxy (m_console);

  connect (pause_button, &QPushButton::clicked,
           this, &command_widget::interpreter_pause);

  connect (resume_button, &QPushButton::clicked,
           this, &command_widget::interpreter_resume);

  connect (stop_button, &QPushButton::clicked,
           this, &command_widget::discard_pending_output);
  connect (stop_button, &QPushButton::clicked,
           this, &command_widget::interpreter_stop);

  connect (this, &command_widget::update_prompt_signal,
           this, &command_widget::update_prompt);

  connect (m_console, qOverload<const fcn_callback&> (&console::interpreter_event),
           this, qOverload<const fcn_callback&> (&command_widget::interpreter_event));

  connect (m_console, qOverload<const meth_callback&> (&console::interpreter_event),
           this, qOverload<const meth_callback&> (&command_widget::interpreter_event));

  m_find_shortcut->setContext (Qt::WidgetWithChildrenShortcut);
  connect (m_find_shortcut, &QShortcut::activated,
           m_find_widget, &find_widget::activate_find);

  insert_interpreter_output (
    QByteArray::fromStdString (octave_startup_message () + "\n"),
    console_lexer::Default);
}

void
command_widget::start_listening (qt_interpreter_events& events)
{
  auto *listener = new self_listener ({stdout_fileno, stderr_fileno},
                                      tr ("Command Widget"), this);
  connect (&events, &qt_interpreter_events::redirected_output_signal,
           this, &command_widget::process_redirected_streams);
  events.listen_for_output (*listener);
  listener->start ();
}

void
command_widget::process_redirected_streams (const QByteArray& bytes, int fd)
{
  int style = (fd == stderr_fileno
               ? console_lexer::Error : console_lexer::Default);
  append_output_bytes (bytes, style, m_redirected_parser_states[fd]);
}

void
command_widget::discard_pending_output ()
{
  // Redirected bytes remain in the pipe or FIFO across a clear or interrupt.
  // Preserve a partial UTF-8 character, but cancel unfinished escape sequences.
  for (auto& [fd, state] : m_redirected_parser_states)
    {
      state.string_introducer = '\0';
      if (state.pending_bytes.startsWith ('\033'))
        state.pending_bytes.clear ();
    }
  m_interpreter_parser_states.clear ();
}

void
command_widget::append_output_bytes (const QByteArray& bytes_arg, int style,
                                     output_parser_state& state)
{
  if (bytes_arg.isEmpty ())
    return;

  const QByteArray bytes = state.pending_bytes + bytes_arg;
  state.pending_bytes.clear ();
  std::string_view view (bytes.constData (),
                         static_cast<std::size_t> (bytes.size ()));

  QString visible;
  qsizetype start = 0;
  qsizetype i = 0;

  while (i < bytes.size ())
    {
      if (state.string_introducer)
        {
          auto end = terminal_string_end (view.substr (i),
                                          state.string_introducer);
          if (! end)
            {
              // Keep only a possible first byte of ST across reads.
              if (bytes.endsWith ('\033'))
                state.pending_bytes = "\033";
              start = bytes.size ();
              break;
            }

          i += *end;
          start = i;
          state.string_introducer = '\0';
        }
      else if (bytes.at (i) == '\033')
        {
          if (i > start)
            visible.append (QString::fromUtf8 (bytes.constData () + start, i - start));

          std::string_view suffix = view.substr (i);
          if (suffix.size () >= 2
              && std::string_view ("]PX^_").find (suffix[1])
                 != std::string_view::npos)
            {
              state.string_introducer = suffix[1];
              i += 2;
              start = i;
              continue;
            }

          if (int clear_len = terminal_clear_sequence_length (suffix))
            {
              visible.clear ();
              m_console->clear_command_window ();
              i += clear_len;
              start = i;
              continue;
            }

          auto esc_len = terminal_escape_length (suffix);

          // A complete CSI may also be the first half of a split clear.
          if (! esc_len || terminal_is_clear_sequence_prefix (suffix))
            {
              state.pending_bytes = bytes.mid (i);
              start = bytes.size ();
              break;
            }

          i += *esc_len;
          start = i;
        }
      else
        {
          if (bytes.at (i) == '\a')
            {
              if (i > start)
                visible.append (QString::fromUtf8 (bytes.constData () + start, i - start));

              i++;
              start = i;
            }
          else
            i++;
        }
    }

  if (start < bytes.size ())
    {
      QByteArray tail = bytes.mid (start);

      // Hold back a UTF-8 character truncated by the read boundary; it is
      // prepended to the next chunk above.  Intermediate runs end at an
      // ASCII control byte (ESC/BEL/clear) so only this final run, cut by
      // the buffer end, can split a multi-byte character.
      int hold = terminal_incomplete_utf8_tail_length (tail);
      if (hold > 0)
        {
          state.pending_bytes = tail.right (hold);
          tail.chop (hold);
        }

      visible.append (QString::fromUtf8 (tail));
    }

  if (! visible.isEmpty ())
    m_console->append_output_string (visible, style);
}

void
command_widget::init_command_prompt ()
{
  // The interpreter_event callback function below emits a signal.
  // Because we don't control when that happens, use a guarded pointer
  // so that the callback can abort if this object is no longer valid.

  QPointer<command_widget> this_cw (this);

  Q_EMIT interpreter_event
  ([this, this_cw] (interpreter& interp)
  {
    // INTERPRETER THREAD

    // We can skip the entire callback function because it does not
    // make any changes to the interpreter state.

    if (this_cw.isNull ())
      return;

    std::string prompt = interp.PS1 ();
    std::string decoded_prompt
      = command_editor::decode_prompt_string (prompt);

    Q_EMIT update_prompt_signal (QString::fromStdString (decoded_prompt));

    Q_EMIT new_command_line_signal ();
  });
}

void
command_widget::update_prompt (const QString& prompt)
{
  m_prompt = prompt;
}

QString
command_widget::prompt ()
{
  return m_prompt;
}

void
command_widget::insert_interpreter_output (const QByteArray& bytes, int style)
{
  append_output_bytes (bytes, style, m_interpreter_parser_states[style]);
}

void
command_widget::process_input_line (const QString& input_line)
{
  // The interpreter_event callback function below emits a signal.
  // Because we don't control when that happens, use a guarded pointer
  // so that the callback can abort if this object is no longer valid.

  QPointer<command_widget> this_cw (this);

  Q_EMIT interpreter_event
  ([this, this_cw, input_line] (interpreter& interp)
  {
    // INTERPRETER THREAD

    // If THIS_CW is no longer valid, we still want to parse and
    // execute INPUT_LINE but we can't emit the signals associated
    // with THIS_CW.

    interp.parse_and_execute (input_line.toStdString (),
                              m_incomplete_parse);

    if (this_cw.isNull ())
      return;

    std::string prompt
      = m_incomplete_parse ? interp.PS2 () : interp.PS1 ();

    std::string decoded_prompt
      = command_editor::decode_prompt_string (prompt);

    Q_EMIT update_prompt_signal (QString::fromStdString (decoded_prompt));

    Q_EMIT new_command_line_signal ();
  });

}

void
command_widget::clear_command_window ()
{
  discard_pending_output ();
  m_console->clear_command_window ();
}

void
command_widget::notice_settings ()
{
  gui_settings settings;

  m_console->set_scrollback_lines (settings.int_value (cs_hist_buffer));

  // Set terminal font:
  QFont term_font = QFont ();
  term_font.setStyleHint (QFont::TypeWriter);
  QString default_font = settings.string_value (global_mono_font);
  term_font.setFamily
    (settings.value (cs_font.settings_key (), default_font).toString ());
  term_font.setPointSize
    (settings.int_value (cs_font_size));

  QsciLexer *lexer = m_console->lexer ();
  lexer->setFont (term_font);

  // Colors
  int mode = settings.int_value (cs_color_mode);
  QColor fgc = settings.color_value (cs_colors[0], mode);
  QColor bgc = settings.color_value (cs_colors[1], mode);
  QColor caret = settings.color_value (cs_colors[3], mode);

  lexer->setColor (fgc, console_lexer::Default);
  lexer->setColor (interpolate_color (fgc, bgc,
                                      cs_prompt_interp[0], cs_prompt_interp[1]),
                   console_lexer::Prompt);
  lexer->setColor (interpolate_color (cs_error_color, fgc,
                                      cs_error_interp[0], cs_error_interp[1]),
                   console_lexer::Error);
  lexer->setPaper (bgc);
  m_console->setCaretForegroundColor (caret);

  settings.shortcut (m_find_shortcut, sc_edit_edit_find_replace);

  m_find_widget->notice_settings ();
}

// The console itself using QScintilla.
// This implementation is partly based on the basic concept of
// "qpconsole" as proposed by user "DerManu" in the Qt-forum thread
// https://forum.qt.io/topic/28765/command-terminal-using-qtextedit

console::console (command_widget *p)
  : QsciScintilla (p),
    m_command_position (-1),
    m_cursor_position (0),
    m_text_changed (false),
    m_command_widget (p),
    m_last_key_string (QString ()),
    m_scrollback_lines (gui_settings ().int_value (cs_hist_buffer)),
    m_find_result_available (false),
    m_find_direction (false),
    m_last_find_inc_result (QString ()),
    m_process_command (true)
{
  setMargins (0);
  setWrapMode (QsciScintilla::WrapWord);

  // The following three signal-slot connections must use the old syntax or
  // they would fail to connect on Windows with warnings like this:
  // qt.core.qobject.connect: QObject::connect: signal not found in octave::console

  connect (this, SIGNAL (cursorPositionChanged (int, int)),
           this, SLOT (cursor_position_changed (int, int)));

  connect (this, SIGNAL (textChanged ()),
           this, SLOT (text_changed ()));

  connect (this, SIGNAL (modificationAttempted ()),
           this, SLOT (move_cursor_to_end ()));

  console_lexer *lexer = new console_lexer ();
  setLexer (lexer);
}

void
console::clear_command_window ()
{
  setReadOnly (false);
  setText (QString ());
  setCursorPosition (0, 0);

  m_command_position = 0;
  m_cursor_position = 0;
  m_text_changed = false;
}

// Prepare a new command line with the current prompt
void
console::new_command_line (const QString& command)
{
  if (! text (lines () -1).isEmpty ())
    append ("\n");

  append_string (m_command_widget->prompt (), console_lexer::Prompt);

  int line, index;
  getCursorPosition (&line, &index);
  m_command_position = positionFromLineIndex (line, index);

  append_string (command);
}

// Accept the current command line (or block)
void
console::accept_command_line ()
{
  QString input_line = text (lines () - 1);

  if (input_line.startsWith (m_command_widget->prompt ()))
    input_line.remove (0, m_command_widget->prompt ().length ());

  input_line = input_line.trimmed ();

  append_string ("\n");

  if (input_line.isEmpty ())
    new_command_line ();
  else
    m_command_widget->process_input_line (input_line);
}

// Execute a command
void
console::execute_command (const QString& command)
{
  if (command.trimmed ().isEmpty ())
    return;

  new_command_line (command);
  accept_command_line ();
}

// Get user input from command line
void
console::get_input_from_terminal (const QString& prompt)
{
  m_process_command = false;
  m_input_prompt = prompt;

  if (! text (lines () - 1).isEmpty ())
    append ("\n");

  append_string (prompt);
}

void
console::finish_input_from_terminal ()
{
  QString input_line = text (lines () - 1);

  if (input_line.startsWith (m_input_prompt))
    input_line.remove (0, m_input_prompt.length ());

  append_string ("\n");

  m_process_command = true;

  Q_EMIT finished_input_from_terminal_signal (input_line);
}

// Append a string and update the cursor position
void
console::append_string (const QString& string, int style)
{
  setReadOnly (false);

  const QByteArray utf8 = string.toUtf8 ();
  int start = length ();
  SendScintilla (SCI_APPENDTEXT, utf8.size (), utf8.constData ());
  SendScintilla (SCI_STARTSTYLING, start);
  SendScintilla (SCI_SETSTYLING, length () - start, style);
  SendScintilla (SCI_GOTOPOS, length ());
}

void
console::set_scrollback_lines (int lines)
{
  m_scrollback_lines = lines;
  trim_scrollback ();
}

void
console::trim_scrollback ()
{
  // Keep the visible screen in addition to the configured history. A
  // stream without newlines also needs a byte limit.
  int end = length ();
  if (end <= 0)
    return;

  int last = SendScintilla (SCI_LINEFROMPOSITION, end);
  int screen = std::max (1L, SendScintilla (SCI_LINESONSCREEN));
  int excess = std::max (0, last - screen) - std::max (0, m_scrollback_lines);
  int cut = excess > 0 ? SendScintilla (SCI_POSITIONFROMLINE, excess) : 0;
  constexpr int max_bytes = 1024 * 1024;
  if (end - cut > max_bytes)
    {
      // Step to a UTF-8 boundary even if the first retained line itself
      // is longer than the budget.
      cut = SendScintilla (SCI_POSITIONAFTER, end - max_bytes);
    }

  if (cut > 0)
    {
      bool read_only = isReadOnly ();
      setReadOnly (false);
      SendScintilla (SCI_DELETERANGE, 0, cut);
      // Undo must not keep, or restore, the discarded output.
      SendScintilla (SCI_EMPTYUNDOBUFFER);
      setReadOnly (read_only);
      m_command_position = std::max (0, m_command_position - cut);
    }
}

void
console::append_output_string (const QString& string, int style)
{
  append_string (string, style);
  trim_scrollback ();
}

// Cursor position changed: Are we in the command line or not?
void
console::cursor_position_changed (int line, int col)
{
  m_cursor_position = positionFromLineIndex (line, col);
  if (m_cursor_position < m_command_position)
    {
      // We are in the read only area
      if (m_text_changed && (m_cursor_position == m_command_position - 1))
        {
          setReadOnly (false);
          insert (m_command_widget->prompt ().right (1)); // And here we have tried to remove the prompt by Backspace
          setCursorPosition (line+1, col);
        }
      setReadOnly (true);
    }
  else
    setReadOnly (false);  // Writable area

  m_text_changed = false;
}

// User attempted to type on read only mode: move cursor at end and allow
// editing
void
console::move_cursor_to_end ()
{
  if ((! m_last_key_string.isEmpty ()) && (m_last_key_string.at (0).isPrint ()))
    {
      append_string (m_last_key_string);
      setReadOnly (true); // Avoid that changing read only text is done afterwards
    }
}

// Text has changed: is cursor still in "writable" area?
// This signal seems to be emitted before cursor position changed.
void
console::text_changed ()
{
  m_text_changed = true;
}

// find incremental
void
console::find_incremental (const QString& text)
{
  int line = -1, col = -1;

  // Go the start of last incremental find result avoiding that the next
  // match is found instead of the current one
  if (! m_last_find_inc_result.isEmpty ())
    {
      getCursorPosition (&line, &col);
      int currpos = positionFromLineIndex (line, col);
      currpos = currpos - (m_last_find_inc_result.length ());
      lineIndexFromPosition (currpos, &line, &col);
    }


  if (findFirst (text, false, false, false, true, true, line, col))
    m_last_find_inc_result = text;
  else
    m_last_find_inc_result.clear ();
}

// find
void
console::find (const QString& text, bool backward)
{
  bool direction_changed = m_find_direction != backward;

  int line = -1, col = -1;

  if (direction_changed)
    {
      // Direction changed
      m_find_direction = backward;
      if (m_find_result_available)
        {
          // Something was found but direction changed, go to start/end of selection
          if (m_find_result_available)
            {
              getCursorPosition (&line, &col);
              int currpos = positionFromLineIndex (line, col);
              if (backward)
                currpos = currpos - (text.length ());
              else
                currpos = currpos + (text.length ());
              if (currpos < 0)
                currpos = 0;
              lineIndexFromPosition (currpos, &line, &col);
            }
        }
    }
  else
    {
      // Direction not changed
      if (m_find_result_available)
        {
          m_find_result_available = findNext ();
          return;
        }
    }

  m_find_result_available =
    findFirst (text, false, false, false, true, ! backward, line, col);
}

// Re-implement key event
void
console::keyPressEvent (QKeyEvent *e)
{
  if (e->key () == Qt::Key_Return)
    {
      if (m_process_command)
        // On "return", accept the current command line
        accept_command_line ();
      else
        // On "return", emit a signal that the input is finished
        finish_input_from_terminal ();
    }
  else
    {
      // Otherwise, store text process the expected event
      m_last_key_string = e->text ();
      QsciScintilla::keyPressEvent (e);
    }
}

OCTAVE_END_NAMESPACE(octave)

#endif
