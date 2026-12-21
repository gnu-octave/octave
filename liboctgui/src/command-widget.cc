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
#include <cmath>
#include <string>
#include <string_view>
#include <utility>

#include <QAction>
#include <QApplication>
#include <QByteArray>
#include <QClipboard>
#include <QContextMenuEvent>
#include <QDir>
#include <QEvent>
#include <QGroupBox>
#include <QHBoxLayout>
#include <QInputMethod>
#include <QKeyEvent>
#include <QLabel>
#include <QLineEdit>
#include <QMenu>
#include <QMessageBox>
#include <QMouseEvent>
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

  connect (m_console, &console::interrupt_signal,
           this, &command_widget::discard_pending_output);

  connect (this, &command_widget::update_prompt_signal,
           this, &command_widget::update_prompt);

  connect (m_console,
           qOverload<const fcn_callback&> (&console::interpreter_event),
           this,
           qOverload<const fcn_callback&> (&command_widget::interpreter_event));

  connect (m_console,
           qOverload<const meth_callback&> (&console::interpreter_event),
           this,
           qOverload<const meth_callback&> (&command_widget::interpreter_event));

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
            visible.append (QString::fromUtf8 (bytes.constData () + start,
                                               i - start));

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
                visible.append (QString::fromUtf8 (bytes.constData () + start,
                                                   i - start));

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
command_widget::readline_begin (const QString& prompt)
{
  // Interpreter escape sequences belong to the preceding command.
  // Background writers can span prompts on the redirected streams.
  m_interpreter_parser_states.clear ();
  m_console->readline_begin (prompt);
}

void
command_widget::init_command_prompt ()
{
  // The interpreter supplies the first prompt through readline_begin.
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
command_widget::process_input_line (const QString& /*input_line*/)
{
  // Readline returns the accepted line directly to the interpreter.
}

void
command_widget::clear_command_window ()
{
  discard_pending_output ();
  m_console->clear_command_window ();
}

// Choose the higher contrast of black and white using the relative
// luminance of the selection background in linear sRGB.
static QColor
selection_foreground (const QColor& bg)
{
  auto linear = [] (double c)
  {
    return (c <= 0.04045 ? c / 12.92 : std::pow ((c + 0.055) / 1.055, 2.4));
  };

  double luminance = (0.2126 * linear (bg.redF ())
                      + 0.7152 * linear (bg.greenF ())
                      + 0.0722 * linear (bg.blueF ()));
  double black_contrast = (luminance + 0.05) / 0.05;
  double white_contrast = 1.05 / (luminance + 0.05);
  return black_contrast > white_contrast ? Qt::black : Qt::white;
}

void
command_widget::notice_settings ()
{
  gui_settings settings;

  m_console->set_scrollback_lines (settings.int_value (cs_hist_buffer));
  m_console->set_wrap_lines (settings.bool_value (cs_wrap_lines));

  // Set terminal font:
  QFont term_font = QFont ();
  term_font.setStyleHint (QFont::TypeWriter);
  QString default_font = settings.string_value (global_mono_font);
  term_font.setFamily
    (settings.value (cs_font.settings_key (), default_font).toString ());
  term_font.setPointSize
    (settings.int_value (cs_font_size));

  QsciLexer *lexer = m_console->lexer ();
  if (term_font != lexer->font (console_lexer::Default))
    {
      lexer->setFont (term_font);
      m_console->update_terminal_size ();
    }

  // Colors
  int mode = settings.bool_value (cs_color_mode);
  for (int style : {console_lexer::Default, console_lexer::Input,
                    console_lexer::Prompt, console_lexer::Error})
    lexer->setColor (lexer->defaultColor (style), style);

  lexer->setPaper (settings.color_value (cs_colors[1], mode));
  QColor selection = settings.color_value (cs_colors[2], mode);
  m_console->setSelectionBackgroundColor (selection);
  m_console->setSelectionForegroundColor (selection_foreground (selection));

  QColor fgc = settings.color_value (cs_colors[0], mode);
  QColor caret = (settings.bool_value (cs_cursor_use_fgcol)
                  ? fgc : settings.color_value (cs_colors[3], mode));
  m_console->setCaretForegroundColor (caret);

  std::string cursor_type = settings.string_value (cs_cursor).toStdString ();
  int caret_style = (cursor_type == cs_cursor_types[1]
                     ? console::CARETSTYLE_BLOCK : console::CARETSTYLE_LINE);
  m_console->SendScintilla (console::SCI_SETCARETSTYLE, caret_style);
  // Scintilla draws an underline in overwrite mode.  Readline handles
  // insertion and deletion in the command line.
  m_console->setOverwriteMode (cursor_type == cs_cursor_types[2]);

  // Older profiles store the blink preference under the terminal key.
  const gui_pref& blink_pref
    = (settings.contains (global_cursor_blinking.settings_key ())
       ? global_cursor_blinking : cs_cursor_blinking);
  m_console->SendScintilla (console::SCI_SETCARETPERIOD,
                            settings.bool_value (blink_pref) ? 500 : 0);

  settings.shortcut (m_find_shortcut, sc_edit_edit_find_replace);

  m_find_widget->notice_settings ();
}

// The console itself using QScintilla.
// This implementation is partly based on the basic concept of
// "qpconsole" as proposed by user "DerManu" in the Qt-forum thread
// https://forum.qt.io/topic/28765/command-terminal-using-qtextedit

console::console (command_widget *p)
  : QsciScintilla (p),
    m_cell_width (1.0),
    m_command_position (-1),
    m_cursor_position (0),
    m_text_changed (false),
    m_scrollback_lines (gui_settings ().int_value (cs_hist_buffer)),
    m_find_result_available (false),
    m_find_direction (false),
    m_last_find_inc_result (QString ()),
    m_readline_active (false),
    m_first_readline_prompt (true),
    m_readline_position (-1),
    m_readline_prompt (),
    m_readline_line (),
    m_readline_point (0),
    m_interrupted_line_open (false),
    m_internal_edit_depth (0)
{
  setFocusPolicy (Qt::StrongFocus);
  setMargins (0);
  setWrapMode (QsciScintilla::WrapCharacter);
  setVerticalScrollBarPolicy (Qt::ScrollBarAlwaysOn);
  // The cursor preference owns Scintilla's overwrite mode.
  SendScintilla (SCI_CLEARCMDKEY, SCK_INSERT);

  // The following signal-slot connections must use the old syntax or they
  // would fail to connect on Windows with warnings like this:
  // qt.core.qobject.connect: QObject::connect: signal not found in
  // octave::console

  connect (this, SIGNAL (cursorPositionChanged (int, int)),
           this, SLOT (cursor_position_changed (int, int)));

  connect (this, SIGNAL (textChanged ()),
           this, SLOT (text_changed ()));

  connect (this, SIGNAL (modificationAttempted ()),
           this, SLOT (move_cursor_to_end ()));

  connect (this, SIGNAL (SCN_ZOOM ()), this, SLOT (update_terminal_size ()));

  console_lexer *lexer = new console_lexer ();
  setLexer (lexer);
  // QsciScintilla::setReadOnly also disables input methods.  Protect the
  // document in Scintilla while keeping this widget available to the IME.
  setAttribute (Qt::WA_InputMethodEnabled);
  SendScintilla (SCI_SETREADONLY, true);
}

console::~console ()
{ }

void
console::init_terminal_size ()
{
  // Skip intermediate dock sizes while the main window restores its layout.
  // Report the Command Window size once the layout is in place.
  m_last_terminal_size = QSize (0, 0);
  update_terminal_size ();
}

void
console::update_terminal_size ()
{
  if (! m_last_terminal_size.isValid ())
    return;

  // SCI_TEXTWIDTH returns whole pixels.  Average a long run of spaces to
  // retain fractional cell widths for both sizing and completion lists.
  static const QByteArray spaces (1024, ' ');
  double pixels = SendScintilla (SCI_TEXTWIDTH, console_lexer::Default,
                                 spaces.constData ());
  m_cell_width = std::max (1.0, pixels / spaces.size ());

  if (viewport ()->size ().isEmpty ())
    return;

  // The viewport excludes the scroll bars.  Scintilla also leaves a text
  // margin on either side even with all numbered margins disabled.
  int width = (viewport ()->width () - SendScintilla (SCI_GETMARGINLEFT)
               - SendScintilla (SCI_GETMARGINRIGHT));
  // Scintilla wraps when the text reaches the right edge.  Leave a pixel
  // so even a full row stays on one display line.
  int cols = std::max (1, static_cast<int> ((width - 1) / m_cell_width));
  // Measuring text above also refreshes the line height after a font change.
  int rows = std::max (1L, SendScintilla (SCI_LINESONSCREEN));
  QSize size (cols, rows);
  if (size == m_last_terminal_size)
    return;

  m_last_terminal_size = size;
  Q_EMIT set_screen_size_signal (rows, cols);
}

void
console::resizeEvent (QResizeEvent *e)
{
  QsciScintilla::resizeEvent (e);
  update_terminal_size ();
}

void
console::begin_internal_edit ()
{
  if (m_internal_edit_depth++ == 0)
    {
      SendScintilla (SCI_SETREADONLY, false);

      // Remove Scintilla's tentative IME insertion before changing the
      // transcript or using Readline's byte offsets to position the caret.
      if (m_preedit)
        {
          QInputMethodEvent clear;
          QsciScintilla::inputMethodEvent (&clear);
        }

      // Readline owns editing history. Scintilla only needs undo while
      // composing IME text, never for discarded transcript bytes.
      SendScintilla (SCI_SETUNDOCOLLECTION, false);
    }
}

void
console::end_internal_edit ()
{
  if (m_internal_edit_depth <= 0)
    return;

  if (m_internal_edit_depth == 1)
    {
      SendScintilla (SCI_SETUNDOCOLLECTION, true);
      if (m_preedit)
        {
          // Insert the composition before the following text even when
          // using Scintilla's overwrite caret for the underline shape.
          int start = SendScintilla (SCI_GETCURRENTPOS);
          int old_length = length ();
          bool overwrite = overwriteMode ();
          setOverwriteMode (false);
          QsciScintilla::inputMethodEvent (&m_preedit.value ());
          setOverwriteMode (overwrite);

          // Style only the tentative bytes inserted by the input method.
          int inserted = length () - old_length;
          if (inserted > 0)
            {
              SendScintilla (SCI_STARTSTYLING, start);
              SendScintilla (SCI_SETSTYLING, inserted, console_lexer::Input);
            }
        }
      SendScintilla (SCI_SETREADONLY, true);
    }

  --m_internal_edit_depth;
}

void
console::delete_text_range (int start_pos, int end_pos)
{
  int doc_len = length ();
  start_pos = std::clamp (start_pos, 0, doc_len);
  end_pos = std::clamp (end_pos, start_pos, doc_len);

  if (end_pos > start_pos)
    SendScintilla (QsciScintillaBase::SCI_DELETERANGE,
                   start_pos, end_pos - start_pos);

  SendScintilla (QsciScintillaBase::SCI_SETEMPTYSELECTION, start_pos);
}

void
console::clear_command_window ()
{
  begin_internal_edit ();
  setText (QString ());
  setCursorPosition (0, 0);
  // The tracked scroll width only grows.  Start it again with the text.
  SendScintilla (SCI_SETSCROLLWIDTH, 1);

  m_command_position = 0;
  m_cursor_position = 0;
  m_text_changed = false;
  m_interrupted_line_open = false;

  if (m_readline_active)
    {
      m_readline_position = 0;
      replace_readline_display (m_readline_prompt, m_readline_line,
                                m_readline_point);
    }
  else
    m_readline_position = -1;

  end_internal_edit ();
}

// No-op: the experimental terminal feeds input() through the readline
// session.  Kept for compatibility with the non-experimental path.
void
console::get_input_from_terminal (const QString& /*prompt*/)
{ }

// No-op: the readline session emits its own finishing newline through
// readline_end.
void
console::finish_input_from_terminal ()
{ }

bool
console::in_readline_input (int pos) const
{
  // The active edit follows the prompt.  A history search, a completion
  // listing, or an IME preedit can temporarily occupy the same space.
  return (m_readline_active && ! m_preedit
          && m_readline_prompt == m_readline_session_prompt
          && m_command_position >= m_readline_position
          && pos >= m_command_position);
}

bool
console::can_cut_selection () const
{
  return (hasSelectedText ()
          && SendScintilla (SCI_GETSELECTIONMODE) == SC_SEL_STREAM
          && SendScintilla (SCI_GETSELECTIONS) == 1
          && in_readline_input (SendScintilla (SCI_GETSELECTIONSTART)));
}

void
console::cutClipboard ()
{
  if (! can_cut_selection ())
    return;

  int start = SendScintilla (SCI_GETSELECTIONSTART);
  int end = SendScintilla (SCI_GETSELECTIONEND);
  Q_EMIT readline_edit_range_signal (m_readline_line,
                                     start - m_command_position,
                                     end - start);
  copyClipboard ();
}

void
console::copyClipboard ()
{
  if (! hasSelectedText ())
    return;

  QString text = selectedText ();
  text.replace (QChar::ParagraphSeparator, QLatin1Char ('\n'));

  QApplication::clipboard ()->setText (text);
}

void
console::pasteClipboard ()
{
  QString text = QApplication::clipboard ()->text ();
  if (text.isEmpty ())
    return;

  post_readline_paste_text (text);
}

void
console::interrupt ()
{
  reset_input_method ();
  Q_EMIT interrupt_signal ();
}

void
console::reset_input_method ()
{
  // Do this first.  An input method may commit its text when it is reset,
  // and that text has to be discarded as well.
  if (m_preedit)
    {
      begin_internal_edit ();
      m_preedit.reset ();
      end_internal_edit ();

      if (hasFocus ())
        QGuiApplication::inputMethod ()->reset ();
    }
}

void
console::readline_begin (const QString& prompt)
{
  m_readline_session_prompt = prompt;
  m_readline_prompt = prompt;
  m_readline_line = QString ();
  m_readline_point = 0;
  m_readline_active = true;
  m_interrupted_line_open = false;

  // Text may already be being composed.  Keep it out of the document
  // until the prompt is in place.
  begin_internal_edit ();

  if (length () != SendScintilla (SCI_POSITIONFROMLINE, lines () - 1))
    append_string ("\n");

  // QsciScintilla::append() does not move the cursor, so we can't use
  // getCursorPosition here -- it would still point before the newline
  // we just appended, and replace_readline_display would delete that
  // newline as part of the readline-region replacement.  Anchor the
  // readline region at the actual end of the document instead.
  m_readline_position = length ();

  replace_readline_display (prompt, QString (), 0);

  end_internal_edit ();

  // Show each prompt at the left edge, even after scrolling across wide
  // output with wrapping off.
  SendScintilla (SCI_SETXOFFSET, 0);

  // Take the focus for the first prompt only, so that the command window
  // is ready for typing when Octave starts.  Later prompts must not grab
  // it: a user who moves to the editor or another dock while a command
  // runs would otherwise find the next keystrokes redirected in here.
  if (m_first_readline_prompt)
    {
      m_first_readline_prompt = false;
      setFocus ();
    }

  QGuiApplication::inputMethod ()->update (Qt::ImQueryInput);
}

void
console::readline_cursor_moved (int point)
{
  m_readline_point = point;
  // An earlier key may have redrawn the old caret after the click.  By the
  // time Readline replies, the user may also be selecting text for Copy.
  if (! (QGuiApplication::mouseButtons () & Qt::LeftButton)
      && SendScintilla (SCI_GETSELECTIONEMPTY)
      && in_readline_input (SendScintilla (SCI_GETCURRENTPOS)))
    SendScintilla (SCI_SETEMPTYSELECTION, m_command_position + point);
  QGuiApplication::inputMethod ()->update (Qt::ImQueryInput);
}

void
console::readline_redisplay (const QString& prompt, const QString& line,
                             int point)
{
  if (! m_readline_active)
    return;

  m_readline_prompt = prompt;
  m_readline_line = line;
  m_readline_point = point;
  replace_readline_display (prompt, line, point);
  QGuiApplication::inputMethod ()->update (Qt::ImQueryInput);
}

void
console::readline_display_matches (const QStringList& matches, int cols,
                                   bool horizontal)
{
  if (matches.isEmpty ())
    return;

  // Measure the rendered names, including wide and combining characters.
  QList<int> widths;
  widths.reserve (matches.size ());
  int longest = 0;
  for (const QString& match : matches)
    {
      int pixels = SendScintilla (SCI_TEXTWIDTH, console_lexer::Default,
                                  match.toUtf8 ().constData ());
      widths.append (qRound (pixels / m_cell_width));
      longest = std::max (longest, widths.last ());
    }

  int stride = longest + 2;
  int columns = std::max (1, cols / stride);
  qsizetype count = matches.size ();
  qsizetype rows = (count - 1) / columns + 1;
  qsizetype step = horizontal ? 1 : rows;
  QString listing ("\n");
  for (qsizetype row = 0; row < rows; row++)
    {
      qsizetype first = horizontal ? row * columns : row;
      qsizetype end = horizontal ? std::min (first + columns, count) : count;
      for (qsizetype i = first; i < end; i += step)
        {
          listing += matches[i];
          if (i + step < end)
            listing += QString (stride - widths[i], ' ');
        }
      listing += '\n';
    }

  begin_internal_edit ();
  append_string (listing);
  m_readline_position = length ();
  trim_scrollback ();
  end_internal_edit ();
}

void
console::readline_end (const QString& final_line, bool interrupted)
{
  // Text that is still being composed is kept for the next prompt.
  begin_internal_edit ();

  // Readline clears the buffer before calling accept_line.  Redraw the
  // final line here, restoring the original prompt if Ctrl-C interrupted
  // a history search.
  if (m_readline_active)
    {
      const QString& prompt = (interrupted ? m_readline_session_prompt
                                           : m_readline_prompt);
      replace_readline_display (prompt, final_line,
                                final_line.toUtf8 ().size ());
    }

  m_readline_active = false;
  m_readline_line = QString ();
  m_readline_point = 0;
  m_interrupted_line_open = interrupted;
  if (! interrupted)
    append_string ("\n");
  trim_scrollback ();

  end_internal_edit ();
  QGuiApplication::inputMethod ()->update (Qt::ImQueryInput);
  Q_EMIT readline_end_finished_signal ();
}

int
console::translate_key_event (QKeyEvent *e)
{
  int key = e->key ();

  switch (key)
    {
    case Qt::Key_Return:
    case Qt::Key_Enter:
      // Readline accepts a search match on Return (C-M).  C-J only
      // leaves incremental search and keeps the match for editing.
      return '\r';

    case Qt::Key_Backspace:
      return 0x08;

    case Qt::Key_Tab:
      return '\t';

    case Qt::Key_Escape:
      return 0x1b;

    default:
      break;
    }

  if (e->modifiers () & Qt::ControlModifier)
    {
      if (key > 0x3f && key < 0x7b)
        return key & 0x1f;

      return -1;
    }

  return -1;
}

void
console::post_readline_delete ()
{
  Q_EMIT readline_post_text_signal (QStringLiteral ("\033[3~"));
}

void
console::post_readline_paste_text (const QString& text)
{
  QString normalized = text;
  normalized.replace ("\r\n", "\n");
  normalized.replace ('\r', '\n');
  Q_EMIT readline_insert_text_signal (normalized);
}

void
console::replace_readline_display (const QString& prompt,
                                   const QString& line_text, int point)
{
  begin_internal_edit ();

  if (m_readline_position < 0)
    m_readline_position = length ();

  int start_line, start_index;
  lineIndexFromPosition (m_readline_position, &start_line, &start_index);

  delete_text_range (m_readline_position, length ());

  setCursorPosition (start_line, start_index);

  append_string (prompt, console_lexer::Prompt);

  int cmd_line, cmd_index;
  getCursorPosition (&cmd_line, &cmd_index);
  m_command_position = positionFromLineIndex (cmd_line, cmd_index);

  append_string (line_text, console_lexer::Input);

  lineIndexFromPosition (m_command_position + point, &cmd_line, &cmd_index);
  setCursorPosition (cmd_line, cmd_index);

  end_internal_edit ();
}

void
console::remove_readline_display ()
{
  if (m_readline_position < 0)
    return;

  int start_line, start_index;
  lineIndexFromPosition (m_readline_position, &start_line, &start_index);

  begin_internal_edit ();
  delete_text_range (m_readline_position, length ());
  setCursorPosition (start_line, start_index);
  end_internal_edit ();
}

// Append a string and update the cursor position
void
console::append_string (const QString& string, int style)
{
  begin_internal_edit ();
  const QByteArray utf8 = string.toUtf8 ();
  int start = length ();
  SendScintilla (SCI_APPENDTEXT, utf8.size (), utf8.constData ());
  SendScintilla (SCI_STARTSTYLING, start);
  SendScintilla (SCI_SETSTYLING, length () - start, style);
  SendScintilla (SCI_GOTOPOS, length ());
  end_internal_edit ();
}

void
console::set_scrollback_lines (int lines)
{
  m_scrollback_lines = lines;
  begin_internal_edit ();
  trim_scrollback ();
  end_internal_edit ();
}

void
console::set_wrap_lines (bool wrap)
{
  if (wrap == (wrapMode () != QsciScintilla::WrapNone))
    return;

  // Without wrapping, the horizontal scroll bar follows the longest line
  // shown since the window was last cleared.  The reported terminal width
  // stays the visible width, so output that splits itself still fits.
  setWrapMode (wrap ? QsciScintilla::WrapCharacter : QsciScintilla::WrapNone);
  SendScintilla (SCI_SETSCROLLWIDTHTRACKING, ! wrap);
  SendScintilla (SCI_SETSCROLLWIDTH, 1);
  if (wrap)
    SendScintilla (SCI_SETXOFFSET, 0);
}

void
console::trim_scrollback ()
{
  // Keep the visible screen in addition to the configured history. A
  // stream without newlines also needs a byte limit. Never trim the edit.
  int end = m_readline_active ? m_readline_position : length ();
  if (end <= 0)
    return;

  int last = SendScintilla (SCI_LINEFROMPOSITION, end);
  int screen = std::max (1L, SendScintilla (SCI_LINESONSCREEN));
  int excess = std::max (0, last - screen) - std::max (0, m_scrollback_lines);
  int cut = excess > 0 ? SendScintilla (SCI_POSITIONFROMLINE, excess) : 0;

  // Scintilla rewraps an unfinished line on every append.  Keep the
  // limit for that line smaller than the limit for the full transcript.
  constexpr int MAX_LINE_BYTES = 1024 * 1024;
  constexpr int MAX_BYTES = 10 * 1024 * 1024;
  int line_start = SendScintilla (SCI_POSITIONFROMLINE, last);
  int limit = (end - line_start > MAX_LINE_BYTES ? MAX_LINE_BYTES : MAX_BYTES);
  if (end - cut > limit)
    {
      // Step to a UTF-8 boundary even if the first retained line itself
      // is longer than the budget.
      cut = SendScintilla (SCI_POSITIONAFTER, end - limit);
    }

  if (cut > 0)
    {
      SendScintilla (SCI_DELETERANGE, 0, cut);
      if (m_readline_active)
        m_readline_position -= cut;
      m_command_position = std::max (0, m_command_position - cut);
    }
}

void
console::append_output_string (const QString& string, int style)
{
  begin_internal_edit ();
  if (m_readline_active)
    remove_readline_display ();

  // Cleanup code can print before the REPL ends an interrupted line.
  if (std::exchange (m_interrupted_line_open, false)
      && ! string.startsWith ('\n'))
    append_string ("\n");

  // The child terminal echoes an erase as backspace, space, backspace.
  // Only erase echoed input on the current line, even across reads.
  if (style == console_lexer::Input && string.contains ('\b'))
    {
      qsizetype start = 0;
      for (qsizetype i = 0; i < string.size (); i++)
        if (string.at (i) == '\b')
          {
            if (i > start)
              append_string (string.mid (start, i - start), style);
            int end = length ();
            if (end > SendScintilla (SCI_POSITIONFROMLINE, lines () - 1)
                && SendScintilla (SCI_GETSTYLEAT, end - 1) == style)
              delete_text_range (SendScintilla (SCI_POSITIONBEFORE, end), end);
            start = i + 1;
          }
      append_string (string.mid (start), style);
    }
  else
    append_string (string, style);
  if (m_readline_active)
    m_readline_position = length ();
  trim_scrollback ();

  if (m_readline_active)
    replace_readline_display (m_readline_prompt, m_readline_line,
                              m_readline_point);
  end_internal_edit ();
}

// Cursor position changed: Are we in the command line or not?
void
console::cursor_position_changed (int line, int col)
{
  m_cursor_position = positionFromLineIndex (line, col);

  if (m_internal_edit_depth == 0)
    SendScintilla (SCI_SETREADONLY, true);

  m_text_changed = false;
}

// User attempted to type on read only mode: move cursor at end and allow
// editing
void
console::move_cursor_to_end ()
{
  int last_line, last_col;
  lineIndexFromPosition (length (), &last_line, &last_col);
  setCursorPosition (last_line, last_col);
  SendScintilla (SCI_SETREADONLY, true);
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
          // Something was found but direction changed,
          // go to start/end of selection.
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

// Some layouts report AltGr as Ctrl+Alt.  Qt supplies the character selected
// by the layout, even when the key code is an unrelated letter.
static bool
has_altgr_text (QKeyEvent *e)
{
  auto mods = e->modifiers ();
  bool group_switch = (mods & Qt::GroupSwitchModifier)
                      || ((mods & Qt::ControlModifier)
                          && (mods & Qt::AltModifier));
  if (! group_switch || (mods & Qt::MetaModifier))
    return false;

  const QString text = e->text ();
  return ! text.isEmpty ()
         && (text.front ().isPrint () || text.front ().isHighSurrogate ());
}

static bool
console_clipboard_modifiers (Qt::KeyboardModifiers mods)
{
#if defined (Q_OS_MACOS)
  if (mods == Qt::MetaModifier)
    return true;
#endif
  return ((mods & Qt::ControlModifier) && (mods & Qt::ShiftModifier)
          && ! (mods & (Qt::AltModifier | Qt::MetaModifier)));
}

// True for the key combinations the console must receive as ordinary key
// presses rather than letting an application-wide QAction shortcut claim
// them.  The main window's Edit menu binds Copy, Paste, Select All and
// Undo with Qt::ApplicationShortcut, so Ctrl-C, Ctrl-V, Ctrl-A and
// Ctrl-Z are dispatched to those actions before keyPressEvent ever runs.
//
//   Ctrl-C           terminal interrupt.  Claimed unconditionally: it
//                    has to work while a command is running, which is
//                    exactly when there is no readline session.
//   Ctrl-Shift-X/C/V the console's own cut, copy and paste bindings.
//   Ctrl-A/R/V/Z     readline editing keys, including type-ahead while a
//                    command runs.  The console must receive these in
//                    sequence with the text they edit.
//
// The File menu's Ctrl-N, Ctrl-O and Ctrl-Q are deliberately left to the
// application: readline's next-history, operate-and-get-next and
// quoted-insert are worth less here than New Script, Open File and Quit,
// and history is reachable with the arrow keys and Ctrl-P anyway.

static bool
console_owns_shortcut (QKeyEvent *e)
{
  Qt::KeyboardModifiers mods = e->modifiers ();
  int key = e->key ();

  if (console_clipboard_modifiers (mods))
    return key == Qt::Key_X || key == Qt::Key_C || key == Qt::Key_V;

  if (! (mods & Qt::ControlModifier)
      || (mods & (Qt::AltModifier | Qt::MetaModifier)))
    return false;

  return (key == Qt::Key_A || key == Qt::Key_C || key == Qt::Key_R
          || key == Qt::Key_V || key == Qt::Key_Z);
}

bool
console::event (QEvent *e)
{
  if (e->type () == QEvent::ShortcutOverride)
    {
      // Accepting a ShortcutOverride tells Qt to skip shortcut dispatch
      // and deliver a plain key press instead.  Deciding here, from the
      // event itself, is what makes Ctrl-C reliable: reconstructing the
      // intent later from QGuiApplication::keyboardModifiers () reads the
      // modifier state of the last *processed* event, which is not
      // necessarily this one, and an interrupt was silently dropped
      // whenever that reported no Ctrl.
      QKeyEvent *key_event = static_cast<QKeyEvent *> (e);

      if (has_altgr_text (key_event) || console_owns_shortcut (key_event))
        {
          e->accept ();
          return true;
        }
    }

  if (e->type () == QEvent::KeyPress)
    {
      QKeyEvent *key_event = static_cast<QKeyEvent *> (e);

      // Tab is input even if there is no prompt.  If it moved the focus,
      // the keys typed after it would go to another widget.
      if (key_event->key () == Qt::Key_Tab)
        {
          keyPressEvent (key_event);
          return true;
        }
    }

  return QsciScintilla::event (e);
}

bool
console::focusNextPrevChild (bool next)
{
  if (next)
    return false;

  return QsciScintilla::focusNextPrevChild (next);
}

void
console::inputMethodEvent (QInputMethodEvent *e)
{
  if (m_preedit || ! e->preeditString ().isEmpty ())
    {
      begin_internal_edit ();
      m_preedit.reset ();
      if (! e->preeditString ().isEmpty ())
        {
          // A mouse selection can be anywhere in the transcript.  Compose
          // at Readline's insertion point, or at the end of the output if
          // there is no prompt, and let Scintilla draw the IME's marked
          // text, formatting and caret.
          SendScintilla (SCI_SETEMPTYSELECTION,
                         (m_readline_active
                          ? m_command_position + m_readline_point
                          : length ()));
          m_preedit.emplace (e->preeditString (), e->attributes ());
        }
      end_internal_edit ();
    }

  if (e->replacementStart () || e->replacementLength ())
    Q_EMIT readline_insert_text_signal (e->commitString (),
                                        e->replacementStart (),
                                        e->replacementLength ());
  else if (! e->commitString ().isEmpty ())
    Q_EMIT readline_post_text_signal (e->commitString ());

  e->accept ();
}

QVariant
console::inputMethodQuery (Qt::InputMethodQuery query) const
{
  // The editable surroundings exclude the prompt, scrollback and preedit.
  // Readline's point is a UTF-8 byte offset; Qt queries use UTF-16.
  switch (query)
    {
    case Qt::ImEnabled:
      // Composed text is queued like any other input if there is no
      // prompt.  Without the input method, a dead key followed by "e"
      // would be queued as a plain "e".
      return true;
    case Qt::ImSurroundingText:
      return m_readline_line;
    case Qt::ImCurrentSelection:
      return QString ();
    case Qt::ImAnchorPosition:
    case Qt::ImAbsolutePosition:
    case Qt::ImCursorPosition:
    case Qt::ImTextBeforeCursor:
    case Qt::ImTextAfterCursor:
      {
        QByteArray utf8 = m_readline_line.toUtf8 ();
        QString before = QString::fromUtf8 (utf8.left (m_readline_point));
        if (query == Qt::ImTextBeforeCursor)
          return before;
        if (query == Qt::ImTextAfterCursor)
          return m_readline_line.mid (before.size ());
        return static_cast<int> (before.size ());
      }
    default:
      return QsciScintilla::inputMethodQuery (query);
    }
}

// Re-implement key event
void
console::keyPressEvent (QKeyEvent *e)
{
  if (has_altgr_text (e))
    {
      Q_EMIT readline_post_text_signal (e->text ());
      return;
    }

  Qt::KeyboardModifiers mods = e->modifiers ();
  bool alt_meta = mods & (Qt::AltModifier | Qt::MetaModifier);
  bool ctrl = mods & Qt::ControlModifier;
  bool shift = mods & Qt::ShiftModifier;
  bool ctrl_no_alt_meta = ctrl && ! alt_meta;
  bool plain_ctrl = ctrl && ! shift && ! alt_meta;
  bool plain_alt_meta = alt_meta && ! ctrl && ! shift;

  bool clipboard_modifiers = console_clipboard_modifiers (mods);

  if (clipboard_modifiers && e->key () == Qt::Key_X)
    {
      cutClipboard ();
      return;
    }

  if (clipboard_modifiers && e->key () == Qt::Key_C)
    {
      copyClipboard ();
      return;
    }

  if (clipboard_modifiers && e->key () == Qt::Key_V)
    {
      pasteClipboard ();
      return;
    }

  // Terminal semantics: Ctrl-C interrupts.
  if (plain_ctrl && e->key () == Qt::Key_C)
    {
      interrupt ();
      return;
    }

  // Between prompts, kbhit and pause can read Ctrl-D.  At a prompt it
  // is a forward delete, never EOF: Octave is closed with Ctrl-Q, exit
  // or the window, not by a stray Ctrl-D on an empty line.
  if (ctrl_no_alt_meta && e->key () == Qt::Key_D)
    {
      Q_EMIT readline_post_key_signal (0x04);
      return;
    }

  if (mods & Qt::MetaModifier)
    {
      if (m_readline_active)
        e->ignore ();
      else
        QsciScintilla::keyPressEvent (e);
      return;
    }

  // Pass on input even if there is no prompt, as it is while a command is
  // running and for a short time after each Enter.  It is queued for the
  // next prompt, like type-ahead in a terminal.  This includes the keys
  // for moving and editing: if only some of the keys were kept, the next
  // prompt could execute a command that the user did not type.
  switch (e->key ())
    {
    case Qt::Key_Up:
      Q_EMIT readline_post_text_signal (QStringLiteral ("\033[A"));
      break;

    case Qt::Key_Down:
      Q_EMIT readline_post_text_signal (QStringLiteral ("\033[B"));
      break;

    // Send distinct xterm sequences so Readline can bind Ctrl+ or Alt+
    // Right and Left independently of the plain arrow keys.
    case Qt::Key_Right:
      Q_EMIT readline_post_text_signal
        (plain_ctrl ? QStringLiteral ("\033[1;5C")
                    : plain_alt_meta ? QStringLiteral ("\033[1;3C")
                                     : QStringLiteral ("\033[C"));
      break;

    case Qt::Key_Left:
      Q_EMIT readline_post_text_signal
        (plain_ctrl ? QStringLiteral ("\033[1;5D")
                    : plain_alt_meta ? QStringLiteral ("\033[1;3D")
                                     : QStringLiteral ("\033[D"));
      break;

    case Qt::Key_Home:
      Q_EMIT readline_post_text_signal (QStringLiteral ("\033[H"));
      break;

    case Qt::Key_End:
      Q_EMIT readline_post_text_signal (QStringLiteral ("\033[F"));
      break;

    case Qt::Key_Delete:
      post_readline_delete ();
      break;

    default:
      {
        int key = translate_key_event (e);

        if (key >= 0)
          Q_EMIT readline_post_key_signal (key);
        else
          {
            QString text = e->text ();
            if (! text.isEmpty ())
              Q_EMIT readline_post_text_signal (text);
            else if (! m_readline_active)
              // Not input.  Keep, e.g., Page Up and Page Down working
              // while a command is running.
              QsciScintilla::keyPressEvent (e);
          }
      }
      break;
    }
}

void
console::mousePressEvent (QMouseEvent *e)
{
  if (e->button () == Qt::MiddleButton)
    {
      QClipboard *clipboard = QApplication::clipboard ();
      QString text;

      if (clipboard->supportsSelection ())
        text = clipboard->text (QClipboard::Selection);

      if (! text.isEmpty ())
        post_readline_paste_text (text);

      e->accept ();
      return;
    }

  QsciScintilla::mousePressEvent (e);
}

void
console::move_readline_cursor (int pos)
{
  if (in_readline_input (pos) && SendScintilla (SCI_GETSELECTIONEMPTY))
    {
      m_readline_point = pos - m_command_position;
      SendScintilla (SCI_SETEMPTYSELECTION, pos);
      Q_EMIT readline_edit_range_signal (m_readline_line, m_readline_point, 0);
      QGuiApplication::inputMethod ()->update (Qt::ImQueryInput);
    }
}

void
console::mouseReleaseEvent (QMouseEvent *e)
{
  QsciScintilla::mouseReleaseEvent (e);

  // Wait for the release so dragging can finish selecting text to copy or cut.
  if (e->button () == Qt::LeftButton)
    move_readline_cursor (SendScintilla (SCI_GETCURRENTPOS));
}

void
console::contextMenuEvent (QContextMenuEvent *e)
{
  if (e->reason () == QContextMenuEvent::Mouse)
    move_readline_cursor (SendScintilla (SCI_POSITIONFROMPOINT,
                                         e->pos ().x (), e->pos ().y ()));

  QMenu menu (this);

#if defined (Q_OS_MACOS)
  // Octave sets AA_MacDontSwapCtrlAndMeta, so Meta is Command.
  const auto modifiers = Qt::MetaModifier;
#else
  const auto modifiers = Qt::ControlModifier | Qt::ShiftModifier;
#endif

  QAction *cut_action = menu.addAction (tr ("Cut"), this,
                                        &console::cutClipboard);
  cut_action->setShortcut (QKeySequence (modifiers | Qt::Key_X));
  cut_action->setEnabled (can_cut_selection ());

  QAction *copy_action = menu.addAction (tr ("Copy"), this,
                                         &console::copyClipboard);
  copy_action->setShortcut
    (QKeySequence (modifiers | Qt::Key_C));
  copy_action->setEnabled (hasSelectedText ());

  QAction *paste_action = menu.addAction (tr ("Paste"), this,
                                          &console::pasteClipboard);
  paste_action->setShortcut
    (QKeySequence (modifiers | Qt::Key_V));
  paste_action->setEnabled (! QApplication::clipboard ()->text ().isEmpty ());

  menu.addSeparator ();

  menu.addAction (tr ("Select All"), this,
                  [this] () { selectAll (); });

  menu.addSeparator ();

  QAction *wrap_action = menu.addAction (tr ("Wrap Long Lines"));
  wrap_action->setCheckable (true);
  wrap_action->setChecked (wrapMode () != QsciScintilla::WrapNone);
  connect (wrap_action, &QAction::toggled, this,
           [this] (bool wrap)
           {
             gui_settings settings;
             settings.setValue (cs_wrap_lines.settings_key (), wrap);
             set_wrap_lines (wrap);
           });

  menu.exec (e->globalPos ());
}

OCTAVE_END_NAMESPACE(octave)

#endif
