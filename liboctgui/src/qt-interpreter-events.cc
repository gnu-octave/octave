////////////////////////////////////////////////////////////////////////
//
// Copyright (C) 2011-2026 The Octave Project Developers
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

#include <algorithm>
#include <array>
#include <cerrno>
#include <cstdint>
#include <iostream>
#include <span>
#include <sstream>
#include <string>
#include <utility>

#include <QByteArray>
#include <QDeadlineTimer>
#include <QDialog>
#include <QDir>
#include <QIcon>
#include <QMetaType>
#include <QPushButton>
#include <QRegularExpression>
#include <QStringList>
#include <QThread>

#if defined (HAVE_QSCINTILLA) && ! defined (Q_OS_WIN32)
#  include <QSocketNotifier>
#  include <QTimer>

#  include <cstdlib>
#  include <fcntl.h>
#  include <poll.h>
#  include <sys/ioctl.h>
#  include <termios.h>
#  include <unistd.h>

#  if defined (Q_OS_MACOS)
#    include <util.h>
#  elif defined (HAVE_PTY_H)
#    include <pty.h>
#  elif defined (HAVE_LIBUTIL_H)
#    include <libutil.h>
#  elif defined (HAVE_UTIL_H)
#    include <util.h>
#  endif
#endif

#include "dialog.h"
#include "gui-preferences-ed.h"
#include "gui-preferences-global.h"
#include "gui-preferences-mw.h"
#include "gui-settings.h"
#include "octave-qobject.h"
#include <QScopedValueRollback>

#include "interpreter-qobject.h"
#include "qt-interpreter-events.h"
#include "qt-utils.h"
#include "self-listener.h"
#include "variable-editor-model.h"
#if defined (HAVE_QSCINTILLA)
#  include "console-lexer.h"
#endif

#include "localcharset-wrapper.h"
#include "oct-env.h"
#include "str-vec.h"

#include "builtin-defun-decls.h"
#include "cmd-edit.h"
#include "error.h"
#include "interpreter-private.h"
#include "interpreter.h"
#include "load-path.h"
#include "oct-map.h"
#include "oct-rl-edit.h"
#include "octave.h"
#include "ov.h"
#include "pager.h"
#include "pt-eval.h"
#include "quit.h"
#include "sighandlers.h"
#include "syminfo.h"
#include "unwind-prot.h"
#include "utils.h"

Q_DECLARE_METATYPE (octave_value)
Q_DECLARE_METATYPE (octave::variable_editor_data)
Q_DECLARE_METATYPE (octave::fcn_callback)
Q_DECLARE_METATYPE (octave::meth_callback)

OCTAVE_BEGIN_NAMESPACE(octave)

// Console display operations share a FIFO.  A prompt, a clear or a style
// change closes the current batch.  Keep at most one Qt delivery posted.
static constexpr int OUTPUT_BLOCK_SIZE = 32 * 1024;
static constexpr int MAX_OUTPUT_BYTES = 8 * OUTPUT_BLOCK_SIZE;
static constexpr unsigned int MAX_OUTPUT_BLOCKS = 256;

static bool
is_interrupt_key (const readline_input_event& event)
{
  return (event.type == readline_input_event::kind::keys
          && event.text == "\003");
}

// At a prompt, Ctrl-D is a forward delete and never EOF, so it cannot
// close Octave (Ctrl-Q, exit and closing the window still can).
static void
translate_typeahead_eof (readline_input_event& event)
{
  if (event.type == readline_input_event::kind::keys && event.text == "\004")
    event.text = "\033[3~";
}

// A literal paste, including its terminating newline, belongs to Readline.
static bool
is_keystroke (const readline_input_event& event)
{
  return (event.type == readline_input_event::kind::typed_text
          || event.type == readline_input_event::kind::keys);
}

static QStringList
make_qstring_list (const std::list<std::string>& lst)
{
  QStringList retval;

  for (const auto& s : lst)
    retval.append (QString::fromStdString (s));

  return retval;
}

static QStringList
make_filter_list (const event_manager::filter_list& lst)
{
  QStringList retval;

  // We have pairs of data, first being the list of extensions
  // exta;exb;extc etc second the name to use as filter name
  // (optional).  Qt wants a list of filters in the format of
  // 'FilterName (space separated exts)'.

  for (const auto& ext_name : lst)
    {
      QString ext = QString::fromStdString (ext_name.first);
      QString name = QString::fromStdString (ext_name.second);

      // Strip out extensions from name and replace ';' with spaces in list.

      name.replace (QRegularExpression {R"(\(.*\))"}, "");
      ext.replace (";", " ");

      if (name.isEmpty ())
        {
          // No name field.  Build one from the extensions.
          name = ext.toUpper () + " Files";
        }

      retval.append (name + " (" + ext + ')');
    }

  return retval;
}

qt_interpreter_events::qt_interpreter_events (base_qobject& oct_qobj)
  : interpreter_events (), m_octave_qobj (oct_qobj),
    m_cerr_buf (std::cerr.rdbuf ()),
    m_uiwidget_creator (), m_result (), m_mutex (),
    m_waitcondition (),
    m_readline_mutex (), m_readline_cond (),
    m_readline_input_queue (), m_readline_session_active (false),
    m_readline_eof (false),
    m_readline_shutting_down (false),
    m_readline_end_mutex (), m_readline_end_cond (),
    m_readline_end_finished (false),
    m_gui_ready_mutex (), m_gui_ready_cond (), m_gui_ready (false)
{
  qRegisterMetaType<QIntList> ("QIntList");
  qRegisterMetaType<QFloatList> ("QFloatList");

  qRegisterMetaType<octave_value> ("octave_value");
  qRegisterMetaType<variable_editor_data> ("variable_editor_data");

  qRegisterMetaType<fcn_callback> ("fcn_callback");
  qRegisterMetaType<meth_callback> ("meth_callback");

  connect (this, &qt_interpreter_events::confirm_shutdown_signal,
           this, &qt_interpreter_events::confirm_shutdown_octave);

  connect (this, &qt_interpreter_events::get_named_icon_signal,
           this, &qt_interpreter_events::get_named_icon_slot);

  connect (this, &qt_interpreter_events::gui_preference_signal,
           this, &qt_interpreter_events::gui_preference_slot);
}

void
qt_interpreter_events::start_gui (bool gui_app)
{
  if (m_octave_qobj.experimental_terminal_widget ())
    Q_EMIT start_gui_signal (gui_app);
}

void
qt_interpreter_events::close_gui ()
{
  if (m_octave_qobj.experimental_terminal_widget ())
    Q_EMIT close_gui_signal ();
}

std::list<std::string>
qt_interpreter_events::file_dialog (const filter_list& filter,
                                    const std::string& title,
                                    const std::string& filename,
                                    const std::string& dirname,
                                    const std::string& multimode)
{
  QStringList lst
    = m_uiwidget_creator.file_dialog (make_filter_list (filter),
                                      QString::fromStdString (title),
                                      QString::fromStdString (filename),
                                      QString::fromStdString (dirname),
                                      QString::fromStdString (multimode));

  std::list<std::string> retval;

  for (const auto& s : lst)
    retval.push_back (s.toStdString ());

  return retval;
}

std::list<std::string>
qt_interpreter_events::input_dialog (const std::list<std::string>& prompt,
                                     const std::string& title,
                                     const std::list<float>& nr,
                                     const std::list<float>& nc,
                                     const std::list<std::string>& defaults)
{
  QStringList lst
    = m_uiwidget_creator.input_dialog (make_qstring_list (prompt),
                                       QString::fromStdString (title),
                                       std_list_to_qt_list<float> (nr),
                                       std_list_to_qt_list<float> (nc),
                                       make_qstring_list (defaults));
  std::list<std::string> retval;

  for (const auto& s : lst)
    retval.push_back (s.toStdString ());

  return retval;
}

std::pair<std::list<int>, int>
qt_interpreter_events::list_dialog (const std::list<std::string>& list,
                                    const std::string& mode,
                                    int width, int height,
                                    const std::list<int>& initial,
                                    const std::string& name,
                                    const std::list<std::string>& prompt,
                                    const std::string& ok_string,
                                    const std::string& cancel_string)
{
  QPair<QIntList, int> result
    = m_uiwidget_creator.list_dialog (make_qstring_list (list),
                                      QString::fromStdString (mode),
                                      width, height,
                                      std_list_to_qt_list<int> (initial),
                                      QString::fromStdString (name),
                                      make_qstring_list (prompt),
                                      QString::fromStdString (ok_string),
                                      QString::fromStdString (cancel_string));

  QIntList& lst = result.first;
  return std::pair<std::list<int>, int> (std::list<int> (lst.begin (),
                                                         lst.end ()),
                                         result.second);
}

std::string
qt_interpreter_events::question_dialog (const std::string& msg,
                                        const std::string& title,
                                        const std::string& btn1,
                                        const std::string& btn2,
                                        const std::string& btn3,
                                        const std::string& btndef)
{
  QString icon = "quest";
  QStringList buttons;
  QStringList role;

  // Must use ResetRole which is left-aligned for all OS and WM.
  role << "ResetRole" << "ResetRole" << "ResetRole";

  buttons << QString::fromStdString (btn1);
  if (btn2 == "")
    role.removeAt (0);
  else
    buttons << QString::fromStdString (btn2);
  buttons << QString::fromStdString (btn3);

  QString answer
    = m_uiwidget_creator.message_dialog (QString::fromStdString (msg),
                                         QString::fromStdString (title),
                                         icon, buttons,
                                         QString::fromStdString (btndef),
                                         role);

  return answer.toStdString ();
}

void
qt_interpreter_events::update_path_dialog ()
{
  Q_EMIT update_path_dialog_signal ();
}

void
qt_interpreter_events::show_preferences ()
{
  Q_EMIT show_preferences_signal ();
}

void
qt_interpreter_events::apply_preferences ()
{
  Q_EMIT apply_new_settings ();
}

void
qt_interpreter_events::show_terminal_window ()
{
  Q_EMIT show_terminal_window_signal ();
}

bool
qt_interpreter_events::show_documentation (const std::string& file)
{
  Q_EMIT show_documentation_signal (QString::fromStdString (file));

  return true;
}

void
qt_interpreter_events::show_file_browser ()
{
  Q_EMIT show_file_browser_signal ();
}

void
qt_interpreter_events::show_command_history ()
{
  Q_EMIT show_command_history_signal ();
}

void
qt_interpreter_events::show_workspace ()
{
  Q_EMIT show_workspace_signal ();
}

void
qt_interpreter_events::show_community_news (int serial)
{
  Q_EMIT show_community_news_signal (serial);
}

void
qt_interpreter_events::show_release_notes ()
{
  Q_EMIT show_release_notes_signal ();
}

bool
qt_interpreter_events::edit_file (const std::string& file)
{
  Q_EMIT edit_file_signal (QString::fromStdString (file));

  return true;
}

void
qt_interpreter_events::edit_variable (const std::string& expr,
                                      const octave_value& val)
{
  // INTERPRETER THREAD

  // Send what the variable editor shows, never an object (bug #67821).

  interpreter& interp = __get_interpreter__ ();

  Q_EMIT edit_variable_signal (QString::fromStdString (expr),
                               make_variable_editor_data (interp, expr, val));
}

void
qt_interpreter_events::executing_finish_script (bool active)
{
  std::unique_lock lock (m_readline_mutex);
  m_executing_finish_script = active;
}

bool
qt_interpreter_events::confirm_shutdown ()
{
  std::unique_lock autolock (m_shutdown_mutex);
  if (m_readline_shutting_down.load ())
    return true;

  m_shutdown_decision.reset ();
  Q_EMIT confirm_shutdown_signal ();

  // The GUI can close while finish.m runs or while the dialog is queued.
  // Once its event loop has ended it cannot answer a confirmation request.
  while (! m_shutdown_decision.has_value ()
         && ! m_readline_shutting_down.load ())
    m_shutdown_cond.wait (&m_shutdown_mutex);

  return m_shutdown_decision.value_or (true);
}

bool
qt_interpreter_events::prompt_new_edit_file (const std::string& file)
{
  gui_settings settings;

  if (settings.bool_value (ed_create_new_file))
    return true;

  std::string abs_fname = sys::env::make_absolute (file);

  QStringList btn;
  QStringList role;
  role << "YesRole" << "RejectRole";
  btn << tr ("Create") << tr ("Cancel");

  QString answer = m_uiwidget_creator.message_dialog
    (tr ("File\n%1\ndoes not exist.  Do you want to create it?").
     arg (QString::fromStdString (abs_fname)),
     tr ("Octave Editor"), "quest", btn, tr ("Create"), role);

  return (answer == tr ("Create"));
}

// Prompt to allow file to be run by setting cwd (or if
// addpath_option==true, alternatively setting the path).

int
qt_interpreter_events::debug_cd_or_addpath_error (const std::string& file,
                                                  const std::string& dir,
                                                  bool addpath_option)
{
  int retval = -1;

  QString qdir = QString::fromStdString (dir);
  QString qfile = QString::fromStdString (file);
  QString msg
    = (addpath_option
       ? tr ("The file %1 does not exist in the load path.  To run or debug the function you are editing, you must either change to the directory %2 or add that directory to the load path.").arg (qfile).arg (qdir)
       : tr ("The file %1 is shadowed by a file with the same name in the load path.  To run or debug the function you are editing, change to the directory %2.").arg (qfile).arg (qdir));

  QString title = tr ("Change Directory or Add Directory to Load Path");

  QString cd_txt = tr ("&Change Directory");
  QString addpath_txt = tr ("&Add Directory to Load Path");
  QString cancel_txt = tr ("Cancel");

  QStringList btn;
  QStringList role;
  btn << cd_txt;
  role << "YesRole";
  if (addpath_option)
    {
      btn << addpath_txt;
      role << "AcceptRole";
    }
  btn << cancel_txt;
  role << "RejectRole";

  QString result
    = m_uiwidget_creator.message_dialog (msg, title, "quest", btn,
                                         cancel_txt, role);

  if (result == cd_txt)
    retval = 1;
  else if (result == addpath_txt)
    retval = 2;

  return retval;
}

uint8NDArray
qt_interpreter_events::get_named_icon (const std::string& name)
{
  std::unique_lock autolock (m_mutex);

  Q_EMIT get_named_icon_signal (QString::fromStdString (name));

  // Wait for result.
  wait ();

  uint8NDArray empty_img;

  QIcon icon = m_result.value<QIcon> ();

  if (icon.isNull ())
    return empty_img;

  QImage img = icon.pixmap (QSize (32, 32)).toImage ();

  if (img.format () != QImage::Format_ARGB32_Premultiplied)
    return empty_img;

  dim_vector dims (img.height (), img.width (), 4);

  uint8NDArray retval (dims, 0);

  uint8_t *bits = img.bits ();

  for (int i = 0; i < img.height (); i++)
    {
      for (int j = 0; j < img.width (); j++)
        {
          retval(i, j, 2) = bits[0];
          retval(i, j, 1) = bits[1];
          retval(i, j, 0) = bits[2];
          retval(i, j, 3) = bits[3];

          bits += 4;
        }
    }

  return retval;
}

void
qt_interpreter_events::get_named_icon_slot (const QString& name)
{
  std::unique_lock autolock (m_mutex);

  gui_settings settings;

  m_result = QVariant::fromValue (settings.icon (name));

  wake_all ();
}

std::string
qt_interpreter_events::gui_preference (const std::string& key,
                                       const std::string& value)
{
  QString pref_value;

  std::unique_lock autolock (m_mutex);

  // Emit the signal for changing or getting a preference
  Q_EMIT gui_preference_signal (QString::fromStdString (key),
                                QString::fromStdString (value));

  // Wait for response (pref_value).
  wait ();

  QString pref = m_result.toString ();

  return pref.toStdString ();
}

bool
qt_interpreter_events::copy_image_to_clipboard (const std::string& file)
{
  Q_EMIT copy_image_to_clipboard_signal (QString::fromStdString (file), true);

  return true;
}

void
qt_interpreter_events::focus_window (const std::string win_name)
{
  Q_EMIT focus_window_signal (QString::fromStdString (win_name));
}

void
qt_interpreter_events::execute_command_in_terminal (const std::string& command)
{
  Q_EMIT execute_command_in_terminal_signal (QString::fromStdString (command));
}

std::string
qt_interpreter_events::get_input_from_terminal (const std::string& prompt)
{
  std::string retval;

  if (m_octave_qobj.experimental_terminal_widget ()
      && m_octave_qobj.have_terminal_window ())
    {
      // currently only works with experimental terminal widget
      std::unique_lock autolock (m_mutex);

      Q_EMIT get_input_from_terminal_signal (QString::fromStdString (prompt));

      // Wait for user input
      wait ();

      QString input_line = m_result.toString ();

      return input_line.toStdString ();
    }

  return retval;
}

void
qt_interpreter_events::clear_command_window ()
{
  if (m_octave_qobj.experimental_terminal_widget ()
      && m_octave_qobj.have_terminal_window ())
    {
      std::unique_lock lock (m_output_mutex);
      flush_redirected_output (lock);
      queue_action ([this] () { Q_EMIT clear_command_window_signal (); });
    }
}

void qt_interpreter_events::finished_input_from_terminal (const QString& input)
{
  m_result = input;
  wake_all ();
}

#if defined (HAVE_QSCINTILLA) && ! defined (Q_OS_WIN32)

static constexpr std::size_t PTY_NAME_SIZE = 1024;
static constexpr std::size_t PTY_READ_SIZE = 4096;
static constexpr std::size_t EOF_BATCH_SIZE = 256;
static constexpr int INTERRUPT_DELAY_MS = 20;

static ssize_t
read_terminal (int fd, std::span<char> buf, std::size_t limit = SIZE_MAX)
{
  std::size_t count = std::min (buf.size (), limit);
  ssize_t n;
  do
    n = ::read (fd, buf.data (), count);
  while (n < 0 && errno == EINTR);

  return n;
}

static ssize_t
write_terminal (int fd, std::span<const char> buf)
{
  ssize_t n;
  do
    n = ::write (fd, buf.data (), buf.size ());
  while (n < 0 && errno == EINTR);

  return n;
}

// The shell opens its own blocking handle to the slave.  Both handles in
// Octave are nonblocking, including the one used to check for type-ahead.
struct qt_interpreter_events::terminal_input
{
  int master = -1;
  int slave = -1;
  QSocketNotifier *reader = nullptr;
  QSocketNotifier *writer = nullptr;
  std::string pending;
  std::size_t offset = 0;
  std::deque<readline_input_event> keys;
  bool line_ended = false;  // Recorded even when the reply is hidden.
  bool keep_keys = true;
  bool interrupted = false;
  bool sending_eof = false;

  terminal_input () = default;
  OCTAVE_DISABLE_COPY_MOVE (terminal_input)

  ~terminal_input ()
  {
    if (master >= 0)
      ::close (master);
    if (slave >= 0)
      ::close (slave);
  }

  bool open ()
  {
#if defined (HAVE_OPENPTY)
    int m, s;
    if (::openpty (&m, &s, nullptr, nullptr, nullptr) < 0)
      return false;
    master = m;
    slave = s;
#else
    master = ::posix_openpt (O_RDWR | O_NOCTTY);
    if (master < 0 || ::grantpt (master) < 0 || ::unlockpt (master) < 0)
      return false;
    const char *name = ::ptsname (master);
    if (! name)
      return false;
    slave = ::open (name, O_RDWR | O_NOCTTY);
    if (slave < 0)
      return false;
#endif

    for (int fd : {master, slave})
      {
        int flags = ::fcntl (fd, F_GETFL);
        if (flags < 0 || ::fcntl (fd, F_SETFD, FD_CLOEXEC) < 0
            || ::fcntl (fd, F_SETFL, flags | O_NONBLOCK) < 0)
          return false;
      }
    return true;
  }

  std::string start ()
  {
    std::array<char, PTY_NAME_SIZE> name;
    struct termios mode;
    if (! open () || ::ttyname_r (slave, name.data (), name.size ()) != 0
        || ::tcgetattr (slave, &mode) < 0)
      return {};

    struct winsize size {};
    size.ws_row = command_editor::terminal_rows ();
    size.ws_col = command_editor::terminal_cols ();
    ::ioctl (slave, TIOCSWINSZ, &size);

    mode.c_cc[VERASE] = '\b';
    mode.c_oflag &= ~ONLCR;
    mode.c_oflag |= ONLRET;  // Reset the tab column on LF without emitting CR.
    // The driver echoes one backspace per column when erasing a tab.
    // Expand tabs in the echo only.  The child still reads a tab.
#if defined (OXTABS)
    mode.c_oflag |= OXTABS;
#elif defined (TAB3)
    mode.c_oflag |= TAB3;
#endif
    mode.c_iflag &= ~IXON;
#if defined (IUTF8)
    mode.c_iflag |= IUTF8;
#endif
#if defined (ECHOCTL)
    mode.c_lflag &= ~ECHOCTL;
#endif
    if (::tcsetattr (slave, TCSANOW, &mode) < 0)
      return {};

    return name.data ();
  }

  bool wants_write () const
  {
    return sending_eof || (! interrupted && ! pending.empty ());
  }

  // A paste can fill the terminal.  Resume when writable so the GUI thread
  // can still process events while the child is busy.
  void send ()
  {
    if (! interrupted && offset < pending.size ())
      {
        auto bytes = std::span (pending).subspan (offset);
        ssize_t n = write_terminal (master, bytes);

        if (n > 0)
          offset += n;
        else if (n == 0 || (errno != EAGAIN && errno != EWOULDBLOCK))
          discard (false);
      }

    if (offset == pending.size ())
      {
        pending.clear ();
        offset = 0;
      }
    if (writer)
      writer->setEnabled (wants_write ());
  }

  void discard (bool interrupt)
  {
    pending.clear ();
    offset = 0;
    keys.clear ();
    line_ended = false;
    interrupted = interrupt;
    keep_keys = interrupt;
    sending_eof = false;
    ::tcflush (slave, TCIFLUSH);
  }

  // Each canonical read consumes an EOF.  Keep supplying them as the terminal
  // becomes writable.  Hanging up a blocked read immediately can give the
  // child an I/O error instead of EOF.
  void end_input (bool gui_closing)
  {
    if (! sending_eof)
      discard (false);

    struct termios mode;
    if (! gui_closing && ::tcgetattr (slave, &mode) == 0
        && (mode.c_lflag & ICANON) && mode.c_cc[VEOF] != _POSIX_VDISABLE)
      {
        sending_eof = true;
        if (offset == 0)
          pending.assign (EOF_BATCH_SIZE, mode.c_cc[VEOF]);
        send ();
        return;
      }

    // In raw mode, or when the event loop has stopped, hang up stdin.
    sending_eof = false;
    if (reader)
      {
        reader->setEnabled (false);
        writer->setEnabled (false);
      }
    if (master >= 0)
      ::close (std::exchange (master, -1));
  }

  bool echoing (struct termios& mode) const
  {
    return ::tcgetattr (slave, &mode) == 0 && (mode.c_lflag & ECHO)
           && (mode.c_lflag & ICANON);
  }

  // A new line can be type-ahead after a complete reply has been read.
  bool previous_line_read () const
  {
    if (! line_ended || ! pending.empty ())
      return false;

    // FIONREAD can miss a line written a moment ago.
    // On Linux, poll first lets the driver process pending input.
    struct pollfd fds = {slave, POLLIN, 0};
    return ::poll (&fds, 1, 0) == 0;
  }

  void write (readline_input_event event)
  {
    if (master < 0 || sending_eof)
      return;

    if (previous_line_read ())
      {
        keys.clear ();
        keep_keys = true;
      }

    line_ended = event.text.ends_with ('\r') || event.text.ends_with ('\n');
    pending += event.text;
    struct termios mode;
    if (keep_keys && echoing (mode))
      keys.push_back (std::move (event));
    else
      {
        keys.clear ();
        keep_keys = false;
      }
    send ();
  }

  // Read whole lines, including empty EOF records.  If we are feeding the
  // reference terminal, drain it between writes so neither the input buffer
  // nor the echo limits the size of a paste.
  std::optional<std::string> unread (struct termios mode, std::size_t limit,
                                     std::string_view replay = {})
  {
    std::string bytes;
    std::array<char, PTY_READ_SIZE> buf;
    bool lines = true;
    for (;;)
      {
        ssize_t n = read_terminal (slave, buf);
        if (n > 0)
          bytes.append (buf.data (), n);
        else if (n == 0 && lines)
          bytes += '\0';
        else if (n < 0 && errno != EAGAIN && errno != EWOULDBLOCK)
          return {};
        else if (! replay.empty ())
          {
            // The reference has no other reader or writer.
            // Each pass must make progress without waiting for a Qt event.
            while (read_terminal (master, buf) > 0)
              ;

            n = write_terminal (master, replay);
            if (n <= 0)
              return {};
            replay.remove_prefix (n);
          }
        else if (lines)
          {
            // Make any unfinished line readable.
            lines = false;
            mode.c_lflag &= ~(ICANON | ECHO);
            mode.c_cc[VMIN] = mode.c_cc[VTIME] = 0;
            if (::tcsetattr (slave, TCSANOW, &mode) < 0)
              return {};
          }
        else
          return bytes;

        // Each EOF requires a keystroke, so bound zero-length reads too.
        if (bytes.size () > limit)
          return {};
      }
  }

  // Preserve the original Readline events only if the command left the input
  // untouched.  Let the terminal driver handle editing, quoting and EOF on a
  // private copy, without sending any bytes to the child.
  bool untouched ()
  {
    struct termios mode;
    if (keys.empty () || ! echoing (mode))
      return false;
    if (interrupted)
      return true;  // Nothing since Ctrl-C has been sent yet.

    // The tail still waiting for a writable master was never available to the
    // child.  Compare only the prefix that reached the terminal.
    std::size_t total = 0;
    for (const auto& key : keys)
      total += key.text.size ();
    std::size_t unsent = pending.size () - offset;
    if (unsent >= total)
      return unsent == total;

    std::size_t sent = total - unsent;
    auto left = unread (mode, sent);
    if (! left || left->empty ())
      return false;

    terminal_input reference;
    if (! reference.open ()
        || ::tcsetattr (reference.slave, TCSANOW, &mode) < 0)
      return false;

    std::string replay;
    replay.reserve (sent);
    for (const auto& key : keys)
      {
        replay.append (key.text, 0, sent - replay.size ());
        if (replay.size () == sent)
          break;
      }
    return reference.unread (mode, sent, replay) == left;
  }
};

std::string
qt_interpreter_events::child_terminal (bool active)
{
  if (! active)
    {
      std::shared_ptr<terminal_input> input;
      {
        std::unique_lock lock (m_readline_mutex);
        input = std::move (m_child_input);
        if (! input)
          return {};
        if (input->reader)
          input->reader->deleteLater ();
        if (input->untouched ())
          for (auto& key : input->keys)
            queue_for_readline (std::move (key));
      }

      std::unique_lock lock (m_output_mutex);
      drain_terminal_echo (lock);
      m_terminal_fd = -1;
      return {};
    }

  if (! m_octave_qobj.experimental_terminal_widget ()
      || ! m_octave_qobj.is_gui_app ()
      || ! m_octave_qobj.have_terminal_window ())
    return {};

  auto input = std::make_shared<terminal_input> ();
  std::string name = input->start ();
  if (name.empty ())
    return {};

  {
    std::unique_lock lock (m_readline_mutex);
    if (m_readline_quit || m_readline_eof)
      return "/dev/null";
    std::unique_lock output_lock (m_output_mutex);
    m_terminal_fd = input->master;
    m_child_input = input;
  }

  // The GUI owns the notifiers.  Never wait for its event loop here.
  // A short command may have finished before this request is delivered.
  QMetaObject::invokeMethod (this, [this, weak = std::weak_ptr (input)] ()
  {
    std::unique_lock lock (m_readline_mutex);
    auto terminal = weak.lock ();
    if (! terminal || terminal != m_child_input || terminal->master < 0)
      return;

    int fd = terminal->master;
    auto *reader = new QSocketNotifier (fd, QSocketNotifier::Read, this);
    terminal->reader = reader;
    terminal->writer = new QSocketNotifier (fd, QSocketNotifier::Write, reader);
    terminal->writer->setEnabled (terminal->wants_write ());

    // Hold the descriptors until the notifiers have been unregistered.
    connect (reader, &QSocketNotifier::activated, reader, [this, terminal] ()
    {
      std::unique_lock guard (m_output_mutex);
      if (m_terminal_fd == terminal->master)
        drain_terminal_echo (guard);
    });
    connect (terminal->writer, &QSocketNotifier::activated, reader,
             [this, terminal] ()
    {
      std::unique_lock guard (m_readline_mutex);
      if (m_child_input != terminal)
        return;

      if (terminal->sending_eof)
        {
          std::unique_lock output_lock (m_output_mutex);
          terminal->end_input (false);
          m_terminal_fd = terminal->master;
        }
      else
        terminal->send ();
    });
  }, Qt::QueuedConnection);

  return name;
}

// The terminal echoes a line before the child can read it.
// Keep that order when the child's response arrives on a separate output pipe.
void
qt_interpreter_events::drain_terminal_echo (std::unique_lock<QMutex>& lock)
{
  // A background job can keep writing to the slave.  Limit each drain to one
  // output queue's worth, even if the terminal never goes idle.
  int fd = m_terminal_fd;
  unsigned int generation = m_output_generation;
  std::array<char, PTY_READ_SIZE> buf;
  std::size_t remaining = MAX_OUTPUT_BYTES;
  while (fd >= 0 && fd == m_terminal_fd && remaining > 0
         && ! m_output_closed && generation == m_output_generation)
    {
      ssize_t n = read_terminal (fd, buf, remaining);
      if (n <= 0)
        break;

      remaining -= n;
      queue_output (lock, std::string_view (buf.data (), n),
                    console_lexer::Input, generation);
    }
}

#endif

void
qt_interpreter_events::readline_begin (const std::string& prompt)
{
  {
    std::unique_lock autolock (m_readline_mutex);
    // A Ctrl-D typed during execution can be read by kbhit, but must never
    // signal EOF at the next prompt.  A partial raw key is also owned by kbhit
    // (e.g., the trailing bytes of UTF-8 or an arrow).
    std::ranges::for_each (m_readline_input_queue, translate_typeahead_eof);
    m_raw_key_bytes.clear ();
    m_readline_session_active = true;
  }

  post_console_action ([this, prompt = QString::fromStdString (prompt)] ()
                       { Q_EMIT readline_begin_signal (prompt); });
}

void
qt_interpreter_events::readline_redisplay (const std::string& prompt,
                                           const std::string& line,
                                           int point)
{
  post_console_action ([this, prompt = QString::fromStdString (prompt),
                        line = QString::fromStdString (line), point] ()
                       { Q_EMIT readline_redisplay_signal (prompt, line, point); });
}

void
qt_interpreter_events::readline_cursor_moved (int point)
{
  post_console_action ([this, point] ()
                       { Q_EMIT readline_cursor_moved_signal (point); });
}

void
qt_interpreter_events::readline_display_matches
  (const std::vector<std::string>& matches)
{
  QStringList qmatches;
  qmatches.reserve (static_cast<int> (matches.size ()));
  for (const std::string& match : matches)
    qmatches.append (QString::fromStdString (match));

  // Read the current layout on the interpreter thread before queuing the list.
  int cols = command_editor::terminal_cols ();
  int width = octave_rl_completion_display_width ();
  if (width >= 0 && width <= cols)
    cols = width;
  // Like Readline, never let the columns of matches fill the whole width.
  // A width of zero then gives one match per line.
  cols = std::max (0, cols - 1);

  bool horizontal = octave_rl_print_completions_horizontally ();
  post_console_action
    ([this, matches = std::move (qmatches), cols, horizontal] ()
     { Q_EMIT readline_display_matches_signal (matches, cols, horizontal); });
}

void
qt_interpreter_events::readline_end (const std::string& final_line,
                                     bool accepted,
                                     bool interrupted)
{
  {
    std::unique_lock autolock (m_readline_mutex);

    m_readline_session_active = false;
    // Mouse positions and selections belong to this prompt.
    std::erase_if (m_readline_input_queue, [] (const readline_input_event& e)
                   { return e.type == readline_input_event::kind::edit_range; });
    if (accepted)
      m_readline_line_cancelled = false;
  }

  if (m_readline_shutting_down.load ())
    return;

  {
    std::unique_lock autolock (m_readline_end_mutex);

    if (m_readline_shutting_down.load ())
      return;

    m_readline_end_finished = false;
  }

  post_console_action ([this, line = QString::fromStdString (final_line),
                        interrupted] ()
                       { Q_EMIT readline_end_signal (line, interrupted); });

  {
    std::unique_lock autolock (m_readline_end_mutex);

    while (! m_readline_end_finished && ! m_readline_shutting_down.load ())
      m_readline_end_cond.wait (&m_readline_end_mutex);
  }
}

void
qt_interpreter_events::finish_readline_end ()
{
  std::unique_lock autolock (m_readline_end_mutex);
  m_readline_end_finished = true;
  m_readline_end_cond.wakeAll ();
}

bool
qt_interpreter_events::readline_input_available (bool more_input)
{
  std::unique_lock autolock (m_readline_mutex);
  if (m_readline_input_queue.empty ())
    return more_input && (m_readline_eof || m_readline_quit);

  return (more_input
          || (m_readline_input_queue.front ().type
              == readline_input_event::kind::keys));
}

readline_input_event
qt_interpreter_events::readline_wait_for_input (int timeout_ms,
                                                bool defer_paste)
{
  std::unique_lock autolock (m_readline_mutex);

  while (m_readline_input_queue.empty () && ! m_readline_eof
         && ! m_readline_quit)
    {
      QScopedValueRollback<bool> waiting (m_readline_waiting, true);
      if (timeout_ms < 0)
        m_readline_cond.wait (&m_readline_mutex);
      else if (! m_readline_cond.wait
               (&m_readline_mutex,
                static_cast<unsigned long> (timeout_ms)))
        break;
    }

  if (m_readline_eof)
    return {readline_input_event::kind::end_of_input, {}};

  if (m_readline_quit)
    return {readline_input_event::kind::quit, {}};

  if (m_readline_input_queue.empty ())
    return {};

  auto type = m_readline_input_queue.front ().type;
  if (defer_paste && (type == readline_input_event::kind::paste
                      || type == readline_input_event::kind::edit_range))
    return {readline_input_event::kind::deferred_paste, {}};

  readline_input_event event = std::move (m_readline_input_queue.front ());
  m_readline_input_queue.pop_front ();
  return event;
}

bool
qt_interpreter_events::acknowledge_readline_quit ()
{
  std::unique_lock lock (m_readline_mutex);
  return std::exchange (m_readline_quit, false) && ! m_readline_eof;
}

int
qt_interpreter_events::readline_read_key (int timeout_ms)
{
  std::unique_lock autolock (m_readline_mutex);

  QDeadlineTimer deadline (timeout_ms);

  while (m_raw_key_bytes.empty ())
    {
      if (m_readline_eof)
        return 0;

      auto it = std::ranges::find_if (m_readline_input_queue, is_keystroke);

      if (it != m_readline_input_queue.end ())
        {
          m_raw_key_bytes.assign (it->text.begin (), it->text.end ());
          m_readline_input_queue.erase (it);
          break;
        }

      if (deadline.hasExpired ())
        return -1;

      // Check for Ctrl-C before taking a key typed for the next prompt,
      // even if the wait timed out while reacquiring the mutex.
      QScopedValueRollback<std::optional<bool>>
        waiting (m_raw_key_cancelled, false);
      bool woken = m_readline_cond.wait (&m_readline_mutex, deadline);
      if (*m_raw_key_cancelled)
        throw interrupt_exception ();
      if (! woken)
        return -1;
    }

  int key = static_cast<unsigned char> (m_raw_key_bytes.front ());
  m_raw_key_bytes.pop_front ();
  return key;
}

void
qt_interpreter_events::enqueue_readline_input (readline_input_event event)
{
  std::unique_lock autolock (m_readline_mutex);
  if (m_readline_eof
      || (! m_readline_session_active
          && (is_interrupt_key (event)
              || event.type == readline_input_event::kind::edit_range)))
    return;

#if defined (HAVE_QSCINTILLA) && ! defined (Q_OS_WIN32)
  if (m_child_input
      && (is_keystroke (event)
          || event.type == readline_input_event::kind::paste))
    {
      m_child_input->write (std::move (event));
      return;
    }
#endif

  // Between prompts, kbhit and pause can read Ctrl-D.  Keys queued then
  // are translated when the next session begins.
  if (m_readline_session_active)
    translate_typeahead_eof (event);

  queue_for_readline (std::move (event));
  m_readline_cond.wakeAll ();
}

// Caller holds m_readline_mutex.  Split a paste only after deciding who
// owns it.  Otherwise a child can exit between lines and the remaining
// replies can be executed as Octave commands.
void
qt_interpreter_events::queue_for_readline (readline_input_event event)
{
  using kind = readline_input_event::kind;
  if (event.type == kind::paste
      && ! event.replace_from && ! event.replace_length)
    {
      // Keep each newline with its line, including empty lines.
      std::size_t start = 0;
      for (;;)
        {
          std::size_t end = event.text.find ('\n', start);
          if (end == std::string::npos || end + 1 == event.text.size ())
            break;
          m_readline_input_queue.push_back
            ({kind::paste, event.text.substr (start, end + 1 - start)});
          start = end + 1;
        }
      event.text.erase (0, start);
    }

  m_readline_input_queue.push_back (std::move (event));
}

void
qt_interpreter_events::post_readline_key (int key)
{
  enqueue_readline_input ({readline_input_event::kind::keys,
                           std::string (1, static_cast<char> (key))});
}

void
qt_interpreter_events::post_readline_text (const QString& text)
{
  if (text.isEmpty ())
    return;

  std::string bytes = text.toStdString ();
  bool ascii = std::ranges::all_of
    (bytes, [] (char c) { return static_cast<unsigned char> (c) < 0x80; });
  using kind = readline_input_event::kind;
  enqueue_readline_input ({ascii ? kind::keys : kind::typed_text,
                           std::move (bytes)});
}

void
qt_interpreter_events::insert_readline_text (const QString& text, int from,
                                             int length)
{
  enqueue_readline_input ({readline_input_event::kind::paste,
                           text.toStdString (), from, length});
}

void
qt_interpreter_events::edit_readline_range (const QString& line, int start,
                                            int length)
{
  enqueue_readline_input ({readline_input_event::kind::edit_range,
                           line.toStdString (), start, length});
}

void
qt_interpreter_events::discard_readline_input ()
{
  m_readline_input_queue.clear ();
  m_raw_key_bytes.clear ();
}

bool
qt_interpreter_events::readline_line_cancelled ()
{
  std::unique_lock lock (m_readline_mutex);
  return std::exchange (m_readline_line_cancelled, std::nullopt).value_or (false);
}

void
qt_interpreter_events::interrupt_interpreter ()
{
  std::unique_lock lock (m_readline_mutex);
  discard_readline_input ();

#if defined (HAVE_QSCINTILLA) && ! defined (Q_OS_WIN32)
  if (m_child_input && ! m_child_input->sending_eof)
    {
      // Let the shell handle SIGINT before sending the next keystrokes.
      // If it exits, these stay with Readline.  Programs that ignore the
      // interrupt (e.g., TeX) must still be able to read an answer.
      m_child_input->discard (true);
      QTimer::singleShot (INTERRUPT_DELAY_MS, this,
                          [this, weak = std::weak_ptr (m_child_input)] ()
      {
        std::unique_lock guard (m_readline_mutex);
        auto input = weak.lock ();
        if (input && input == m_child_input && input->interrupted)
          {
            input->interrupted = false;
            input->send ();
          }
      });
    }
#endif

  // Choose one delivery mechanism under the same lock as the wait.
  // A signal sent as well as an edit cancellation could reach the next
  // prompt after this one had already unwound.
  if (m_readline_line_cancelled.has_value ())
    m_readline_line_cancelled = true;
  else if (m_raw_key_cancelled.has_value ())
    {
      m_raw_key_cancelled = true;
      m_readline_cond.wakeAll ();
    }
  else if (m_readline_waiting)
    {
      m_readline_input_queue.push_back ({readline_input_event::kind::keys,
                                         "\003"});
      m_readline_cond.wakeAll ();
    }
  else
    {
      // While a command runs, the CLI's terminal driver echoes Ctrl-C.
      // Queue the echo before any cleanup output and the REPL's newline.
      if (! m_readline_session_active)
        post_console_action ([this] ()
                             { Q_EMIT interpreter_output_signal ("^C"); });

      m_octave_qobj.interpreter_qobj ()->interrupt ();
    }
}

void
qt_interpreter_events::request_terminal_quit (bool gui_closing)
{
  std::unique_lock lock (m_readline_mutex);
  if (m_readline_eof)
    return;

  discard_readline_input ();
#if defined (HAVE_QSCINTILLA) && ! defined (Q_OS_WIN32)
  // Release readers without interrupting a command that is still running.
  if (m_child_input)
    {
      std::unique_lock output_lock (m_output_mutex);
      m_child_input->end_input (gui_closing);
      m_terminal_fd = m_child_input->master;
    }
#endif
  if (gui_closing)
    m_readline_eof = true;
  else
    m_readline_quit = true;
  m_readline_cond.wakeAll ();

  if (! gui_closing)
    {
      // A prompt can claim the close directly, even from a blocking getc.
      // Otherwise the interpreter handles it when it next processes events.
      lock.unlock ();
      m_octave_qobj.interpreter_event ([] (interpreter& interp)
      {
        // Leaving debug> drains its queue from a destructor.  Leave the
        // request for the next prompt instead of throwing exit_exception there.
        if (! interp.get_evaluator ().in_debug_repl ()
            && interp.get_event_manager ().acknowledge_readline_quit ())
          interp.quit (0, false, false);
      });
    }
  else if (! m_readline_waiting && ! m_executing_finish_script)
    {
      std::unique_lock shutdown_lock (m_shutdown_mutex);
      if (m_shutdown_decision.has_value ())
        {
          // Publish the interrupt before releasing the prompt or a blocked
          // writer.  The signal watcher may run after the command finishes.
          record_shutdown_interrupt ();
          m_octave_qobj.interpreter_qobj ()->interrupt ();
        }
    }
}

void
qt_interpreter_events::post_readline_eof ()
{
  std::unique_lock autolock (m_readline_mutex);
  m_readline_input_queue.clear ();
  m_raw_key_bytes.clear ();
  m_readline_eof = true;
  m_readline_cond.wakeAll ();
}

void
qt_interpreter_events::readline_shutdown_input ()
{
  {
    std::unique_lock autolock (m_shutdown_mutex);
    m_readline_shutting_down.store (true);
    m_shutdown_cond.wakeAll ();
  }

  post_readline_eof ();

  {
    std::unique_lock lock (m_output_mutex);
    if (QThread::currentThread () == thread ())
      {
        // aboutToQuit: Qt may never deliver another event.
        m_output_closed = true;
        m_output_space.wakeAll ();
      }
    else
      {
        // Normal shutdown, after exit hooks and before teardown.  Let the GUI
        // finish displaying its output while its event loop is live.  A child
        // process may keep writing after the exit hooks return.  Wait through
        // the bytes already produced, even if more follow.
        flush_redirected_output (lock);
        if (m_delivery_scheduled && ! m_output_closed)
          {
            queue_action ([this] ()
            {
              std::unique_lock guard (m_output_mutex);
              m_output_drained = true;
              m_output_space.wakeAll ();
            });
            while (! m_output_drained && ! m_output_closed)
              m_output_space.wait (&m_output_mutex);
          }
      }
  }

  {
    std::unique_lock autolock (m_readline_end_mutex);
    m_readline_end_finished = true;
    m_readline_end_cond.wakeAll ();
  }

  {
    std::unique_lock autolock (m_gui_ready_mutex);
    m_gui_ready = true;
    m_gui_ready_cond.wakeAll ();
  }
}

bool
qt_interpreter_events::wait_for_gui_ready (int timeout_ms)
{
  std::unique_lock autolock (m_gui_ready_mutex);
  if (! m_gui_ready)
    m_gui_ready_cond.wait (&m_gui_ready_mutex, timeout_ms);
  return m_gui_ready;
}

std::string
qt_interpreter_events::gui_startup_directory ()
{
  gui_settings settings;
  QString dir = (settings.bool_value (global_restore_ov_dir)
                 ? settings.string_list_value (mw_dir_list).value (0)
                 : settings.string_value (global_ov_startup_dir));
  QDir startup_dir (dir);
  return startup_dir.exists () ? startup_dir.path ().toStdString () : ".";
}

void
qt_interpreter_events::notify_gui_ready ()
{
  std::unique_lock autolock (m_gui_ready_mutex);
  m_gui_ready = true;
  m_gui_ready_cond.wakeAll ();
}

void
qt_interpreter_events::register_documentation (const std::string& file)
{
  Q_EMIT register_documentation_signal (QString::fromStdString (file));
}

void
qt_interpreter_events::unregister_documentation (const std::string& file)
{
  Q_EMIT unregister_documentation_signal (QString::fromStdString (file));
}

void
qt_interpreter_events::schedule_console_delivery ()
{
  // Caller holds m_output_mutex.
  if (! m_delivery_scheduled)
    {
      m_delivery_scheduled = true;
      QMetaObject::invokeMethod (this, [this] ()
      {
        deliver_console_item ();

        std::unique_lock lock (m_output_mutex);
        m_delivery_scheduled = false;
        if (! m_console_queue.empty ())
          schedule_console_delivery ();
      }, Qt::QueuedConnection);
    }
}

void
qt_interpreter_events::post_console_action (std::function<void ()> action)
{
  std::unique_lock lock (m_output_mutex);
  queue_action (std::move (action));
}

void
qt_interpreter_events::queue_action (std::function<void ()> action)
{
  m_console_queue.push_back ({{}, 0, std::move (action)});
  schedule_console_delivery ();
}

void
qt_interpreter_events::listen_for_output (self_listener& listener)
{
  std::unique_lock lock (m_output_mutex);
  m_output_listener = &listener;
  connect (&listener, &self_listener::ready_read, this,
           [this, &listener] (std::size_t index)
           {
             std::unique_lock guard (m_output_mutex);
             if (m_output_listener == &listener)
               drain_pipe (guard, index);
           }, Qt::DirectConnection);
  connect (&listener, &self_listener::stopping, this, [this, &listener] ()
  {
    std::unique_lock guard (m_output_mutex);
    if (m_output_listener == &listener)
      m_output_listener = nullptr;
    m_output_space.wakeAll ();
  }, Qt::DirectConnection);
}

// A queued readiness notification may be stale.  Both the reader and the
// interpreter check and consume bytes under the mutex that orders the FIFO.
// Take a finite snapshot so a concurrent writer cannot prolong this flush.
void
qt_interpreter_events::drain_pipe (std::unique_lock<QMutex>& lock,
                                   std::size_t index,
                                   std::optional<unsigned int> generation)
{
  auto listener = m_output_listener;
  const auto& stream = listener->streams ()[index];
  qint64 end = stream.bytes_read + stream.available ();
#if defined (HAVE_QSCINTILLA) && ! defined (Q_OS_WIN32)
  drain_terminal_echo (lock);
#endif
  while (! m_output_closed && listener && m_output_listener == listener
         && (! generation || *generation == m_output_generation)
         && stream.bytes_read < end)
    {
      auto [tail, room] = output_buffer (0, stream.fd);
      if (! room)
        {
          wait_for_output_space (lock);
          continue;
        }

      int n = listener->read (index, *tail,
                              std::min<qint64> (room, end - stream.bytes_read));
      if (n <= 0)
        {
          if (n < 0)
            {
              m_output_listener = nullptr;
              m_output_space.wakeAll ();
            }
          return;
        }
      m_output_bytes += n;
    }
}

void
qt_interpreter_events::flush_redirected_output (std::unique_lock<QMutex>& lock,
                                                std::optional<unsigned int> generation)
{
  auto listener = m_output_listener;
  for (std::size_t i = 0; listener && m_output_listener == listener
       && i < listener->streams ().size (); ++i)
    drain_pipe (lock, i, generation);
}

// Return a batch with space for at least one byte.  All sources share the
// byte limit.  Also bound the number of draws when tiny writes alternate.
std::pair<QByteArray *, int>
qt_interpreter_events::output_buffer (int style, int fd)
{
  int room = MAX_OUTPUT_BYTES - m_output_bytes;
  if (room == 0)
    return {};

  if (! m_console_queue.empty ())
    {
      auto& tail = m_console_queue.back ();
      if (! tail.action && tail.style == style && tail.fd == fd
          && tail.bytes.size () < OUTPUT_BLOCK_SIZE)
        return {&tail.bytes,
                std::min<int> (room, OUTPUT_BLOCK_SIZE - tail.bytes.size ())};
    }

  auto& blocks = (fd < 0 ? m_interpreter_blocks : m_redirected_blocks);
  if (blocks == MAX_OUTPUT_BLOCKS)
    return {};
  m_console_queue.push_back ({{}, style, {}, fd});
  ++blocks;
  schedule_console_delivery ();
  return {&m_console_queue.back ().bytes, std::min (room, OUTPUT_BLOCK_SIZE)};
}

void
qt_interpreter_events::wait_for_output_space (std::unique_lock<QMutex>& lock)
{
  if (QThread::currentThread () == thread ())
    {
      // A GUI-thread writer can make room by drawing the oldest item.
      lock.unlock ();
      deliver_console_item ();
      lock.lock ();
    }
  else
    m_output_space.wait (&m_output_mutex);
}

void
qt_interpreter_events::post_output (std::string_view bytes, int style)
{
  std::unique_lock lock (m_output_mutex);
  const unsigned int generation = m_output_generation;
  flush_redirected_output (lock, generation);
  queue_output (lock, bytes, style, generation);
}

void
qt_interpreter_events::queue_output (std::unique_lock<QMutex>& lock,
                                     std::string_view bytes, int style,
                                     unsigned int generation)
{
  while (! bytes.empty () && generation == m_output_generation
         && ! m_output_closed)
    {
      auto [tail, room] = output_buffer (style, -1);
      if (! room)
        {
          wait_for_output_space (lock);
          continue;
        }

      int count = std::min<std::size_t> (bytes.size (), room);
      tail->append (bytes.data (), count);
      m_output_bytes += count;
      bytes.remove_prefix (count);
    }
}

void
qt_interpreter_events::deliver_console_item ()
{
  console_item next;
  {
    std::unique_lock lock (m_output_mutex);
    if (m_console_queue.empty ())  // Ctrl-C can discard a scheduled block.
      return;

    next = std::move (m_console_queue.front ());
    m_console_queue.pop_front ();
    if (! next.action)
      {
        auto& blocks = (next.fd < 0 ? m_interpreter_blocks
                                    : m_redirected_blocks);
        --blocks;
        m_output_bytes -= next.bytes.size ();
        if (m_output_bytes <= MAX_OUTPUT_BYTES / 2
            && m_interpreter_blocks <= MAX_OUTPUT_BLOCKS / 2
            && m_redirected_blocks <= MAX_OUTPUT_BLOCKS / 2)
          m_output_space.wakeAll ();
      }
  }

  if (next.action)
    next.action ();
  else if (next.fd >= 0)
    Q_EMIT redirected_output_signal (next.bytes, next.fd);
  else
    Q_EMIT interpreter_output_signal (next.bytes, next.style);
}

void
qt_interpreter_events::discard_console_output ()
{
  std::unique_lock lock (m_output_mutex);
  ++m_output_generation;
  std::erase_if (m_console_queue, [this] (const console_item& item)
  {
    if (item.action || item.fd >= 0)
      return false;
    --m_interpreter_blocks;
    m_output_bytes -= item.bytes.size ();
    return true;
  });
  m_output_space.wakeAll ();
}

void
qt_interpreter_events::interpreter_output (const std::string& msg)
{
  if (m_octave_qobj.experimental_terminal_widget ()
      && m_octave_qobj.have_terminal_window ())
    post_output (msg);
  else
    {
      // FIXME: is this the correct thing to do?
      std::cout << msg;
    }
}

void
qt_interpreter_events::display_exception (const execution_exception& ee,
    bool beep)
{
  // Bypass std::cerr only if it is not redirected, so that evalc can
  // capture the message.
  if (m_octave_qobj.experimental_terminal_widget ()
      && m_octave_qobj.have_terminal_window ()
      && std::cerr.rdbuf () == m_cerr_buf)
    {
      // Output the exception message
      std::ostringstream buf;
      ee.display (buf);
#if defined (HAVE_QSCINTILLA)
      post_output (buf.str (), console_lexer::Error);
#else
      post_output (buf.str (), 100);
#endif
    }
  else
    {
      if (beep)
        std::cerr << "\a";

      ee.display (std::cerr);
    }
}

void
qt_interpreter_events::gui_status_update (const std::string& feature,
    const std::string& status)
{
  Q_EMIT gui_status_update_signal (QString::fromStdString (feature),
                                   QString::fromStdString (status));
}

void
qt_interpreter_events::update_gui_lexer ()
{
  Q_EMIT update_gui_lexer_signal (true);
}

void
qt_interpreter_events::directory_changed (const std::string& dir)
{
  Q_EMIT directory_changed_signal (QString::fromStdString (dir));
}

void
qt_interpreter_events::file_remove (const std::string& old_name,
                                    const std::string& new_name)
{
  std::unique_lock autolock (m_mutex);

  // Emit the signal for the editor for closing the file if it is open
  Q_EMIT file_remove_signal (QString::fromStdString (old_name),
                             QString::fromStdString (new_name));

  // Wait for file removal to complete before continuing.
  wait ();
}

void
qt_interpreter_events::file_renamed (bool load_new)
{
  Q_EMIT file_renamed_signal (load_new);
}

void
qt_interpreter_events::set_workspace (bool top_level, bool debug,
                                      const symbol_info_list& syminfo,
                                      bool update_variable_editor)
{
  if (! top_level && ! debug)
    return;

  // Build the text that the workspace view shows here, in the interpreter
  // thread, and pass only that text to the GUI.  The size and display of
  // an object may run its own methods, and a value held by the GUI could
  // be the last reference to a handle object, so that its delete method
  // would run in the GUI thread (bug #67821).

  QString scopes;
  QStringList symbols;
  QStringList class_names;
  QStringList dimensions;
  QStringList values;
  QIntList complex_flags;

  // A method run for the size or display of an object may print.  Send that
  // output to a buffer that is then discarded, so that it does not appear in
  // the command window at every prompt.

  octave_stdout.flush ();
  std::cerr.flush ();

  std::stringbuf discarded_output;

  std::streambuf *old_out_buf = octave_stdout.rdbuf (&discarded_output);
  std::streambuf *old_err_buf = std::cerr.rdbuf (&discarded_output);

  unwind_action restore_output ([old_out_buf, old_err_buf] ()
                                {
                                  octave_stdout.rdbuf (old_out_buf);
                                  std::cerr.rdbuf (old_err_buf);
                                });

  for (const auto& sym : syminfo)
    {
      octave_value val = sym.value ();

      char storage = ' ';
      if (sym.is_formal ())
        storage = 'a';
      else if (sym.is_global ())
        storage = 'g';
      else if (sym.is_persistent ())
        storage = 'p';

      std::string dims_str;
      std::string value_str;

      try
        {
          // FIXME: fix size for objects, see kluge in ov.cc
          Matrix sz = val.size ();
          dim_vector dv = dim_vector::alloc (sz.numel ());
          for (octave_idx_type i = 0; i < dv.ndims (); i++)
            dv(i) = sz(i);

          dims_str = dv.str ();

          std::ostringstream buf;
          val.short_disp (buf);
          value_str = buf.str ();
        }
      catch (const execution_exception&)
        {
          // An error in a method of the object leaves its size and value
          // empty instead of interrupting the prompt.

          interpreter& interp = __get_interpreter__ ();

          interp.recover_from_exception ();
        }

      scopes.append (storage);
      symbols.append (QString::fromStdString (sym.name ()));
      class_names.append (QString::fromStdString (val.class_name ()));
      dimensions.append (QString::fromStdString (dims_str));
      values.append (QString::fromStdString (value_str));
      complex_flags.append (val.iscomplex ());
    }

  Q_EMIT set_workspace_signal (top_level, debug, scopes, symbols, class_names,
                               dimensions, values, complex_flags);

  if (update_variable_editor)
    Q_EMIT refresh_variable_editor_signal ();
}

void
qt_interpreter_events::clear_workspace ()
{
  Q_EMIT clear_workspace_signal ();
}

void
qt_interpreter_events::update_prompt (const std::string& prompt)
{
  Q_EMIT update_prompt_signal (QString::fromStdString (prompt));
}

void
qt_interpreter_events::set_history (const string_vector& hist)
{
  QStringList qt_hist;

  for (octave_idx_type i = 0; i < hist.numel (); i++)
    qt_hist.append (QString::fromStdString (hist[i]));

  Q_EMIT set_history_signal (qt_hist);
}

void
qt_interpreter_events::append_history (const std::string& hist_entry)
{
  Q_EMIT append_history_signal (QString::fromStdString (hist_entry));
}

void
qt_interpreter_events::clear_history ()
{
  Q_EMIT clear_history_signal ();
}

void
qt_interpreter_events::pre_input_event ()
{ }

void
qt_interpreter_events::post_input_event ()
{ }

void
qt_interpreter_events::enter_debugger_event (const std::string& /*fcn_name*/,
    const std::string& fcn_file_name,
    int line)
{
  if (fcn_file_name.empty ())
    return;

  insert_debugger_pointer (fcn_file_name, line);

  Q_EMIT enter_debugger_signal ();
}

void
qt_interpreter_events::execute_in_debugger_event (const std::string& file,
                                                  int line)
{
  delete_debugger_pointer (file, line);
}

void
qt_interpreter_events::exit_debugger_event ()
{
  Q_EMIT exit_debugger_signal ();
}

//! Display (if @c insert true) or remove the appropriate symbol for a
//! breakpoint in @c file at @c line with condition @c cond.

void
qt_interpreter_events::update_breakpoint (bool insert,
                                          const std::string& file,
                                          int line,
                                          const std::string& cond)
{
  Q_EMIT update_breakpoint_marker_signal (insert, QString::fromStdString (file),
                                          line, QString::fromStdString (cond));
}

void
qt_interpreter_events::insert_debugger_pointer (const std::string& file,
                                                int line)
{
  Q_EMIT insert_debugger_pointer_signal (QString::fromStdString (file), line);
}

void
qt_interpreter_events::delete_debugger_pointer (const std::string& file,
                                                int line)
{
  Q_EMIT delete_debugger_pointer_signal (QString::fromStdString (file), line);
}

void
qt_interpreter_events::confirm_shutdown_octave ()
{
  if (m_readline_shutting_down.load ())
    return;

  // The modal dialog runs a nested GUI event loop.
  bool decision = m_octave_qobj.confirm_shutdown ();

  std::unique_lock autolock (m_shutdown_mutex);
  m_shutdown_decision = decision;
  m_shutdown_cond.wakeAll ();
}

// If VALUE is empty, return current value of preference named by KEY.
//
// If VALUE is not empty, set preference named by KEY to VALUE return
// previous value.
//
// FIXME: should we have separate get and set functions?  With only
// one, we don't allow a preference value to be set to the empty
// string.

void
qt_interpreter_events::gui_preference_slot (const QString& key,
                                            const QString& value)
{
  std::unique_lock autolock (m_mutex);

  gui_settings settings;

  // We don't want to apply default value here.
  QString read_value = settings.value (key).toString ();

  // Some preferences need extra handling
  QString adjusted_value = gui_preference_adjust (key, value);

  if (! adjusted_value.isEmpty () && (read_value != adjusted_value))
    {
      // Change settings only for new, non-empty values
      settings.setValue (key, QVariant (adjusted_value));

      Q_EMIT settings_changed (true);   // true: changed by worker
    }

  m_result = read_value;

  wake_all ();
}

QString
qt_interpreter_events::gui_preference_adjust (const QString& key,
                                              const QString& value)
{
  // Immediately return if no new value is given.

  if (value.isEmpty ())
    return value;

  QString adjusted_value = value;

  if (key == ed_default_enc.settings_key ())
    {
      adjusted_value = adjusted_value.toUpper ();

      if (adjusted_value == "SYSTEM")
        adjusted_value =
          QString ("SYSTEM (") +
          QString (octave_locale_charset_wrapper ()).toUpper () +
          QString (")");
    }

  return adjusted_value;
}

OCTAVE_END_NAMESPACE(octave)
