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

#if ! defined (octave_qt_interpreter_events_h)
#define octave_qt_interpreter_events_h 1

#include "octave-config.h"

#include <atomic>
#include <deque>
#include <functional>
#include <iosfwd>
#include <list>
#include <memory>
#include <mutex>
#include <optional>
#include <string>
#include <string_view>
#include <utility>
#include <vector>

#include "event-manager.h"
#include "ov.h"

#include <QByteArray>
#include <QList>
#include <QMutex>
#include <QObject>
#include <QPair>
#include <QPointer>
#include <QSet>
#include <QString>
#include <QStringList>
#include <QWaitCondition>
#include "dialog.h"

class self_listener;

// Defined for purposes of sending QList<int> as part of signal.
typedef QList<int> QIntList;

OCTAVE_BEGIN_NAMESPACE(octave)

class base_qobject;

// What the variable editor shows for a variable, or for an expression that
// refers to part of one.  It is built in the interpreter thread.  VALUE
// holds only plain data, that is numeric, logical, and char arrays and cell
// arrays and structs of them, so that the GUI never holds an object, which
// could run code in the GUI thread or keep a handle object alive after its
// variable has been cleared (bug #67821).  Any other element of a cell array
// or struct is replaced by a char array that describes it, such as
// "[1x1 myclass]", and the row and column at which the variable editor
// shows such an element are listed in DESCRIBED.  A value that the variable
// editor does not show as a table is left undefined, and TEXT and
// DESCRIPTION hold its printed form and its description.

struct variable_editor_data
{
  octave_value value;
  QString text;
  QString description;
  QSet<QPair<int, int>> described;
};

// The functions in this class are not normally called directly, but
// are invoked from the Octave interpreter thead by methods in the
// event_manager class.  In most cases, they should only translate
// data from the types typically used in the interpreter to whatever
// is required by the GUI (for example, std::string to QString) and
// emit a Qt signal.
//
// The use of Qt signals provides a thread-safe way for the Octave
// interpreter to notify the GUI of events (directory or workspace has
// changed, for example) or to request that the GUI perform actions
// (display a dialog, for example).
//
// By using this class as a wrapper around the Qt signals, we maintain
// a separation between the Octave interpreter and any specific GUI
// toolkit (no Qt headers are used in the Octave interpreter sources).

class qt_interpreter_events : public QObject, public interpreter_events
{
  Q_OBJECT

public:

  qt_interpreter_events (base_qobject& oct_qobj);

  OCTAVE_DISABLE_COPY_MOVE (qt_interpreter_events)

  ~qt_interpreter_events () = default;

  // Note: these functions currently do nothing with the legacy terminal
  // widget.
  void start_gui (bool gui_app = false);
  void close_gui ();

  bool have_dialogs () const { return true; }

  std::list<std::string>
  file_dialog (const filter_list& filter, const std::string& title,
               const std::string& filename, const std::string& pathname,
               const std::string& multimode);

  std::list<std::string>
  input_dialog (const std::list<std::string>& prompt,
                const std::string& title, const std::list<float>& nr,
                const std::list<float>& nc,
                const std::list<std::string>& defaults);

  std::pair<std::list<int>, int>
  list_dialog (const std::list<std::string>& list,
               const std::string& mode, int width, int height,
               const std::list<int>& initial_value,
               const std::string& name,
               const std::list<std::string>& prompt,
               const std::string& ok_string,
               const std::string& cancel_string);

  std::string
  question_dialog (const std::string& msg, const std::string& title,
                   const std::string& btn1, const std::string& btn2,
                   const std::string& btn3, const std::string& btndef);

  void update_path_dialog ();

  void show_preferences ();

  void apply_preferences ();

  void show_terminal_window ();

  bool show_documentation (const std::string& file);

  void show_file_browser ();

  void show_command_history ();

  void show_workspace ();

  void show_community_news (int serial);
  void show_release_notes ();

  bool edit_file (const std::string& file);

  void edit_variable (const std::string& name, const octave_value& val);

  void executing_finish_script (bool active);
  bool confirm_shutdown ();

  bool prompt_new_edit_file (const std::string& file);

  int debug_cd_or_addpath_error (const std::string& file,
                                 const std::string& dir,
                                 bool addpath_option);

  uint8NDArray get_named_icon (const std::string& icon_name);

  std::string gui_preference (const std::string& key,
                              const std::string& value);

  bool copy_image_to_clipboard (const std::string& file);

  void focus_window (const std::string win_name);

  void execute_command_in_terminal (const std::string& command);

  // Note: this function currently does nothing with the legacy terminal
  // widget.
  std::string get_input_from_terminal (const std::string& prompt);

  void clear_command_window ();

#if defined (HAVE_QSCINTILLA) && ! defined (Q_OS_WIN32)
  std::string child_terminal (bool active);
#endif

  // The interpreter thread drives Readline and sends edits to the console.

  void readline_begin (const std::string& prompt);

  void readline_cursor_moved (int point);

  void readline_redisplay (const std::string& prompt,
                           const std::string& line, int point);

  void readline_display_matches (const std::vector<std::string>& matches);

  void readline_end (const std::string& final_line, bool accepted,
                     bool interrupted);

  bool readline_input_available (bool more_input);

  readline_input_event readline_wait_for_input (int timeout_ms,
                                                bool defer_paste);

  int readline_read_key (int timeout_ms);

  void interrupt_interpreter ();
  void discard_console_output ();
  void listen_for_output (self_listener& listener);
  void request_terminal_quit (bool gui_closing = false);
  bool acknowledge_readline_quit ();

  bool readline_line_cancelled ();

  void readline_shutdown_input ();

  // Wait for the console's signal connections before showing the first
  // prompt.  The interpreter processes events between timed waits.
  bool wait_for_gui_ready (int timeout_ms);

  // Called from the GUI thread once terminal_widget() has set up the
  // readline signal/slot connections.
  void notify_gui_ready ();
  std::string gui_startup_directory ();

  void register_documentation (const std::string& file);

  void unregister_documentation (const std::string& file);

  // Note: this function currently does nothing with the legacy terminal
  // widget.
  void interpreter_output (const std::string& msg);

  void display_exception (const execution_exception& ee, bool beep);

  void gui_status_update (const std::string& feature,
                          const std::string& status);

  void update_gui_lexer ();

  void directory_changed (const std::string& dir);

  void file_remove (const std::string& old_name,
                    const std::string& new_name);

  void file_renamed (bool load_new = true);

  void set_workspace (bool top_level, bool debug,
                      const symbol_info_list& syminfo,
                      bool update_variable_editor);

  void clear_workspace ();

  void update_prompt (const std::string& prompt);

  void set_history (const string_vector& hist);

  void append_history (const std::string& hist_entry);

  void clear_history ();

  void pre_input_event ();

  void post_input_event ();

  void enter_debugger_event (const std::string& fcn_name,
                             const std::string& fcn_file_name, int line);

  void execute_in_debugger_event (const std::string& file, int line);

  void exit_debugger_event ();

  void update_breakpoint (bool insert, const std::string& file, int line,
                          const std::string& cond);

  void lock () { m_mutex.lock (); }

  void wait () { m_waitcondition.wait (&m_mutex); }

  void unlock () { m_mutex.unlock (); }

  void wake_all () { m_waitcondition.wakeAll (); }

public Q_SLOTS:

  void confirm_shutdown_octave ();

  void get_named_icon_slot (const QString& name);

  void gui_preference_slot (const QString& key, const QString& value);

  void finished_input_from_terminal (const QString& input);

  // Queue one keystroke and wake the interpreter if it is waiting.
  void post_readline_key (int key);

  // Queue typed text or a terminal key sequence as one input event.
  void post_readline_text (const QString& text);

  // Queue literal text for insertion into the current edit.
  void insert_readline_text (const QString& text, int from = 0, int length = 0);

  void edit_readline_range (const QString& line, int start, int length);

  // Close the input channel and wake any pending read.
  void post_readline_eof ();

  void finish_readline_end ();

Q_SIGNALS:

  // Note: these signals are not currently used by the legacy terminal widget.
  void start_gui_signal (bool gui_app);
  void close_gui_signal ();

  void copy_image_to_clipboard_signal (const QString& file, bool remove_file);

  void focus_window_signal (const QString& win_name);

  void edit_file_signal (const QString& file);

  void directory_changed_signal (const QString& dir);

  void update_path_dialog_signal ();

  void file_remove_signal (const QString& old_name, const QString& new_name);

  void file_renamed_signal (bool load_new);

  void execute_command_in_terminal_signal (const QString& command);

  void get_input_from_terminal_signal (const QString& prompt);

  void clear_command_window_signal ();

  void readline_begin_signal (const QString& prompt);
  void readline_cursor_moved_signal (int point);
  void readline_redisplay_signal (const QString& prompt,
                                  const QString& line, int point);
  void readline_display_matches_signal (const QStringList& matches, int cols,
                                        bool horizontal);
  void readline_end_signal (const QString& final_line, bool interrupted);

  void set_workspace_signal (bool top_level, bool debug,
                             const QString& scopes,
                             const QStringList& symbols,
                             const QStringList& class_names,
                             const QStringList& dimensions,
                             const QStringList& values,
                             const QIntList& complex_flags);

  void clear_workspace_signal ();

  void update_prompt_signal (const QString& prompt);

  void set_history_signal (const QStringList& hist);

  void append_history_signal (const QString& hist_entry);

  void clear_history_signal ();

  void enter_debugger_signal ();

  void exit_debugger_signal ();

  void update_breakpoint_marker_signal (bool insert, const QString& file,
                                        int line, const QString& cond);

  void insert_debugger_pointer_signal (const QString&, int);

  void delete_debugger_pointer_signal (const QString&, int);

  void show_preferences_signal ();

  void gui_preference_signal (const QString& key, const QString& value);

  void show_terminal_window_signal ();

  void show_documentation_signal (const QString& file);

  void register_documentation_signal (const QString& file);

  void unregister_documentation_signal (const QString& file);

  void show_file_browser_signal ();

  void show_command_history_signal ();

  void show_workspace_signal ();

  void show_community_news_signal (int serial);
  void show_release_notes_signal ();

  // Output for the experimental terminal.
  void redirected_output_signal (const QByteArray& bytes, int fd);
  void interpreter_output_signal (const QByteArray& msg, int style = 0);

  void gui_status_update_signal (const QString& feature, const QString& status);

  void update_gui_lexer_signal (bool update_apis_only);

  void edit_variable_signal (const QString& name,
                             const variable_editor_data& data);

  void refresh_variable_editor_signal ();

  void confirm_shutdown_signal ();

  void get_named_icon_signal (const QString& name);

  void settings_changed (bool);

  void apply_new_settings ();

private:

  QString gui_preference_adjust (const QString& key, const QString& value);

  void insert_debugger_pointer (const std::string& file, int line);

  void delete_debugger_pointer (const std::string& file, int line);

  struct console_item
  {
    QByteArray bytes;
    int style = 0;
    std::function<void ()> action;
    int fd = -1;  // A pipe descriptor for redirected output.
  };

  void post_console_action (std::function<void ()> action);
  void queue_action (std::function<void ()> action);
  void flush_redirected_output (std::unique_lock<QMutex>& lock,
                                std::optional<unsigned int> generation = {});
  void drain_pipe (std::unique_lock<QMutex>& lock, std::size_t index,
                   std::optional<unsigned int> generation = {});
  std::pair<QByteArray *, int> output_buffer (int style, int fd);
  void wait_for_output_space (std::unique_lock<QMutex>& lock);
  void post_output (std::string_view bytes, int style = 0);
  void queue_output (std::unique_lock<QMutex>& lock, std::string_view bytes,
                     int style, unsigned int generation);
#if defined (HAVE_QSCINTILLA) && ! defined (Q_OS_WIN32)
  void drain_terminal_echo (std::unique_lock<QMutex>& lock);
  int m_terminal_fd = -1;  // Guarded by m_output_mutex.
#endif
  void schedule_console_delivery ();
  void deliver_console_item ();

  QMutex m_output_mutex;
  QWaitCondition m_output_space;
  std::deque<console_item> m_console_queue;
  QPointer<self_listener> m_output_listener;  // Guarded by m_output_mutex.
  int m_output_bytes = 0;
  unsigned int m_interpreter_blocks = 0;
  unsigned int m_redirected_blocks = 0;
  unsigned int m_output_generation = 0;
  bool m_delivery_scheduled = false;
  bool m_output_closed = false;
  bool m_output_drained = false;

  base_qobject& m_octave_qobj;

  // The buffer of std::cerr when it is not redirected.
  std::streambuf *const m_cerr_buf;

  QUIWidgetCreator m_uiwidget_creator;

  QVariant m_result;

  QMutex m_mutex;

  QWaitCondition m_waitcondition;

  QMutex m_shutdown_mutex;
  QWaitCondition m_shutdown_cond;
  // Empty while the interpreter is waiting for the GUI to confirm.
  std::optional<bool> m_shutdown_decision = true;

  // Independent of m_mutex/m_waitcondition (which serve
  // get_input_from_terminal): protects the readline input queue used
  // by readline_wait_for_input / post_readline_key.
  QMutex m_readline_mutex;

  QWaitCondition m_readline_cond;

  // Caller holds m_readline_mutex.
  void discard_readline_input ();

  void enqueue_readline_input (readline_input_event event);
  void queue_for_readline (readline_input_event event);

  // Input may be queued at any time.  Whatever one session does not read
  // is left for the next one, subject to the Ctrl-C and Ctrl-D handling
  // in readline_end and readline_begin.
  std::deque<readline_input_event> m_readline_input_queue;

#if defined (HAVE_QSCINTILLA) && ! defined (Q_OS_WIN32)
  struct terminal_input;
  std::shared_ptr<terminal_input> m_child_input;  // Guarded by m_readline_mutex
#endif

  // Unread bytes of the key most recently taken by kbhit.
  std::deque<char> m_raw_key_bytes;

  // Engaged only while kbhit is waiting for a key under m_readline_mutex.
  std::optional<bool> m_raw_key_cancelled;

  // True from readline_begin to readline_end.  The GUI's own idea of
  // whether there is a prompt lags behind this one.
  bool m_readline_session_active;

  // Set from acceptance until the interpreter takes the line.  Ctrl-C
  // can cancel this handoff without sending a signal into the next edit.
  std::optional<bool> m_readline_line_cancelled;

  bool m_executing_finish_script = false;
  bool m_readline_waiting = false;
  bool m_readline_quit = false;

  bool m_readline_eof;
  std::atomic<bool> m_readline_shutting_down;

  QMutex m_readline_end_mutex;
  QWaitCondition m_readline_end_cond;
  bool m_readline_end_finished;

  QMutex m_gui_ready_mutex;
  QWaitCondition m_gui_ready_cond;
  bool m_gui_ready;
};

OCTAVE_END_NAMESPACE(octave)

#endif
