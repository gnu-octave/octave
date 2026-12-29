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

#include <QApplication>
#include <QClipboard>
#include <QFile>
#include <QFontDatabase>
#include <QStyleFactory>
#include <QSurfaceFormat>
#if ! defined (Q_OS_WIN32)
#  include <QTextCodec>
#endif
#include <QThread>
#include <QTimer>
#include <QTranslator>

// QTerminal includes
#include "QTerminal.h"

#if defined (HAVE_QSCINTILLA)
#  include "command-widget.h"
#endif
#include "community-news.h"
#include "documentation-dock-widget.h"
#include "files-dock-widget.h"
#include "gui-settings.h"
#include "gui-preferences-global.h"
#include "gui-preferences-sc.h"
#include "history-dock-widget.h"
#include "interpreter-qobject.h"
#include "main-window.h"
#include "octave-qobject.h"
#include "qt-application.h"
#include "qt-interpreter-events.h"
#include "release-notes.h"
#include "terminal-dock-widget.h"
#include "variable-editor.h"
#include "workspace-model.h"
#include "workspace-view.h"

// Bug #55940 (Disable App Nap on Mac)
#if defined (Q_OS_MACOS)
#  include <objc/runtime.h>
#  include <objc/message.h>
#endif

#include "interpreter.h"
#include "oct-env.h"
#include "version.h"

#include "ovl.h"

// Bug #55940 (Disable App Nap on Mac)
#if defined (Q_OS_MACOS)
static void
disable_app_nap ()
{
  Class process_info_class;
  SEL process_info_selector;
  SEL begin_activity_with_options_selector;
  id process_info;
  id reason_string;
  id osx_latencycritical_activity;

  // Values from Foundation/NSProcessInfo.h.  Clear the idle system sleep
  // disabled bit so that suppressing App Nap does not prevent system sleep.
  constexpr unsigned long long NSActivityUserInitiatedAllowingIdleSystemSleep
    = 0x00FFFFFFULL & ~(1ULL << 20);
  constexpr unsigned long long NSActivityLatencyCritical = 0xFF00000000ULL;

  // Avoid errors on older versions of OS X
  process_info_class = reinterpret_cast<Class> (objc_getClass ("NSProcessInfo"));
  if (process_info_class == nil)
    return;

  process_info_selector = sel_getUid ("processInfo");
  if (class_getClassMethod (process_info_class, process_info_selector)
      == nullptr)
    return;

  begin_activity_with_options_selector = sel_getUid ("beginActivityWithOptions:reason:");
  if (class_getInstanceMethod (process_info_class,
                               begin_activity_with_options_selector)
      == nullptr)
    return;

  process_info = reinterpret_cast<id (*) (id, SEL)> (objc_msgSend)
                   (reinterpret_cast<id> (process_info_class),
                    process_info_selector);
  if (process_info == nil)
    return;

  reason_string = reinterpret_cast<id (*) (id, SEL)> (objc_msgSend)
                    (reinterpret_cast<id> (objc_getClass ("NSString")),
                     sel_getUid ("alloc"));
  reason_string = reinterpret_cast<id (*) (id, SEL, const char *)> (objc_msgSend)
                    (reason_string, sel_getUid ("initWithUTF8String:"),
                     "App Nap causes pause() malfunction");

  // Start an activity that suppresses App Nap.
  osx_latencycritical_activity =
    reinterpret_cast<id (*) (id, SEL, unsigned long long, id)> (objc_msgSend)
      (process_info,
       begin_activity_with_options_selector,
       NSActivityUserInitiatedAllowingIdleSystemSleep
       | NSActivityLatencyCritical,
       reason_string);

  // A plain id in C++ does not retain the Objective-C object.  Keep the
  // activity alive for the entire process lifetime by intentionally leaving
  // this retain unbalanced; deallocating the token would end the activity.
  reinterpret_cast<id (*) (id, SEL)> (objc_msgSend)
    (osx_latencycritical_activity, sel_getUid ("retain"));

  reinterpret_cast<void (*) (id, SEL)> (objc_msgSend)
    (reason_string, sel_getUid ("release"));
}
#endif

OCTAVE_BEGIN_NAMESPACE(octave)

// Disable all Qt messages by default.

static void
message_handler (QtMsgType, const QMessageLogContext&, const QString&)
{ }

//! Reimplement QApplication::notify.  Octave's own exceptions are
//! caught and rethrown in the interpreter thread.

bool
octave_qapplication::notify (QObject *receiver, QEvent *ev)
{
  try
    {
      return QApplication::notify (receiver, ev);
    }
  catch (execution_exception& ee)
    {
      Q_EMIT interpreter_event
        ([ee] ()
         {
           // INTERPRETER THREAD
           throw ee;
         });
    }

  return false;
}

// We will create a QApplication object, even if START_GUI is false,
// so that we can use Qt widgets for plot windows when running in
// command-line mode.  Note that we are creating an
// octave_qapplication object but handling it as a QApplication object
// because the octave_qapplication should behave identically to a
// QApplication object except that it overrides the notify method so
// we can handle forward Octave interpreter exceptions from the GUI
// thread to the interpreter thread.

base_qobject::base_qobject (qt_application& app_context, bool gui_app)
  : QObject (),
    m_app_context (app_context),
    m_argc (m_app_context.sys_argc ()),
    m_argv (m_app_context.sys_argv ()),
    m_qapplication (new octave_qapplication (m_argc, m_argv)),
    m_qt_tr (new QTranslator ()),
    m_gui_tr (new QTranslator ()),
    m_qsci_tr (new QTranslator ()),
    m_translators_installed (false),
    m_qt_interpreter_events (new qt_interpreter_events (*this)),
    m_interpreter_qobj (new interpreter_qobject (*this)),
    m_main_thread (new QThread ()),
    m_gui_app (gui_app),
    m_interpreter_ready (false),
    m_workspace_model (new workspace_model ()),
    m_documentation_widget (),
    m_file_browser_widget (),
    m_history_widget (),
    m_workspace_widget (),
    m_editor_widget (),
    m_variable_editor_widget (),
    m_main_window (nullptr),
    m_style_set (false)
{
  std::string show_gui_msgs = sys::env::getenv ("OCTAVE_SHOW_GUI_MESSAGES");

  // Installing our handler suppresses the messages.
  if (show_gui_msgs.empty ())
    qInstallMessageHandler (message_handler);

#if ! defined (Q_OS_WIN32)
  // Set the codec for all strings (before wizard or any GUI object)
  QTextCodec::setCodecForLocale (QTextCodec::codecForName ("UTF-8"));
#endif

  // Register octave_value_list for connecting thread crossing signals.

  qRegisterMetaType<octave_value_list> ("octave_value_list");

  // Bug #55940 (Disable App Nap on Mac)
#if defined (Q_OS_MACOS)
  // Mac App Nap feature causes pause() and sleep() to misbehave.
  // Disable it for the entire program run.
  disable_app_nap ();

  // Don't let Qt interpret CMD key ("Meta" in Qt terminology) as Ctrl.
  QCoreApplication::setAttribute (Qt::AA_MacDontSwapCtrlAndMeta, true);
#endif

  // Force left-to-right alignment (see bug #46204)
  m_qapplication->setLayoutDirection (Qt::LeftToRight);

  // Make sure Qt picks a full OpenGL context (including deprecated
  // functions, see bug #67974)
#if defined (HAVE_QSURFACEFORMAT_SETDEFAULTFORMAT)
  QSurfaceFormat fmt;

  fmt.setRenderableType (QSurfaceFormat::OpenGL);
  fmt.setProfile (QSurfaceFormat::CompatibilityProfile);
  fmt.setOption (QSurfaceFormat::DeprecatedFunctions, true);

  QSurfaceFormat::setDefaultFormat (fmt);
#endif

  // Qt docs recommend using Qt::QueuedConnection when connecting to
  // the QCoreApplication::exit slot.
  connect (m_interpreter_qobj, &interpreter_qobject::shutdown_finished,
           m_qapplication, &octave_qapplication::exit,
           Qt::QueuedConnection);

  connect (m_interpreter_qobj, &interpreter_qobject::ready,
           this, &base_qobject::interpreter_ready);

  connect (m_main_thread, &QThread::finished,
           m_main_thread, &QThread::deleteLater);

  // Handle any interpreter_event signal from the octave_qapplication
  // object here.

  connect (m_qapplication, qOverload<const fcn_callback&> (&octave_qapplication::interpreter_event),
           this, qOverload<const fcn_callback&> (&base_qobject::interpreter_event));

  connect (m_qapplication, qOverload<const meth_callback&> (&octave_qapplication::interpreter_event),
           this, qOverload<const meth_callback&> (&base_qobject::interpreter_event));

  if (m_app_context.experimental_terminal_widget ())
    {
      connect (qt_link (), &qt_interpreter_events::start_gui_signal,
               this, &base_qobject::start_gui);

      connect (qt_link (), &qt_interpreter_events::show_terminal_window_signal,
               this, &base_qobject::show_terminal_window);

      connect (m_qapplication, &QApplication::aboutToQuit, this,
               [this] ()
               {
                 if (m_gui_app && m_interpreter_ready)
                   qt_link ()->request_terminal_quit (true);
                 qt_link ()->readline_shutdown_input ();
               }, Qt::DirectConnection);
    }

  connect (qt_link (), &qt_interpreter_events::copy_image_to_clipboard_signal,
           this, &base_qobject::copy_image_to_clipboard);

  connect (qt_link (), &qt_interpreter_events::show_documentation_signal,
           this, &base_qobject::show_documentation_window);

  // Connect the (un)register documentation signals here, independently of
  // the documentation widget.  In a non-GUI session that widget is not
  // created until the documentation browser is first opened, which can be
  // after packages (and their Qt help files) have already been loaded.
  connect (qt_link (), &qt_interpreter_events::register_documentation_signal,
           this, &base_qobject::register_doc);

  connect (qt_link (), &qt_interpreter_events::unregister_documentation_signal,
           this, &base_qobject::unregister_doc);

  connect (qt_link (), &qt_interpreter_events::show_file_browser_signal,
           this, &base_qobject::show_file_browser_window);

  connect (qt_link (), &qt_interpreter_events::show_command_history_signal,
           this, &base_qobject::show_command_history_window);

  connect (qt_link (), &qt_interpreter_events::show_workspace_signal,
           this, &base_qobject::show_workspace_window);

  connect (qt_link (), &qt_interpreter_events::edit_variable_signal,
           this, &base_qobject::show_variable_editor_window);

  connect (qt_link (), &qt_interpreter_events::show_community_news_signal,
           this, &base_qobject::show_community_news);

  connect (qt_link (), &qt_interpreter_events::show_release_notes_signal,
           this, &base_qobject::show_release_notes);

  if (m_app_context.experimental_terminal_widget ())
    {
      m_qapplication->setQuitOnLastWindowClosed (false);
    }
  else
    {
      if (gui_app)
        {
          m_main_window = new main_window (*this);

          connect (m_main_window, &main_window::show_community_news_signal,
                   this, &base_qobject::show_community_news);

          connect (m_main_window, &main_window::show_release_notes_signal,
                   this, &base_qobject::show_release_notes);

          if (m_interpreter_ready)
            m_main_window->handle_octave_ready ();
          else
            connect (m_interpreter_qobj, &interpreter_qobject::ready,
                     m_main_window, &main_window::handle_octave_ready);

          connect (qt_link (), &qt_interpreter_events::focus_window_signal,
                   m_main_window, &main_window::focus_window);

          m_app_context.gui_running (true);
        }
      else
        {
          // Access font db first, otherwise gui widgets have a monospace font
          QFontDatabase::systemFont (QFontDatabase::GeneralFont);

          // Get settings file.
          gui_settings settings;

          settings.reload ();

          // After settings.
          config_translators ();

          settings.config_icon_theme ();

          m_qapplication->setQuitOnLastWindowClosed (false);
        }
    }

  start_main_thread ();
}

base_qobject::~base_qobject ()
{
  // Note that we don't delete m_main_thread here.  That is handled by
  // deleteLater slot that is called when the m_main_thread issues a
  // finished signal.

  // Prevent Qt from delivering signals to widgets during destruction
  if (m_qapplication)
    disconnect(m_qapplication, &QApplication::focusChanged, nullptr, nullptr);

  // FIXME: Why are dock widget settings and/or the main window
  // configuration not saved correctly if the main window is deleted
  // after the dock widgets?

  // Calling close will cause settings to be saved.
  // If m_main_window exists, the widgets are closed by the main window

  if (! m_main_window)
    {
      if (m_terminal_widget)
        {
          disconnect(m_terminal_widget, nullptr, nullptr, nullptr);
          m_terminal_widget->close ();
	}

      if (m_documentation_widget)
        {
          disconnect(m_documentation_widget, nullptr, nullptr, nullptr);
          m_documentation_widget->close ();
	}

      if (m_file_browser_widget)
        {
          disconnect(m_file_browser_widget, nullptr, nullptr, nullptr);
          m_file_browser_widget->close ();
        }

      if (m_history_widget)
        {
          disconnect(m_history_widget, nullptr, nullptr, nullptr);
          m_history_widget->close ();
        }

      if (m_workspace_widget)
        {
          disconnect(m_workspace_widget, nullptr, nullptr, nullptr);
          m_workspace_widget->close ();
        }

      if (m_editor_widget)
        {
          disconnect(m_editor_widget, nullptr, nullptr, nullptr);
          m_editor_widget->close ();
        }

      if (m_variable_editor_widget)
        {
          disconnect(m_variable_editor_widget, nullptr, nullptr, nullptr);
          m_variable_editor_widget->close ();
        }

      if (m_community_news)
        {
          disconnect(m_community_news, nullptr, nullptr, nullptr);
          m_community_news->close ();
	}
    }
  else
    {
      if (m_main_window)
        disconnect(m_main_window, nullptr, nullptr, nullptr);

      m_main_window->deleteLater ();
    }

  delete m_terminal_widget;
  delete m_documentation_widget;
  delete m_file_browser_widget;
  delete m_history_widget;
  delete m_workspace_widget;
  delete m_editor_widget;
  delete m_variable_editor_widget;
  delete m_community_news;

  // Disconnect interpreter signals before deletion
  if (m_interpreter_qobj)
    disconnect(m_interpreter_qobj, nullptr, nullptr, nullptr);

  delete m_interpreter_qobj;
  delete m_qsci_tr;
  delete m_gui_tr;
  delete m_qt_tr;
  delete m_workspace_model;

  delete m_qapplication;

  string_vector::delete_c_str_vec (m_argv);
}

void
base_qobject::config_translators ()
{
  if (m_translators_installed)
    return;

  gui_settings settings;

  settings.config_translators (m_qt_tr, m_qsci_tr, m_gui_tr);

  m_qapplication->installTranslator (m_qt_tr);
  m_qapplication->installTranslator (m_gui_tr);
  m_qapplication->installTranslator (m_qsci_tr);

  m_translators_installed = true;

  init_all_shortcuts ();  // after translators are loaded
}

void
base_qobject::start_main_thread ()
{
  // Note: if using the new experimental terminal widget, we defer
  // initializing and executing the interpreter until the main event
  // loop begins executing.

  // With the legacy terminal widget, we defer initializing and executing
  // the interpreter until after the main window and QApplication are
  // running to prevent race conditions.

#if defined (QTIMER_SINGLESHOT_ACCEPTS_POINTER_TO_MEMBER_FUNCTION)
  QTimer::singleShot (0, m_interpreter_qobj, &interpreter_qobject::execute);
#else
  QTimer::singleShot (0, m_interpreter_qobj, SLOT (execute ()));
#endif

  m_interpreter_qobj->moveToThread (m_main_thread);

  m_main_thread->start ();
}

int
base_qobject::exec ()
{
  int status = m_qapplication->exec ();

#if defined (Q_OS_MACOS)
  // fprintf to stderr is needed by macOS, for poorly-understood reasons.
  fprintf (stderr, "\n");
#endif

  m_main_thread->quit ();
  m_main_thread->wait ();

  return status;
}

// Provided for convenience.
// Will be removed once we eliminate the legacy terminal widget.
bool
base_qobject::experimental_terminal_widget () const
{
  return m_app_context.experimental_terminal_widget ();
}

bool
base_qobject::gui_running () const
{
  return m_app_context.gui_running ();
}

QPointer<terminal_dock_widget>
base_qobject::terminal_widget (main_window *mw)
{
  if (m_terminal_widget && mw)
    {
      m_terminal_widget->set_main_window (mw);
      m_terminal_widget->set_adopted (true);
    }
  else if (! m_terminal_widget)
    {
      bool etw = m_app_context.experimental_terminal_widget ();

      m_terminal_widget
        = QPointer<terminal_dock_widget> (new terminal_dock_widget (mw, etw));

      if (etw)
        {
#if defined (HAVE_QSCINTILLA)
          command_widget *cmd_widget
            = m_terminal_widget->get_command_widget ();

          connect (cmd_widget, &command_widget::interpreter_pause,
                   this, &base_qobject::interpreter_pause);

          connect (cmd_widget, &command_widget::interpreter_resume,
                   this, &base_qobject::interpreter_resume);

          connect (cmd_widget, &command_widget::interpreter_stop,
                   this, &base_qobject::interpreter_stop);

          // Forward Ctrl-C from the console widget to the interpreter
          // so the user can abort long-running output (e.g. rand(1000)).
          connect (cmd_widget->get_console (), &console::interrupt_signal,
                   this, &base_qobject::interpreter_interrupt);

          connect (qt_link (), &qt_interpreter_events::interpreter_output_signal,
                   m_terminal_widget, &terminal_dock_widget::interpreter_output_signal);

          connect (qt_link (), &qt_interpreter_events::clear_command_window_signal,
                   m_terminal_widget, &terminal_dock_widget::clear_command_window_signal);

          connect (qt_link (), &qt_interpreter_events::update_prompt_signal,
                   m_terminal_widget, &terminal_dock_widget::update_prompt_signal);

          connect (qt_link (), &qt_interpreter_events::readline_begin_signal,
                   m_terminal_widget, &terminal_dock_widget::readline_begin_signal);

          connect (qt_link (), &qt_interpreter_events::readline_redisplay_signal,
                   m_terminal_widget, &terminal_dock_widget::readline_redisplay_signal);

          connect (qt_link (), &qt_interpreter_events::readline_display_matches_signal,
                   m_terminal_widget, &terminal_dock_widget::readline_display_matches_signal);

          connect (qt_link (), &qt_interpreter_events::readline_end_signal,
                   m_terminal_widget, &terminal_dock_widget::readline_end_signal);

          connect (m_terminal_widget, &terminal_dock_widget::readline_post_key_signal,
                   qt_link (), &qt_interpreter_events::post_readline_key);

          connect (m_terminal_widget, &terminal_dock_widget::readline_post_text_signal,
                   qt_link (), &qt_interpreter_events::post_readline_text);

          connect (m_terminal_widget, &terminal_dock_widget::readline_insert_text_signal,
                   qt_link (), &qt_interpreter_events::insert_readline_text);

          connect (cmd_widget->get_console (), &console::readline_edit_range_signal,
                   qt_link (), &qt_interpreter_events::edit_readline_range);

          connect (qt_link (), &qt_interpreter_events::readline_cursor_moved_signal,
                   cmd_widget->get_console (), &console::readline_cursor_moved);

          connect (m_terminal_widget, &terminal_dock_widget::readline_end_finished_signal,
                   qt_link (), &qt_interpreter_events::finish_readline_end,
                   Qt::DirectConnection);

          connect (mw, &main_window::update_prompt_signal,
                   m_terminal_widget, &terminal_dock_widget::update_prompt_signal);

          connect_interpreter_events (cmd_widget);
          cmd_widget->start_listening (*qt_link ());
#endif
        }
      else
        {
          QTerminal *cmd_widget = m_terminal_widget->get_qterminal ();

          // Connect the interrupt signal (emitted by Ctrl-C)
          connect (cmd_widget, &QTerminal::interrupt_signal,
                   this, &base_qobject::interpreter_interrupt);

          connect_interpreter_events (cmd_widget);
        }

      set_gui_style ();
    }

  return m_terminal_widget;
}

QPointer<documentation_dock_widget>
base_qobject::documentation_widget (main_window *mw)
{
  if (m_documentation_widget && mw)
    {
      m_documentation_widget->set_main_window (mw);
      m_documentation_widget->set_adopted (true);
    }
  else if (! m_documentation_widget)
    {
      m_documentation_widget
        = QPointer<documentation_dock_widget> (new documentation_dock_widget (mw));

      // The register_documentation_signal/unregister_documentation_signal
      // are connected to register_doc/unregister_doc in the constructor so
      // that registrations are not lost if they are emitted before this
      // widget exists.  Replay any that arrived in the meantime.
      for (const QString& file : m_pending_doc_registrations)
        m_documentation_widget->registerDoc (file);
      m_pending_doc_registrations.clear ();

      set_gui_style ();
    }

  return m_documentation_widget;
}

QPointer<files_dock_widget>
base_qobject::file_browser_widget (main_window *mw)
{
  if (m_file_browser_widget)
    {
      m_file_browser_widget->set_main_window (mw);
      m_file_browser_widget->set_adopted (true);
    }
  else if (! m_file_browser_widget)
     {
       m_file_browser_widget
         = QPointer<files_dock_widget> (new files_dock_widget (mw));
       set_gui_style ();
     }

  connect (qt_link (), &qt_interpreter_events::directory_changed_signal,
           m_file_browser_widget->get_file_system_browser (),
           &file_system_browser::update_octave_directory);

  return m_file_browser_widget;
}

QPointer<history_dock_widget>
base_qobject::history_widget (main_window *mw)
{
  if (m_history_widget)
    {
      m_history_widget->set_main_window (mw);
      m_history_widget->set_adopted (true);
    }
  else if (! m_history_widget)
    {
      m_history_widget
        = QPointer<history_dock_widget> (new history_dock_widget (mw));

      connect (qt_link (), &qt_interpreter_events::set_history_signal,
               m_history_widget, &history_dock_widget::set_history);

      connect (qt_link (), &qt_interpreter_events::append_history_signal,
               m_history_widget, &history_dock_widget::append_history);

      connect (qt_link (), &qt_interpreter_events::clear_history_signal,
               m_history_widget, &history_dock_widget::clear_history);

      Q_EMIT interpreter_event
        ([] (interpreter& interp) {
          // INTERPRETER THREAD

          event_manager& xevmgr = interp.get_event_manager ();

          xevmgr.set_history ();
        });

       set_gui_style ();
    }

  return m_history_widget;
}

QPointer<workspace_view>
base_qobject::workspace_widget (main_window *mw)
{
  if (m_workspace_widget)
    {
      m_workspace_widget->set_main_window (mw);
      m_workspace_widget->set_adopted (true);
    }
  else if (! m_workspace_widget)
    {
      m_workspace_widget
        = QPointer<workspace_view> (new workspace_view (mw));

      m_workspace_widget->setModel (m_workspace_model);

      connect (m_workspace_model, &workspace_model::model_changed,
               m_workspace_widget, &workspace_view::handle_model_changed);

      connect (qt_link (), &qt_interpreter_events::set_workspace_signal,
               m_workspace_model, &workspace_model::set_workspace);

      connect (qt_link (), &qt_interpreter_events::clear_workspace_signal,
               m_workspace_model, &workspace_model::clear_workspace);

      connect (m_workspace_widget,
               &workspace_view::copy_variable_value_to_clipboard,
               [this] (const QString& var_name) {
                 Q_EMIT interpreter_event
                   ([var_name] (interpreter& interp)
                    {
                      // INTERPRETER THREAD

                      octave_value val = interp.varval (var_name.toStdString ());

                      if (val.is_undefined ())
                        val = 0;

                      std::ostringstream buf;
                      val.print_raw (buf, true);

                      // FIXME: is the following operation thread safe or should
                      // it be done with a signal/slot connection?

                      QClipboard *clipboard = QApplication::clipboard ();
                      clipboard->setText (QString::fromStdString (buf.str ()));
                    });
               });

      connect (m_workspace_widget, &workspace_view::rename_variable_signal,
               [this] (const QString& old_name, const QString& new_name) {
                 Q_EMIT interpreter_event
                   ([old_name, new_name] (interpreter& interp) {
                     // INTERPRETER THREAD

                     symbol_scope scope = interp.get_current_scope ();

                     if (scope)
                       {
                         scope.rename (old_name.toStdString (),
                                       new_name.toStdString ());

                         tree_evaluator& tw = interp.get_evaluator ();

                         event_manager& xevmgr = interp.get_event_manager ();

                         xevmgr.set_workspace (true, tw.get_symbol_info ());
                       }

                     // FIXME: if this action fails, do we need a way to
                     // display that info in the GUI?
                   });
               });

      connect (m_workspace_widget, &workspace_view::edit_variable_signal,
               [this] (const QString& var_name) {
                 Q_EMIT interpreter_event
                   ([var_name] (interpreter& interp) {
                     // INTERPRETER THREAD

                     std::string name = var_name.toStdString ();
                     octave_value val = interp.varval (name);

                     event_manager& xevmgr = interp.get_event_manager ();

                     xevmgr.edit_variable (name, val);
                   });
               });

      Q_EMIT interpreter_event
        ([] (interpreter& interp) {
          // INTERPRETER THREAD

          event_manager& xevmgr = interp.get_event_manager ();

          xevmgr.set_workspace ();
        });

      set_gui_style ();
    }

  return m_workspace_widget;
}

QPointer<file_editor_interface>
base_qobject::editor_widget (main_window */*mw*/)
{
  return m_editor_widget;
}

QPointer<variable_editor>
base_qobject::variable_editor_widget (main_window *mw)
{
  if (m_variable_editor_widget && mw)
    {
      m_variable_editor_widget->set_main_window (mw);
      m_variable_editor_widget->set_adopted (true);
    }
  else if (! m_variable_editor_widget)
    {
      m_variable_editor_widget
        = QPointer<variable_editor> (new variable_editor (mw));

      connect (m_variable_editor_widget, &variable_editor::updated,
               this, &base_qobject::handle_variable_editor_update);

      connect (m_variable_editor_widget, &variable_editor::command_signal,
               this, &base_qobject::execute_command);

      connect (qt_link (),
               &qt_interpreter_events::refresh_variable_editor_signal,
               m_variable_editor_widget, &variable_editor::refresh);

      connect_interpreter_events<variable_editor> (m_variable_editor_widget);

      set_gui_style ();
    }

  return m_variable_editor_widget;
}

QPointer<community_news>
base_qobject::community_news_widget (int serial)
{
  if (! m_community_news)
    {
      m_community_news
        = QPointer<community_news> (new community_news (serial));
      set_gui_style ();
    }

  return m_community_news;
}

QPointer<release_notes>
base_qobject::release_notes_widget ()
{
  if (! m_release_notes)
    {
      m_release_notes = QPointer<release_notes> (new release_notes ());
      set_gui_style ();
    }

  return m_release_notes;
}

QPalette
base_qobject::getFusionDarkPalette ()
{
  QPalette darkPalette;
  darkPalette.setColor (QPalette::Window, QColor (53, 53, 53));
  darkPalette.setColor (QPalette::WindowText, Qt::white);
  darkPalette.setColor (QPalette::Disabled, QPalette::WindowText, QColor (127, 127, 127));
  darkPalette.setColor (QPalette::Base, QColor (42, 42, 42));
  darkPalette.setColor (QPalette::AlternateBase, QColor (66, 66, 66));
  darkPalette.setColor (QPalette::ToolTipBase, Qt::white);
  darkPalette.setColor (QPalette::ToolTipText, Qt::white);
  darkPalette.setColor (QPalette::Text, Qt::white);
  darkPalette.setColor (QPalette::Disabled, QPalette::Text, QColor (127, 127, 127));
  darkPalette.setColor (QPalette::Dark, QColor (35, 35, 35));
  darkPalette.setColor (QPalette::Shadow, QColor (20, 20, 20));
  darkPalette.setColor (QPalette::Button, QColor (53, 53, 53));
  darkPalette.setColor (QPalette::ButtonText, Qt::white);
  darkPalette.setColor (QPalette::Disabled, QPalette::ButtonText, QColor (127, 127, 127));
  darkPalette.setColor (QPalette::BrightText, Qt::red);
  darkPalette.setColor (QPalette::Link, QColor (42, 130, 218));
  darkPalette.setColor (QPalette::Highlight, QColor (42, 130, 218));
  darkPalette.setColor (QPalette::Disabled, QPalette::Highlight, QColor (80, 80, 80));
  darkPalette.setColor (QPalette::HighlightedText, Qt::white);
  darkPalette.setColor (QPalette::Disabled, QPalette::HighlightedText, QColor (127, 127, 127));

  return darkPalette;
}

void
base_qobject::set_gui_style (bool called_from_main_window)
{
  if (! called_from_main_window)
    {
      // called internally, not from main window
      if (m_style_set)
        return;

      m_style_set = false;
    }

  QApplication *qapp = qapplication ();

  gui_settings settings;
  QString default_style = qapp->style ()->objectName ();
  QPalette default_palette = qapp->palette ();

  // Get desired style from preferences or take the default one if
  // the desired one is not found
  QString preferred_style = settings.string_value (global_style);

  if (preferred_style == global_style.def ().toString ())
    preferred_style = default_style;

  if (preferred_style == global_extra_styles.at (EXTRA_STYLE_FUSION_DARK))
    {
      QStyle *new_style = QStyleFactory::create (QStringLiteral ("Fusion"));
      if (new_style)
        qapp->setStyle (new_style);
      qapp->setPalette (getFusionDarkPalette ());
      qapp->setStyleSheet ("QToolTip { color: #ffffff; background-color: #2a82da; border: 1px solid white; }");
    }
  else
    {
      QStyle *new_style = QStyleFactory::create (preferred_style);
      if (new_style)
        {
          qapp->setPalette (default_palette);
          qapp->setStyle (new_style);
        }
    }
}


bool
base_qobject::confirm_shutdown ()
{
  // Currently, we forward to main_window::confirm_shutdown instead of
  // just displaying a dialog box here because the main_window also
  // knows about and is responsible for notifying the editor.

  return m_main_window ? m_main_window->confirm_shutdown () : true;
}

void
base_qobject::start_gui (bool gui_app)
{
  if (m_app_context.experimental_terminal_widget ())
    {
      if (m_main_window)
        return;

      m_gui_app = gui_app;
      m_app_context.gui_running (true);
      m_main_window = new main_window (*this);

      connect (qt_link (), &qt_interpreter_events::focus_window_signal,
               m_main_window, &main_window::focus_window);

      connect (qt_link (), &qt_interpreter_events::close_gui_signal,
               this, &base_qobject::close_gui);

      connect (m_main_window, &main_window::close_gui_signal,
               this, &base_qobject::close_gui);

      connect (m_main_window, &main_window::show_community_news_signal,
               this, &base_qobject::show_community_news);

      connect (m_main_window, &main_window::show_release_notes_signal,
               this, &base_qobject::show_release_notes);

      if (m_interpreter_ready)
        m_main_window->handle_octave_ready ();
      else
        connect (m_interpreter_qobj, &interpreter_qobject::ready,
                 m_main_window, &main_window::handle_octave_ready);

      if (m_gui_app)
        m_qapplication->setQuitOnLastWindowClosed (true);
      else
        {
          // FIXME: Save current values of PS1 and PS2 so they can be
          // restored when we return to the command line?
        }

      // Startup files can use the console as soon as the interpreter wakes.
      qt_link ()->notify_gui_ready ();
    }
}

void
base_qobject::show_terminal_window ()
{
  terminal_dock_widget *widget
    = (m_terminal_widget
       ? m_terminal_widget : terminal_widget ());

  if (! widget->isVisible ())
    {
      widget->show ();
      widget->raise ();
    }
}

void
base_qobject::show_documentation_window (const QString& file)
{
  documentation_dock_widget *widget
    = (m_documentation_widget
       ? m_documentation_widget : documentation_widget ());

  widget->showDoc (file);

  if (! widget->isVisible ())
    {
      widget->show ();
      widget->raise ();
    }
}

void
base_qobject::register_doc (const QString& file)
{
  // Forward to the documentation widget if it exists; otherwise buffer the
  // registration and replay it when the widget is created (see
  // documentation_widget).  This matters for non-GUI sessions, where the
  // widget is not created until the documentation browser is first opened.
  if (m_documentation_widget)
    m_documentation_widget->registerDoc (file);
  else
    m_pending_doc_registrations << file;
}

void
base_qobject::unregister_doc (const QString& file)
{
  if (m_documentation_widget)
    m_documentation_widget->unregisterDoc (file);
  else
    m_pending_doc_registrations.removeAll (file);
}

void
base_qobject::show_file_browser_window ()
{
  files_dock_widget *widget
    = m_file_browser_widget ? m_file_browser_widget : file_browser_widget ();

  if (! widget->isVisible ())
    {
      widget->show ();
      widget->raise ();
    }
}

void
base_qobject::show_command_history_window ()
{
  history_dock_widget *widget
    = m_history_widget ? m_history_widget : history_widget ();

  if (! widget->isVisible ())
    {
      widget->show ();
      widget->raise ();
    }
}

void
base_qobject::show_workspace_window ()
{
  workspace_view *widget
    = m_workspace_widget ? m_workspace_widget : workspace_widget ();

  if (! widget->isVisible ())
    {
      widget->show ();
      widget->raise ();
    }
}

void
base_qobject::show_variable_editor_window (const QString& name,
    const variable_editor_data& data)
{
  variable_editor *widget
    = (m_variable_editor_widget
       ? m_variable_editor_widget : variable_editor_widget ());

  if (! widget->isVisible ())
    {
      widget->show ();
      widget->raise ();
    }

  // FIXME: Should this be done with a signal/slot connection?
  widget->edit_variable (name, data);
}

void
base_qobject::handle_variable_editor_update ()
{
  // Called when the variable editor emits the updated signal.  The size
  // of a variable may have changed, so we refresh the workspace in the
  // interpreter.  That will eventually cause the workspace view in the
  // GUI to be updated.

  interpreter_event
    ([] (interpreter& interp)
     {
       // INTERPRETER THREAD

       tree_evaluator& tw = interp.get_evaluator ();

       event_manager& xevmgr = interp.get_event_manager ();

       xevmgr.set_workspace (true, tw.get_symbol_info (), false);
     });
}

void
base_qobject::show_community_news (int serial)
{
  // Ensure widget exists.
  community_news_widget (serial);

  m_community_news->display ();
}

void
base_qobject::show_release_notes ()
{
  // Ensure widget exists.
  release_notes_widget ();

  m_release_notes->display ();
}

void
base_qobject::execute_command (const QString& command)
{
  Q_EMIT interpreter_event
    ([command] (interpreter& interp)
    {
      // INTERPRETER THREAD

      // FIXME: Do we need to do anything special about errors here?
      // Currently the eval function will just call error() in the
      // interpreter event loop and throw an execution error.  It will
      // be caught, so shouldn't crash the interpreter, but the
      // message may not go anywhere useful depending on how the GUI
      // is being used or if Octave running server mode.

      interp.eval (command.toStdString (), 0);
    });
}

void
base_qobject::close_gui ()
{
  if (m_app_context.experimental_terminal_widget ())
    {
      if (! m_main_window)
        return;

      // FIXME: Restore previous values of PS1 and PS2 if we are
      // returning to the command line?

      interpreter_event
        ([] (interpreter& interp)
        {
          // INTERPRETER THREAD

          application *app = interp.get_app_context ();

          cmdline_options opts = app->options ();

          if (opts.gui ())
            interp.quit (0, false, false);
        });

      m_app_context.gui_running (false);
    }
}

void
base_qobject::interpreter_ready ()
{
  m_interpreter_ready = true;
}

void
base_qobject::interpreter_event (const fcn_callback& fcn)
{
  // The following is a direct function call across threads.  It works
  // because it is accessing a thread-safe queue of events that
  // are later executed by the Octave interpreter in the other thread.

  // See also the comments in interpreter-qobject.h about
  // interpreter_qobject slots.

  m_interpreter_qobj->interpreter_event (fcn);
}

void
base_qobject::interpreter_event (const meth_callback& meth)
{
  // The following is a direct function call across threads.  It works
  // because it is accessing a thread-safe queue of events that
  // are later executed by the Octave interpreter in the other thread.

  // See also the comments in interpreter-qobject.h about
  // interpreter_qobject slots.

  m_interpreter_qobj->interpreter_event (meth);
}

void
base_qobject::interpreter_interrupt ()
{
  if (experimental_terminal_widget ())
    qt_link ()->discard_console_output ();

  if (experimental_terminal_widget () && is_gui_app ())
    qt_link ()->interrupt_interpreter ();
  else
    m_interpreter_qobj->interrupt ();
}

// FIXME: Should we try to make the pause, stop, and resume actions
// work for both the old and new terminal widget?

void
base_qobject::interpreter_pause ()
{
  if (m_app_context.experimental_terminal_widget ())
    m_interpreter_qobj->pause ();
}

void
base_qobject::interpreter_stop ()
{
  if (m_app_context.experimental_terminal_widget ())
    {
      qt_link ()->discard_console_output ();
      m_interpreter_qobj->stop ();
    }
}

void
base_qobject::interpreter_resume ()
{
  if (m_app_context.experimental_terminal_widget ())
    m_interpreter_qobj->resume ();
}

void
base_qobject::copy_image_to_clipboard (const QString& file,
                                       bool remove_file)
{
  QClipboard *clipboard = QApplication::clipboard ();

  QImage img (file);

  if (img.isNull ())
    {
      // Report error?
      return;
    }

  clipboard->setImage (img);

  if (remove_file)
    QFile::remove (file);
}

OCTAVE_END_NAMESPACE(octave)
