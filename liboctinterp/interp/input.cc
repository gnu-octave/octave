////////////////////////////////////////////////////////////////////////
//
// Copyright (C) 1993-2026 The Octave Project Developers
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

// Get command input interactively or from files.

#if defined (HAVE_CONFIG_H)
#  include "config.h"
#endif

#include <cstdio>
#include <cstdlib>
#include <cstring>

#include <algorithm>
#include <chrono>
#include <queue>
#include <string>
#include <utility>
#include <vector>

#include "cmd-edit.h"
#include "file-ops.h"
#include "iconv-wrappers.h"
#include "localcharset-wrapper.h"
#include "oct-env.h"
#include "oct-string.h"
#include "quit.h"
#include "str-vec.h"
#include "uniconv-wrappers.h"

#include "builtin-defun-decls.h"
#include "defun.h"
#include "error.h"
#include "errwarn.h"
#include "event-manager.h"
#include "help.h"
#include "hook-fcn.h"
#include "input.h"
#include "interpreter-private.h"
#include "interpreter.h"
#include "load-path.h"
#include "octave.h"
#include "oct-map.h"
#include "oct-hist.h"
#include "oct-rl-edit.h"
#include "oct-rl-hist.h"
#include "ovl.h"
#include "ov-fcn-handle.h"
#include "ov-usr-fcn.h"
#include "pager.h"
#include "pt-eval.h"
#include "pt-stmt.h"
#include "sighandlers.h"
#include "sysdep.h"
#include "unwind-prot.h"
#include "utils.h"
#include "variables.h"

// The time we last printed a prompt.
octave::sys::time Vlast_prompt_time = 0.0;

// TRUE after a call to completion_matches.
bool octave_completion_matches_called = false;

// TRUE if the plotting system has requested a call to drawnow at
// the next user prompt.
bool Vdrawnow_requested = false;

OCTAVE_BEGIN_NAMESPACE(octave)

namespace
{
  enum class gui_readline_status { accepted, interrupted, eof, quit, closed, debugger_wakeup };

  // Readline callbacks have no user-data argument.  Only the interpreter
  // thread installs these handlers and drives the active edit.
  struct gui_readline_session_state
  {
  public:

    int take_key ()
    {
      int key = static_cast<unsigned char> (input.text[byte_index++]);
      if (byte_index == input.text.size ())
        {
          input = {};
          byte_index = 0;
        }
      return key;
    }

    //--------

    event_manager& evmgr;
    const std::string& prompt;
    std::size_t stack_size;
    std::size_t debugger_depth;
    bool dispatching = false;
    bool suspended = false;
    gui_readline_draft draft {};

    std::string line {};
    gui_readline_status status = gui_readline_status::accepted;
    bool done = false;
    bool handler_installed = false;

    readline_input_event input {};
    std::size_t byte_index = 0;
  };

  static thread_local gui_readline_session_state *s_gui_readline_session = nullptr;

  static constexpr int gui_event_interval_ms = 50;

#if defined (USE_READLINE)
  static constexpr int gui_readline_interrupt_key = 0x03;

  // Keep the interrupted line in the transcript without executing it.
  static void
  gui_readline_interrupt (gui_readline_session_state& session)
  {
    const char *line = octave_rl_line_buffer ();

    session.done = true;
    session.status = gui_readline_status::interrupted;
    session.line = line ? line : "";
  }

  static void
  gui_readline_redisplay (void)
  {
    if (! s_gui_readline_session)
      return;

    // During incremental history search Readline displays the query in
    // place of the Octave prompt and the matching entry in the line buffer.
    const char *prompt = octave_rl_display_prompt ();
    const char *line = octave_rl_line_buffer ();

    s_gui_readline_session->evmgr.readline_redisplay
      (prompt ? prompt : "", line ? line : "", octave_rl_point ());
  }

  static void
  gui_readline_prep_term (int)
  { }

  static void
  gui_readline_deprep_term (void)
  { }

  static int
  gui_readline_key_available ()
  {
    if (! s_gui_readline_session)
      return false;

    const gui_readline_session_state& session = *s_gui_readline_session;
    using kind = readline_input_event::kind;

    // Optional typeahead may only take key bytes.  If a command is already
    // waiting for its next key, a paste must also wake it so it can unwind.
    return (session.input.type == kind::keys
            || (session.input.type == kind::none
                && session.evmgr.readline_input_available
                   (octave_rl_reading_more_input ())));
  }

  static int
  gui_readline_getc (FILE *)
  {
    gui_readline_session_state *session = s_gui_readline_session;

    if (! session)
      return EOF;

    using kind = readline_input_event::kind;

    if (session->input.type == kind::deferred_paste)
      return EOF;

    // Some commands synchronously ask Readline for another byte.  Its
    // callback frame is live here.  Return control to the driver before
    // processing signals or calling any interpreter event hook.
    while (! session->done)
      {
        if (octave_interrupt_state > 0 || termination_signal_pending ())
          {
            gui_readline_interrupt (*session);
            return EOF;
          }

        if (session->input.type == kind::none)
          session->input = session->evmgr.readline_wait_for_input
            (gui_event_interval_ms, true);

        switch (session->input.type)
          {
          case kind::none:
            break;

          case kind::quit:
            session->status = gui_readline_status::quit;
            session->done = true;
            return EOF;

          case kind::end_of_input:
            session->status = gui_readline_status::closed;
            session->done = true;
            return EOF;

          case kind::deferred_paste:
            // A search may be waiting for a quoted character.  EOF would
            // abandon that search with its match still in the edit buffer.
            // Supply Ctrl-G.  Even if it is quoted, the outer loop will
            // cancel the search before inserting the queued paste.
            return octave_rl_in_history_search () ? octave_rl_ctrl ('G') : EOF;

          case kind::edit_range:
          case kind::paste:
            return EOF;  // The outer loop handles these edits.

          case kind::typed_text:
            if (! octave_rl_in_history_search ())
              return EOF;  // Likewise, defer a literal UTF-8 insertion.
            session->input.type = kind::keys;
            [[fallthrough]];

          case kind::keys:
            {
              int key = session->take_key ();
              if (key == gui_readline_interrupt_key)
                {
                  gui_readline_interrupt (*session);
                  return EOF;
                }
              return key;
            }
          }
      }

    return EOF;
  }

  static void
  gui_readline_accept_line (char *line)
  {
    if (! s_gui_readline_session)
      {
        if (line)
          std::free (line);
        return;
      }

    if (s_gui_readline_session->done)
      {
        if (line)
          std::free (line);
        return;
      }

    if (s_gui_readline_session->handler_installed)
      {
        // Prevent rl_callback_read_char from implicitly starting a
        // second readline prompt before this session has returned its
        // accepted line to the interpreter.
        octave_rl_callback_handler_remove ();
        s_gui_readline_session->handler_installed = false;
      }

    if (line == nullptr)
      {
        // Ctrl-D on an empty line.
        s_gui_readline_session->status = gui_readline_status::eof;
        s_gui_readline_session->done = true;
      }
    else
      {
        s_gui_readline_session->line.assign (line);
        std::free (line);
        s_gui_readline_session->done = true;
      }
  }

  static void
  gui_readline_display_matches (char **matches, int /*num_matches*/,
                                int /*max_length*/)
  {
    if (! s_gui_readline_session || ! matches)
      return;

    std::vector<std::string> match_list;
    // matches[0] is the longest common prefix; the rest are the actual
    // completions and the array is NULL-terminated.
    for (int i = 1; matches[i]; i++)
      match_list.emplace_back (matches[i]);

    s_gui_readline_session->evmgr.readline_display_matches (match_list);
  }

  static gui_readline_draft
  save_gui_edit ()
  {
    octave_rl_cancel_history_search ();
    octave_rl_callback_sigcleanup ();
    int pos = octave_where_history ();
    return {octave_rl_line_buffer (), octave_rl_point (), octave_rl_mark (),
            pos == octave_history_length () ? -1 : pos};
  }

  // Suspend only if an event actually opens another prompt.  Ordinary
  // event ticks leave incremental search, prefix keys and undo intact.
  static void
  suspend_edit (gui_readline_session_state& edit)
  {
    if (! edit.dispatching)
      throw interrupt_exception ();  // e.g., input from a completion method
    if (edit.suspended)
      return;

    unwind_protect_var cancelling (edit.dispatching, false);
    edit.draft = save_gui_edit ();
    octave_rl_callback_handler_remove ();
    edit.handler_installed = false;
    edit.suspended = true;
    edit.evmgr.readline_redisplay (edit.prompt, edit.draft.text, edit.draft.point);
    edit.evmgr.readline_end (edit.draft.text);
  }

  static void
  begin_edit (gui_readline_session_state& edit)
  {
    edit.evmgr.readline_begin (edit.prompt);
    octave_rl_callback_handler_install (edit.prompt.c_str (), gui_readline_accept_line);
    edit.handler_installed = true;
    // A resumed edit starts a fresh Readline command and undo list.
    octave_rl_replace_line (edit.draft.text.c_str (), 1);
    if (edit.suspended)
      {
        octave_rl_restore_position (edit.draft.point, edit.draft.mark);
        int len = octave_history_length ();
        octave_history_set_pos (edit.draft.history_pos < 0 ? len : std::min (edit.draft.history_pos, len));
        edit.suspended = false;
      }
    gui_readline_redisplay ();
  }
#endif
}

// Completion can call Octave code (e.g. an overloaded subsref).  A
// drawnow or wait inside that code must leave events queued until the
// driver is back between Readline calls.
bool
input_system::inside_gui_readline ()
{
  return s_gui_readline_session && ! s_gui_readline_session->dispatching;
}

bool
input_system::at_suspended_gui_prompt (std::size_t stack_size)
{
  const gui_readline_session_state *edit = s_gui_readline_session;

  return edit && edit->suspended && edit->stack_size == stack_size;
}

// Return false if Readline is still processing a command, for example
// when a completion method tries to enter the debugger.

bool
input_system::suspend_gui_readline ()
{
#if defined (USE_READLINE)
  if (inside_gui_readline ())
    return false;

  if (s_gui_readline_session)
    suspend_edit (*s_gui_readline_session);
#endif

  return true;
}

#if defined (USE_READLINE)
static std::string
gui_readline_session (interpreter& interp, const std::string& prompt,
                      input_prompt purpose, gui_readline_status& status,
                      gui_command_prompt *commands)
{
  event_manager& evmgr = interp.get_event_manager ();
  tree_evaluator& tw = interp.get_evaluator ();
  const std::size_t saved_debug_frame = tw.debug_frame ();

  gui_readline_session_state *outer = s_gui_readline_session;
  gui_readline_session_state session {evmgr, prompt,
                                      tw.call_stack_size (),
                                      tw.debugger_depth ()};

  if (outer)
    suspend_edit (*outer);

  // Save the previous hook values so we can restore them when the
  // session ends.
  auto saved_redisplay = octave_rl_get_redisplay_function ();
  auto saved_prep = octave_rl_get_prep_term_function ();
  auto saved_deprep = octave_rl_get_deprep_term_function ();
  auto saved_getc = octave_rl_get_getc_function ();
  auto saved_display = octave_rl_get_completion_display_matches_hook ();
  auto saved_event = octave_rl_get_event_hook ();

  // Distinguish Escape from the first byte of a GUI key sequence.
  auto saved_available
    = octave_rl_set_input_available_hook (gui_readline_key_available);

  // Restore the readline hooks and active-session pointer no matter how
  // we leave -- including if octave_rl_callback_read_char throws -- so a
  // later session never dereferences this stack object.
  unwind_action restore_readline
    ([&session, outer, saved_redisplay, saved_prep,
      saved_deprep, saved_getc, saved_display, saved_event, saved_available] ()
     {
       if (session.handler_installed)
         {
           // An interrupt or EOF can leave a history search in progress.
           // Finish it before the next session installs its own prompt.
           octave_rl_callback_sigcleanup ();
           octave_rl_callback_handler_remove ();
         }

       // Input that is still pending belongs to this session.
       octave_rl_clear_pending_input ();
       octave_rl_replace_line ("", 1);

       octave_rl_set_redisplay_function (saved_redisplay);
       octave_rl_set_prep_term_function (saved_prep);
       octave_rl_set_deprep_term_function (saved_deprep);
       octave_rl_set_getc_function (saved_getc);
       octave_rl_set_input_available_hook (saved_available);
       octave_rl_set_completion_display_matches_hook (saved_display);
       octave_rl_set_event_hook (saved_event);

       s_gui_readline_session = outer;
     });

  octave_rl_set_redisplay_function (gui_readline_redisplay);
  octave_rl_set_prep_term_function (gui_readline_prep_term);
  octave_rl_set_deprep_term_function (gui_readline_deprep_term);
  octave_rl_set_getc_function (gui_readline_getc);
  octave_rl_set_completion_display_matches_hook (gui_readline_display_matches);

  // The driver dispatches interpreter events between Readline calls.
  octave_rl_set_event_hook (nullptr);

  // Note: readline's "Display all N possibilities? (y or n)" prompt is
  // already unreachable here.  display_matches () returns as soon as
  // rl_completion_display_matches_hook is set, before it ever consults
  // rl_completion_query_items, so the hook installed above receives every
  // match list regardless of its size.  Any such query has to be
  // implemented in gui_readline_display_matches instead.

  s_gui_readline_session = &session;

  if (commands && ! commands->history_continuation && commands->draft)
    {
      session.draft = std::move (*commands->draft);
      commands->draft.reset ();
      session.suspended = true;
    }
  begin_edit (session);

  unwind_action finish_readline
    ([&restore_readline, &evmgr, &session] ()
     {
       // A signal can unwind the driver between Readline calls.
       if (! session.done && ! session.suspended && octave_interrupt_state < 0)
         gui_readline_interrupt (session);

       restore_readline.run ();

       if (session.suspended)
         return;

       bool accepted = session.done && session.status == gui_readline_status::accepted;
       bool interrupted = session.status == gui_readline_status::interrupted;
       evmgr.readline_end (session.line, accepted, interrupted);
       if (accepted && evmgr.readline_line_cancelled ())
         session.status = gui_readline_status::interrupted;
     });

  using kind = readline_input_event::kind;
  using clock = std::chrono::steady_clock;
  auto interval = std::chrono::milliseconds (gui_event_interval_ms);
  auto next_events = clock::now () + interval;
  while (! session.done)
    {
      octave_quit ();
      // Finish the bytes of a single Qt key (such as Left) before an event
      // can suspend the edit and cancel Readline's partial key sequence.
      bool quit_requested = session.input.type == kind::quit;
      if (quit_requested || (session.byte_index == 0 && clock::now () >= next_events))
        {
          if (quit_requested)
            session.input = {};

          try
            {
              unwind_protect_var dispatch (session.dispatching, true);
              interp.get_input_system ().run_gui_input_events (quit_requested);
            }
          catch (const quit_debug_exception&)
            {
              // Quit the callback without unwinding the main parser or
              // losing a pending continuation line.
              if (purpose != input_prompt::main)
                throw;

              interp.recover_from_exception ();
            }

          if (command_editor::interrupt (false) && tw.in_debug_repl ())
            session.status = gui_readline_status::debugger_wakeup;

          if (session.status == gui_readline_status::debugger_wakeup)
            {
              if (purpose == input_prompt::debugger)
                throw debugger_prompt_wakeup ();

              // Return an empty line to input() so Octave cleanup code runs.
              // Only wake a suspended edit belonging to this debugger.
              if (outer && outer->debugger_depth == session.debugger_depth)
                outer->status = session.status;

              break;
            }

          if (session.suspended)
            {
              // A nested step may have selected a different debug frame.
              tw.debug_frame (saved_debug_frame);

              // Resuming an edit bypasses the usual pre-input updates.
              if (! tw.in_debug_repl ())
                evmgr.exit_debugger_event ();

              evmgr.set_workspace ();
              begin_edit (session);
            }

          if (commands && (! commands->history_continuation || ! *octave_rl_line_buffer ()))
            {
              auto submitted = evmgr.take_gui_command (commands->history_continuation);
              if (! submitted.text.empty ())
                {
                  if (! commands->history_continuation)
                    commands->draft = save_gui_edit ();

                  session.line = std::move (submitted.text);
                  if (submitted.history_row)
                    commands->history_continuation = true;
                  else
                    commands->command = session.line;
                  session.done = true;
                  break;
                }
            }
          next_events = clock::now () + interval;
        }

      if (session.input.type == kind::none
          || session.input.type == kind::deferred_paste)
        {
          auto remaining = std::chrono::ceil<std::chrono::milliseconds>
            (next_events - clock::now ());
          session.input = evmgr.readline_wait_for_input
            (std::max<long long> (0, remaining.count ()));
        }

      if (session.input.type == kind::none || session.input.type == kind::quit)
        continue;

      if (session.input.type == kind::end_of_input)
        {
          session.status = gui_readline_status::closed;
          break;
        }

      if (session.input.type == kind::typed_text
          && octave_rl_in_history_search ())
        session.input.type = kind::keys;

      if (session.input.type == kind::keys)
        {
          int key = session.take_key ();
          if (key == gui_readline_interrupt_key)
            gui_readline_interrupt (session);
          else
            {
              octave_rl_stuff_char (key);
              do
                octave_rl_callback_read_char ();
              while (! session.done && octave_rl_callback_unfinished ());
            }
        }
      else if (session.input.type == kind::edit_range)
        {
          // Mouse positions and selections refer to the displayed line.
          // Earlier queued input may already have changed it.
          if (! octave_rl_in_history_search ()
              && session.input.text == octave_rl_line_buffer ())
            {
              int start = session.input.replace_from;
              octave_rl_callback_sigcleanup ();
              octave_rl_delete_text (start, start + session.input.replace_length);
              if (session.input.replace_length)
                gui_readline_redisplay ();
              else
                evmgr.readline_cursor_moved (start);
            }
          session.input = {};
        }
      else
        {
          // A paste edits the pre-search line.  Readline may still refer
          // to its old line buffer until it has processed the cancellation.
          if (session.input.type == kind::paste)
            {
              octave_rl_cancel_history_search ();
              if (octave_rl_in_history_search ())
                error ("could not cancel Readline history search for paste");
            }

          // Neither this text nor the key after it, such as the newline of
          // a paste, may complete a pending key sequence, quoted insert, or
          // numeric argument.
          octave_rl_callback_sigcleanup ();

          // Keep a pasted newline with its text until the edit is applied.
          // A physical Ctrl-J remains a keystroke available to kbhit.
          bool submit = (session.input.type == kind::paste
                         && ! session.input.replace_from
                         && ! session.input.replace_length
                         && session.input.text.ends_with ('\n'));
          if (submit)
            session.input.text.pop_back ();

          if (session.input.replace_from || session.input.replace_length)
            octave_rl_replace_text (session.input.text.c_str (),
                                    session.input.replace_from,
                                    session.input.replace_length);
          else
            octave_rl_insert_text (session.input.text.c_str ());
          session.input = {};
          if (submit)
            session.input = {kind::keys, "\n"};
          gui_readline_redisplay ();
        }
    }

  finish_readline.run ();

  status = session.status;
  return session.line;
}
#endif

static std::string
quoting_filename (const std::string& text, int, char quote)
{
  if (quote)
    return text;
  else
    return ("'" + text);
}

// Try to parse a partial command line in reverse, excluding trailing TEXT.
// If it appears a variable has been indexed by () or {},
// return that expression,
// to allow autocomplete of field names of arrays of structures.
static std::string
find_indexed_expression (const std::string& text)
{
  std::string line = command_editor::get_line_buffer ();

  int pos = line.length () - text.length ();
  int curly_count = 0;
  int paren_count = 0;

  int last = --pos;

  while (pos >= 0 && (line[pos] == ')' || line[pos] == '}'))
    {
      if (line[pos] == ')')
        paren_count++;
      else
        curly_count++;

      while (curly_count + paren_count > 0 && --pos >= 0)
        {
          if (line[pos] == ')')
            paren_count++;
          else if (line[pos] == '(')
            paren_count--;
          else if (line[pos] == '}')
            curly_count++;
          else if (line[pos] == '{')
            curly_count--;
        }

      while (--pos >= 0 && line[pos] == ' ')
        ;
    }

  while (pos >= 0 && (isalnum (line[pos]) || line[pos] == '_'))
    pos--;

  if (++pos >= 0)
    return (line.substr (pos, last + 1 - pos));
  else
    return std::string ();
}

static string_vector
generate_struct_completions (const std::string& text,
                             std::string& prefix, std::string& hint)
{
  string_vector names;

  std::size_t pos = text.rfind ('.');
  bool array = false;

  if (pos != std::string::npos)
    {
      if (pos == text.length ())
        hint = "";
      else
        hint = text.substr (pos+1);

      prefix = text.substr (0, pos);

      if (prefix == "")
        {
          array = true;
          prefix = find_indexed_expression (text);
        }

      std::string base_name = prefix;

      pos = base_name.find_first_of ("{(. ");

      if (pos != std::string::npos)
        base_name = base_name.substr (0, pos);

      interpreter& interp = __get_interpreter__ ();

      if (interp.is_variable (base_name))
        {
          int parse_status;

          error_system& es = interp.get_error_system ();

          unwind_protect frame;

          frame.add (&error_system::set_discard_warning_messages, &es,
                     es.discard_warning_messages ());

          es.discard_warning_messages (true);

          try
            {
              octave_value tmp
                = interp.eval_string (prefix, true, parse_status);

              frame.run ();

              if (tmp.is_defined ()
                  && (tmp.isstruct () || tmp.isjava () || tmp.is_classdef_object ()))
                names = tmp.map_keys ();
            }
          catch (const execution_exception&)
            {
              interp.recover_from_exception ();
            }
        }
    }

  // Undo look-back that found the array expression,
  // but insert an extra "." to distinguish from the non-struct case.
  if (array)
    prefix = ".";

  return names;
}

// FIXME: this will have to be much smarter to work "correctly".
static bool
looks_like_struct (const std::string& text, char prev_char)
{
  bool retval = (! text.empty ()
                 && (text != "." || prev_char == ')' || prev_char == '}')
                 && text.find_first_of (sys::file_ops::dir_sep_chars ()) == std::string::npos
                 && text.find ("..") == std::string::npos
                 && text.rfind ('.') != std::string::npos);

  return retval;
}

// FIXME: make this generate filenames when appropriate.

static string_vector
generate_possible_completions (const std::string& text, std::string& prefix,
                               std::string& hint, bool& deemed_struct)
{
  string_vector names;

  prefix = "";

  char prev_char = command_editor::get_prev_char (text.length ());
  deemed_struct = looks_like_struct (text, prev_char);

  if (deemed_struct)
    names = generate_struct_completions (text, prefix, hint);
  else
    names = make_name_list ();

  // Sort and remove duplicates.

  names.sort (true);

  return names;
}

static bool
is_completing_dirfns ()
{
  static std::string dirfns_commands[] = {"cd", "isfile", "isfolder", "ls"};
  static const std::size_t DIRFNS_COMMANDS_LENGTH = 4;

  bool retval = false;

  std::string line = command_editor::get_line_buffer ();

  for (std::size_t i = 0; i < DIRFNS_COMMANDS_LENGTH; i++)
    {
      int index = line.find (dirfns_commands[i] + ' ');

      if (index == 0)
        {
          retval = true;
          break;
        }
    }

  return retval;
}

static std::string
generate_completion (const std::string& text, int state)
{
  std::string retval;

  static std::string prefix;
  static std::string hint;

  static std::size_t hint_len = 0;

  static int list_index = 0;
  static int name_list_len = 0;
  static int name_list_total_len = 0;
  static string_vector name_list;
  static string_vector file_name_list;

  static int matches = 0;

  if (state == 0)
    {
      list_index = 0;

      prefix = "";

      hint = text;

      // No reason to display symbols while completing a
      // file/directory operation.

      bool deemed_struct = false;

      if (is_completing_dirfns ())
        name_list = string_vector ();
      else
        name_list = generate_possible_completions (text, prefix, hint,
                    deemed_struct);

      name_list_len = name_list.numel ();

      // If the line was something like "a{1}." then text = "." but
      // we don't want to expand all the . files.
      if (! deemed_struct)
        {

          file_name_list = command_editor::generate_filename_completions (text);

          name_list.append (file_name_list);

        }

      name_list_total_len = name_list.numel ();

      hint_len = hint.length ();

      matches = 0;

      for (int i = 0; i < name_list_len; i++)
        if (hint == name_list[i].substr (0, hint_len))
          matches++;
    }

  if (name_list_total_len > 0 && matches > 0)
    {
      while (list_index < name_list_total_len)
        {
          std::string name = name_list[list_index];

          list_index++;

          if (hint == name.substr (0, hint_len))
            {
              // Special case: array reference forces prefix="."
              //               in generate_struct_completions ()
              if (list_index <= name_list_len && ! prefix.empty ())
                retval = (prefix == "." ? "" : prefix) + '.' + name;
              else
                retval = name;

              char prev_char =
                command_editor::get_prev_char (text.length ());

              if (matches == 1 && looks_like_struct (retval, prev_char))
                {
                  // Don't append anything, since we don't know
                  // whether it should be '(' or '.'.

                  command_editor::set_completion_append_character ('\0');
                }
              else
                {
                  input_system& input_sys = __get_input_system__ ();

                  command_editor::set_completion_append_character
                  (input_sys.completion_append_char ());
                }

              break;
            }
        }
    }

  return retval;
}

static int
internal_input_event_hook_fcn ()
{
  octave_quit ();

  input_system& input_sys = __get_input_system__ ();

  input_sys.run_input_event_hooks ();

  return 0;
}

// Use literal "octave" in default setting for PS1 instead of
// "\\s" to avoid setting the prompt to "octave.exe" or
// "octave-gui", etc.

input_system::input_system (interpreter& interp)
  : m_interpreter (interp), m_PS1 (R"(octave:\#> )"), m_PS2 ("> "),
    m_completion_append_char (' '), m_gud_mode (false),
    m_mfile_encoding ("utf-8"), m_auto_repeat_debug_command (true),
    m_last_debugging_command ("\n"), m_input_event_hook_functions (),
    m_initialized (false)
{ }

void
input_system::initialize (bool line_editing)
{
  if (m_initialized)
    return;

  // Force default line editor if we don't want readline editing.
  if (! line_editing)
    {
      command_editor::force_default_editor ();
      return;
    }

  // If we are using readline, this allows conditional parsing of the
  // .inputrc file.

  command_editor::set_name ("Octave");

  // FIXME: this needs to include a comma too, but that
  // causes trouble for the new struct element completion code.

  static const char *s = "\t\n !\"\'*+-/:;<=>(){}[\\]^`~";

  command_editor::set_basic_word_break_characters (s);

  command_editor::set_completer_word_break_characters (s);

  command_editor::set_basic_quote_characters (R"(")");

  command_editor::set_filename_quote_characters (" \t\n\\\"'<>=;|&()#$`?*[!:{");

  command_editor::set_completer_quote_characters (R"('")");

  command_editor::set_completion_function (generate_completion);

  command_editor::set_quoting_function (quoting_filename);

  command_editor::add_event_hook (internal_input_event_hook_fcn);

  m_initialized = true;
}

octave_value
input_system::PS1 (const octave_value_list& args, int nargout)
{
  return set_internal_variable (m_PS1, args, nargout, "PS1");
}

octave_value
input_system::PS2 (const octave_value_list& args, int nargout)
{
  return set_internal_variable (m_PS2, args, nargout, "PS2");
}

octave_value
input_system::completion_append_char (const octave_value_list& args,
                                      int nargout)
{
  return set_internal_variable (m_completion_append_char, args, nargout,
                                "completion_append_char");
}

octave_value
input_system::gud_mode (const octave_value_list& args, int nargout)
{
  return set_internal_variable (m_gud_mode, args, nargout, "__gud_mode__");
}

octave_value
input_system::mfile_encoding (const octave_value_list& args, int nargout)
{
  // Save current value in case there is an error in the additional
  // validation below.

  std::string saved_encoding = m_mfile_encoding;

  // We must pass the actual variable to change here for temporary
  // "local" settings to work properly.

  octave_value retval
    = set_internal_variable (m_mfile_encoding, args, nargout,
                             "mfile_encoding");

  // Additional validation if the encoding has changed.

  if (m_mfile_encoding != saved_encoding)
    {
      if (m_mfile_encoding.empty ())
        {
          m_mfile_encoding = "system";
        }
      else
        {
          std::transform (m_mfile_encoding.begin (),
                          m_mfile_encoding.end (),
                          m_mfile_encoding.begin (), ::tolower);

          std::string encoding = (m_mfile_encoding.compare ("system") == 0)
                                 ? octave_locale_charset_wrapper () : m_mfile_encoding;

          // Check for valid encoding name.
          void *codec
            = octave_iconv_open_wrapper (encoding.c_str (), "utf-8");

          if (codec == reinterpret_cast<void *> (-1))
            {
              m_mfile_encoding = saved_encoding;
              if (errno == EINVAL)
                error ("mfile_encoding: conversion from encoding '%s' "
                       "not supported", encoding.c_str ());
              else
                error ("mfile_encoding: error %d opening encoding '%s'",
                       errno, encoding.c_str ());
            }
          else
            octave_iconv_close_wrapper (codec);
        }

    }

  // Synchronize the related gui preference for editor encoding
  F__event_manager_gui_preference__ (m_interpreter, ovl ("editor/default_encoding", m_mfile_encoding));

  return retval;
}

// Get part of the directory that would be added to the load path
static std::string
load_path_dir (const std::string& dir)
{
  std::string lp_dir = dir;

  // strip trailing filesep
  std::size_t ipos = lp_dir.find_last_not_of (sys::file_ops::dir_sep_chars ());
  if (ipos != std::string::npos)
    lp_dir = lp_dir.erase (ipos+1);

  // strip trailing private folder
  ipos = lp_dir.find_last_of (sys::file_ops::dir_sep_chars ());
  if (ipos != std::string::npos
      && lp_dir.substr (ipos+1).compare ("private") == 0)
    {
      lp_dir = lp_dir.erase (ipos);
      ipos = lp_dir.find_last_of (sys::file_ops::dir_sep_chars ());
    }

  // strip trailing @class folder
  if (ipos != std::string::npos && lp_dir[ipos+1] == '@')
    {
      lp_dir = lp_dir.erase (ipos);
      ipos = lp_dir.find_last_of (sys::file_ops::dir_sep_chars ());
    }

  // strip (nested) +namespace folders
  while (ipos != std::string::npos && lp_dir[ipos+1] == '+')
    {
      lp_dir = lp_dir.erase (ipos);
      ipos = lp_dir.find_last_of (sys::file_ops::dir_sep_chars ());
    }

  return lp_dir;
}

std::string
input_system::dir_encoding (const std::string& dir)
{
  std::string enc = m_mfile_encoding;
  // use canonicalized path as key
  const std::string key = sys::canonicalize_file_name (dir);

  auto enc_it = m_dir_encoding.find (key);
  if (enc_it != m_dir_encoding.end ())
    enc = enc_it->second;

  return enc;
}

void
input_system::set_dir_encoding (const std::string& dir,
                                std::string& enc)
{
  // use lowercase
  std::transform (enc.begin (), enc.end (), enc.begin (), ::tolower);

  if (enc.compare ("delete") == 0)
    {
      // Remove path from map
      m_dir_encoding.erase (load_path_dir (dir));
      return;
    }
  else if (enc.compare ("utf-8"))
    {
      // Check for valid encoding name.
      // FIXME: This will probably not happen very often and opening the
      //        encoder doesn't take long.
      //        Should we cache working encoding identifiers anyway?
      void *codec
        = octave_iconv_open_wrapper (enc.c_str (), "utf-8");

      if (codec == reinterpret_cast<void *> (-1))
        {
          if (errno == EINVAL)
            error ("dir_encoding: conversion from encoding '%s' "
                   "not supported", enc.c_str ());
          else
            error ("dir_encoding: error %d opening encoding '%s'.",
                   errno, enc.c_str ());
        }
      else
        octave_iconv_close_wrapper (codec);
    }

  m_dir_encoding[load_path_dir (dir)] = enc;

  return;
}

octave_value
input_system::auto_repeat_debug_command (const octave_value_list& args,
    int nargout)
{
  return set_internal_variable (m_auto_repeat_debug_command, args, nargout,
                                "auto_repeat_debug_command");
}

bool
input_system::yes_or_no (const std::string& prompt)
{
  std::string prompt_string = prompt + "(yes or no) ";

  while (1)
    {
      bool eof = false;

      std::string input_buf = interactive_input (prompt_string, eof, true);

      if (input_buf == "yes")
        return true;
      else if (input_buf == "no")
        return false;
      else
        message (nullptr, "Please answer yes or no.");
    }
}

std::string
input_system::interactive_input (const std::string& s, bool& eof,
                                 bool interactive)
{
  return interactive_input (s, eof, interactive ? input_prompt::user
                                                : input_prompt::terminal);
}

std::string
input_system::interactive_input (const std::string& s, bool& eof,
                                 input_prompt purpose)
{
  Vlast_prompt_time.stamp ();

  if (Vdrawnow_requested && m_interpreter.interactive ())
    {
      bool eval_error = false;

      try
        {
          Fdrawnow (m_interpreter);
        }
      catch (const execution_exception& ee)
        {
          eval_error = true;

          m_interpreter.handle_exception (ee);
        }

      flush_stdout ();

      // We set Vdrawnow_requested to false even if there is an error in
      // drawnow so that the error doesn't reappear at every prompt.

      Vdrawnow_requested = false;

      if (eval_error)
        return "\n";
    }

  return gnu_readline (s, eof, purpose);
}

// If the user simply hits return, this will produce an empty matrix.

octave_value_list
input_system::get_user_input (const octave_value_list& args, int nargout)
{
  octave_value_list retval;

  std::string prompt = args(0).xstring_value ("input: unrecognized argument");

  bool read_as_string = false;
  if (args.length () == 2)  // `input (..., "s")`?
    {
      std::string literal
        = args(1).xstring_value ("input: second argument must be 's'.");
      if (literal.length () != 1 || literal[0] != 's')
        error ("input: second argument must be 's'.");

      read_as_string = true;
    }

  output_system& output_sys = m_interpreter.get_output_system ();

  output_sys.reset ();

  octave_diary << prompt;

  bool eof = false;

  std::string input_buf = interactive_input (prompt.c_str (), eof, true);

  if (input_buf.empty ())
    error ("input: reading user-input failed!");

  std::size_t len = input_buf.length ();

  octave_diary << input_buf;

  if (input_buf[len - 1] != '\n')
    octave_diary << "\n";

  if (read_as_string)
    {
      // FIXME: fix gnu_readline and octave_gets instead!
      if (input_buf.length () == 1 && input_buf[0] == '\n')
        retval(0) = "";
      else
        retval(0) = input_buf;
    }
  else
    {
      int parse_status = 0;

      retval
        = m_interpreter.eval_string (input_buf, true, parse_status, nargout);

      tree_evaluator& tw = m_interpreter.get_evaluator ();

      if (! tw.in_debug_repl () && retval.empty ())
        retval(0) = Matrix ();
    }

  return retval;
}

bool
input_system::have_input_event_hooks () const
{
  return ! m_input_event_hook_functions.empty ();
}

void
input_system::add_input_event_hook (const hook_function& hook_fcn)
{
  m_input_event_hook_functions.insert (hook_fcn.id (), hook_fcn);
}

bool
input_system::remove_input_event_hook (const std::string& hook_fcn_id)
{
  hook_function_list::iterator p
    = m_input_event_hook_functions.find (hook_fcn_id);

  if (p == m_input_event_hook_functions.end ())
    return false;

  m_input_event_hook_functions.erase (p);
  return true;
}

void
input_system::clear_input_event_hooks ()
{
  m_input_event_hook_functions.clear ();
}

gui_command_prompt *&
input_system::command_prompt ()
{
  static thread_local gui_command_prompt *prompt = nullptr;
  return prompt;
}

void
input_system::run_input_event_hooks ()
{
  m_input_event_hook_functions.run ({}, ! s_gui_readline_session);
}

void
input_system::run_gui_input_events (bool quit_requested)
{
  try
    {
      octave_quit ();
      // A normal close can run finish.m.  Keep the edit live if it vetoes,
      // and let it suspend the edit if it asks a question of its own.
      if (quit_requested && m_interpreter.get_event_manager ().acknowledge_readline_quit ())
        m_interpreter.quit (0, false, false);
      command_editor::run_event_hooks ();
    }
  catch (const execution_exception& ee)
    {
      m_interpreter.handle_exception (ee);
    }
}

void
input_system::wait_for_gui_ready ()
{
  event_manager& evmgr = m_interpreter.get_event_manager ();
  bool ready;
  do
    {
      ready = evmgr.wait_for_gui_ready (gui_event_interval_ms);
      // Give startup files the Command Window size known when the GUI
      // signaled readiness.  The window manager may resize it later.
      try
        {
          run_gui_input_events ();
        }
      catch (const interrupt_exception&)
        {
          m_interpreter.recover_from_exception ();
        }
    }
  while (! ready);
}

std::string
input_system::gnu_readline (const std::string& s, bool& eof,
                            [[maybe_unused]] input_prompt purpose)
{
  octave_quit ();

  eof = false;
  std::string retval;
#if defined (USE_READLINE)
  if (purpose == input_prompt::main || purpose == input_prompt::debugger
      || (purpose == input_prompt::user && m_interpreter.experimental_terminal_widget ()
          && application::is_gui_running ()))
    {
      auto *commands = (purpose == input_prompt::main || purpose == input_prompt::debugger)
                       ? std::exchange (command_prompt (), nullptr) : nullptr;
      for (;;)
        {
          gui_readline_status status;
          retval = gui_readline_session (m_interpreter, s, purpose, status, commands);
          if (status == gui_readline_status::closed)
            m_interpreter.quit (0, true);
          octave_quit ();
          if (status == gui_readline_status::interrupted)
            throw interrupt_exception ();
          if (status == gui_readline_status::quit)
            {
              // A close received inside getc must unwind Readline first.
              if (m_interpreter.get_event_manager ().acknowledge_readline_quit ())
                m_interpreter.quit (0, false, false);
            }
          else if (status == gui_readline_status::eof && purpose == input_prompt::main)
            m_interpreter.quit (0);
          else
            {
              eof = status == gui_readline_status::eof;
              if (commands && commands->history_continuation)
                command_prompt () = commands;
              break;
            }
          // A vetoed quit resumes this reader, including a pending PS2.
        }
    }
  else
#endif
    retval = command_editor::readline (s, eof);

  if (! eof && retval.empty ())
    retval = "\n";

  return retval;
}

std::string
base_reader::octave_gets (const std::string& prompt, bool& eof, input_prompt purpose)
{
  octave_quit ();

  eof = false;

  std::string retval;

  // Process pre input event hook function prior to flushing output and
  // printing the prompt.

  tree_evaluator& tw = m_interpreter.get_evaluator ();

  event_manager& evmgr = m_interpreter.get_event_manager ();

  if (purpose == input_prompt::terminal && tw.in_debug_repl ()
      && m_interpreter.experimental_terminal_widget () && application::is_gui_running ())
    purpose = input_prompt::debugger;
  if (m_interpreter.interactive ())
    {
      if (! tw.in_debug_repl ())
        evmgr.exit_debugger_event ();

      evmgr.pre_input_event ();

      evmgr.set_workspace ();
    }

  bool history_skip_auto_repeated_debugging_command = false;

  input_system& input_sys = m_interpreter.get_input_system ();

  pipe_handler_error_count = 0;

  output_system& output_sys = m_interpreter.get_output_system ();

  output_sys.reset ();

  octave_diary << prompt;

  auto *commands = ((purpose == input_prompt::main || purpose == input_prompt::debugger)
                    ? input_system::command_prompt () : nullptr);
  retval = input_sys.interactive_input (prompt, eof, purpose);

  // There is no need to update the load_path cache if there is no
  // user input.
  if (retval != "\n"
      && retval.find_first_not_of (" \t\n\r") != std::string::npos)
    {
      load_path& lp = m_interpreter.get_load_path ();

      lp.update ();

      if (tw.in_debug_repl ())
        input_sys.last_debugging_command (retval);
      else
        input_sys.last_debugging_command ("\n");
    }
  else if (tw.in_debug_repl () && input_sys.auto_repeat_debug_command ())
    {
      retval = input_sys.last_debugging_command ();
      history_skip_auto_repeated_debugging_command = true;
    }

  if (retval != "\n")
    {
      if (! history_skip_auto_repeated_debugging_command)
        {
          if (command_history::add (retval))
            evmgr.append_history (retval);
        }

      octave_diary << retval;

      if (! retval.empty () && retval.back () != '\n')
        octave_diary << "\n";
    }
  else
    octave_diary << "\n";

  // Process post input event hook function after the internal history
  // list has been updated.

  if (m_interpreter.interactive ())
    evmgr.post_input_event ();

  // The REPL evaluates a submitted source as one complete program.  Its
  // interactive parser has no line to consume for this turn.
  if (commands && ! commands->command.empty ())
    return "\n";

  return retval;
}

class terminal_reader : public base_reader
{
public:

  terminal_reader (interpreter& interp, input_prompt purpose)
    : base_reader (interp), m_purpose (purpose), m_eof (false), m_input_queue ()
  { }

  std::string get_input (const std::string& prompt, bool& eof);

  std::string input_source () const { return s_in_src; }

  bool input_from_terminal () const { return true; }

private:

  input_prompt m_purpose;
  bool m_eof;
  std::queue<std::string> m_input_queue;

  static const std::string s_in_src;
};

class file_reader : public base_reader
{
public:

  file_reader (interpreter& interp, FILE *f_arg)
    : base_reader (interp), m_file (f_arg)
  {
    input_system& input_sys = interp.get_input_system ();
    m_encoding = input_sys.mfile_encoding ();
  }

  file_reader (interpreter& interp, FILE *f_arg, const std::string& enc)
    : base_reader (interp), m_file (f_arg), m_encoding (enc) { }

  std::string get_input (const std::string& prompt, bool& eof);

  std::string input_source () const { return s_in_src; }

  bool input_from_file () const { return true; }

private:

  FILE *m_file;

  std::string m_encoding;

  static const std::string s_in_src;
};

class eval_string_reader : public base_reader
{
public:

  eval_string_reader (interpreter& interp, const std::string& str)
    : base_reader (interp), m_eval_string (str), m_offset (0)
  { }

  std::string get_input (const std::string& prompt, bool& eof);

  std::string input_source () const { return s_in_src; }

  bool input_from_eval_string () const { return true; }

private:

  std::string m_eval_string;

  // Start of the next line in m_eval_string.
  std::size_t m_offset;

  static const std::string s_in_src;
};

input_reader::input_reader (interpreter& interp, input_prompt purpose)
  : m_rep (new terminal_reader (interp, purpose))
{ }

input_reader::input_reader (interpreter& interp, FILE *file)
  : m_rep (new file_reader (interp, file))
{ }

input_reader::input_reader (interpreter& interp, FILE *file,
                            const std::string& enc)
  : m_rep (new file_reader (interp, file, enc))
{ }

input_reader::input_reader (interpreter& interp, const std::string& str)
  : m_rep (new eval_string_reader (interp, str))
{ }

const std::string base_reader::s_in_src ("invalid");

const std::string terminal_reader::s_in_src ("terminal");

// If octave_gets returns multiple lines, we cache the input and
// return it one line at a time.  Multiple input lines may happen when
// using readline and bracketed paste mode is enabled, for example.
// Instead of queueing lines here, it might be better to modify the
// grammar in the parser to handle multiple lines when working
// interactively.  See also bug #59938.

std::string
terminal_reader::get_input (const std::string& prompt, bool& eof)
{
  octave_quit ();

  eof = false;

  if (! m_input_queue.empty ())
    {
      // A buffered paste can supply the first line of a new command.
      // Any subsequent GUI read in this parse is a continuation.
      input_system::command_prompt () = nullptr;
    }
  else
    {
      std::string input = octave_gets (prompt, m_eof, m_purpose);

      std::size_t len = input.size ();

      if (len == 0)
        {
          if (m_eof)
            {
              eof = m_eof;
              return input;
            }
          else
            {
              // Can this happen, or will the string returned from
              // octave_gets always end in a newline character?

              input = "\n";
              len = 1;
            }
        }

      std::size_t beg = 0;
      while (beg < len)
        {
          std::size_t end = input.find ('\n', beg);

          if (end == std::string::npos)
            {
              m_input_queue.push (input.substr (beg));
              break;
            }
          else
            {
              m_input_queue.push (input.substr (beg, end-beg+1));
              beg = end + 1;
            }
        }
    }

  std::string retval = m_input_queue.front ();
  m_input_queue.pop ();

  if (m_input_queue.empty ())
    eof = m_eof;

  return retval;
}

const std::string file_reader::s_in_src ("file");

std::string
file_reader::get_input (const std::string& /*prompt*/, bool& eof)
{
  octave_quit ();

  eof = false;

  std::string src_str = fgets (m_file, eof);

  std::string mfile_encoding;

  if (m_encoding.empty ())
    {
      input_system& input_sys = m_interpreter.get_input_system ();
      mfile_encoding = input_sys.mfile_encoding ();
    }
  else
    mfile_encoding = m_encoding;

  std::string encoding;
  if (mfile_encoding.compare ("system") == 0)
    {
      encoding = octave_locale_charset_wrapper ();
      // encoding identifiers should consist of ASCII only characters
      std::transform (encoding.begin (), encoding.end (), encoding.begin (),
                      ::tolower);
    }
  else
    encoding = mfile_encoding;

  if (encoding.compare ("utf-8") == 0)
    {
      // Check for BOM and strip it
      if (src_str.compare (0, 3, "\xef\xbb\xbf") == 0)
        src_str.erase (0, 3);

      // replace invalid portions of the string
      // FIXME: Include file name that corresponds to m_file.
      if (string::u8_validate ("get_input", src_str) > 0)
        warning_with_id ("octave:get_input:invalid_utf8",
                         "Invalid UTF-8 byte sequences have been replaced.");
    }
  else
    {
      // convert encoding to UTF-8 before returning string
      const char *src = src_str.c_str ();
      std::size_t srclen = src_str.length ();

      std::size_t length;
      uint8_t *utf8_str;

      utf8_str = octave_u8_conv_from_encoding (encoding.c_str (), src, srclen,
                 &length);

      if (! utf8_str)
        error ("file_reader::get_input: "
               "converting from codepage '%s' to UTF-8: %s",
               encoding.c_str (), std::strerror (errno));

      unwind_action free_utf8_str ([utf8_str] () { ::free (utf8_str); });

      src_str = std::string (reinterpret_cast<char *> (utf8_str), length);
    }

  return src_str;
}

const std::string eval_string_reader::s_in_src ("eval_string");

std::string
eval_string_reader::get_input (const std::string& /*prompt*/, bool& eof)
{
  octave_quit ();

  // Return one line at a time, as for files, so that the lexer's current
  // input line is the one to show in error messages.

  eof = (m_offset >= m_eval_string.length ());

  if (eof)
    return "";

  std::size_t start = m_offset;
  std::size_t eol = m_eval_string.find_first_of ("\r\n", start);

  if (eol == std::string::npos)
    m_offset = m_eval_string.length ();
  else if (m_eval_string.compare (eol, 2, "\r\n") == 0)
    m_offset = eol + 2;
  else
    m_offset = eol + 1;

  return m_eval_string.substr (start, m_offset - start);
}

DEFMETHOD (input, interp, args, nargout,
           doc: /* -*- texinfo -*-
@deftypefn  {} {@var{ans} =} input (@var{prompt})
@deftypefnx {} {@var{ans} =} input (@var{prompt}, "s")
Print @var{prompt} and wait for user input.

For example,

@example
input ("Pick a number, any number! ")
@end example

@noindent
prints the prompt

@example
Pick a number, any number!
@end example

@noindent
and waits for the user to enter a value.  The string entered by the user
is evaluated as an expression, so it may be a literal constant, a variable
name, or any other valid Octave code.

The number of return arguments, their size, and their class depend on the
expression entered.

If you are only interested in getting a literal string value, you can call
@code{input} with the character string @qcode{"s"} as the second argument.
This tells Octave to return the string entered by the user directly, without
evaluating it first.

Because there may be output waiting to be displayed by the pager, it is a
good idea to always call @code{fflush (stdout)} before calling @code{input}.
 This will ensure that all pending output is written to the screen before
your prompt.
@seealso{yes_or_no, kbhit, pause, menu, listdlg}
@end deftypefn */)
{
  int nargin = args.length ();

  if (nargin < 1 || nargin > 2)
    print_usage ();

  input_system& input_sys = interp.get_input_system ();

  return input_sys.get_user_input (args, std::max (nargout, 1));
}

DEFMETHOD (yes_or_no, interp, args, ,
           doc: /* -*- texinfo -*-
@deftypefn {} {@var{ans} =} yes_or_no ("@var{prompt}")
Ask the user a yes-or-no question.

Return logical true if the answer is yes or false if the answer is no.

Takes one argument, @var{prompt}, which is the string to display when asking
the question.  @var{prompt} should end in a space; @code{yes-or-no} adds the
string @samp{(yes or no) } to it.  The user must confirm the answer with
@key{RET} and can edit it until it has been confirmed.
@seealso{input}
@end deftypefn */)
{
  int nargin = args.length ();

  if (nargin > 1)
    print_usage ();

  input_system& input_sys = interp.get_input_system ();

  std::string prompt;

  if (nargin == 1)
    prompt = args(0).xstring_value ("yes_or_no: PROMPT must be a string");

  return ovl (input_sys.yes_or_no (prompt));
}

DEFMETHOD (keyboard, interp, args, ,
           doc: /* -*- texinfo -*-
@deftypefn  {} {} keyboard ()
@deftypefnx {} {} keyboard ("@var{prompt}")
Stop m-file execution and enter debug mode.

When the @code{keyboard} function is executed, Octave prints a prompt and
waits for user input.  The input strings are then evaluated and the results
are printed.  This makes it possible to examine the values of variables
within a function, and to assign new values if necessary.  To leave the
prompt and return to normal execution type @samp{return} or @samp{dbcont}.
The @code{keyboard} function does not return an exit status.

If @code{keyboard} is invoked without arguments, a default prompt of
@samp{debug> } is used.
@seealso{dbstop, dbcont, dbquit}
@end deftypefn */)
{
  int nargin = args.length ();

  if (nargin > 1)
    print_usage ();

  tree_evaluator& tw = interp.get_evaluator ();

  if (nargin == 1)
    {
      std::string prompt
        = args(0).xstring_value ("keyboard: PROMPT must be a string");

      tw.keyboard (prompt);
    }
  else
    tw.keyboard ();

  return ovl ();
}

DEFUN (completion_matches, args, nargout,
       doc: /* -*- texinfo -*-
@deftypefn {} {@var{completion_list} =} completion_matches ("@var{hint}")
Generate possible word completions for Octave given the character sequence
@var{hint}.

This function is provided for the benefit of programs like Emacs which might be
controlling Octave and handling user input.  For example:

@example
@group
completion_matches ("sine")
@xresult{}
sinetone
sinewave
@end group
@end example

Programming Note: The current command number in Octave is not incremented when
this function is called.  This is a feature, not a bug.
@end deftypefn */)
{
  if (args.length () != 1)
    print_usage ();

  octave_value retval;

  std::string hint = args(0).string_value ();

  int n = 32;

  string_vector list (n);

  int k = 0;

  for (;;)
    {
      std::string cmd = generate_completion (hint, k);

      if (! cmd.empty ())
        {
          if (k == n)
            {
              n *= 2;
              list.resize (n);
            }

          list[k++] = cmd;
        }
      else
        {
          list.resize (k);
          break;
        }
    }

  if (nargout > 0)
    {
      if (! list.empty ())
        retval = list;
      else
        retval = "";
    }
  else
    {
      // We don't use string_vector::list_in_columns here
      // because it will be easier for Emacs if the names
      // appear in a single column.

      int len = list.numel ();

      for (int i = 0; i < len; i++)
        octave_stdout << list[i] << "\n";
    }

  octave_completion_matches_called = true;

  return retval;
}

/*
%!assert (ischar (completion_matches ("")))
%!assert (ischar (completion_matches ("a")))
%!assert (ischar (completion_matches (" ")))
%!assert (isempty (completion_matches (" ")))
%!assert (any (strcmp ("abs", deblank (cellstr (completion_matches (""))))))
%!assert (any (strcmp ("abs", deblank (cellstr (completion_matches ("a"))))))
%!assert (any (strcmp ("abs", deblank (cellstr (completion_matches ("ab"))))))
%!assert (any (strcmp ("abs", deblank (cellstr (completion_matches ("abs"))))))
%!assert (! any (strcmp ("abs", deblank (cellstr (completion_matches ("absa"))))))

%!error completion_matches ()
%!error completion_matches (1, 2)
*/

DEFUN (readline_read_init_file, args, ,
       doc: /* -*- texinfo -*-
@deftypefn  {} {} readline_read_init_file ()
@deftypefnx {} {} readline_read_init_file (@var{file})
Read the readline library initialization file @var{file}.

If @var{file} is omitted, read the default initialization file
(normally @file{~/.inputrc}).

@c FIXME: Texinfo @xref works for Info and HTML output formats.
@c        For PDF, replace with cross-reference in plain text.
@ifnottex
@xref{Readline Init File,,,readline, GNU Readline Library},
@end ifnottex
@iftex
See Section "Readline Init File" in @cite{GNU Readline Library},
@end iftex
for details.
@seealso{readline_re_read_init_file}
@end deftypefn */)
{
  int nargin = args.length ();

  if (nargin > 1)
    print_usage ();

  if (nargin == 0)
    command_editor::read_init_file ();
  else
    {
      std::string file = args(0).string_value ();

      command_editor::read_init_file (file);
    }

  return ovl ();
}

DEFUN (readline_re_read_init_file, args, ,
       doc: /* -*- texinfo -*-
@deftypefn {} {} readline_re_read_init_file ()
Re-read the last readline library initialization file that was read.

@c FIXME: Texinfo @xref works for Info and HTML output formats.
@c        For PDF, replace with cross-reference in plain text.
@ifnottex
@xref{Readline Init File,,,readline, GNU Readline Library},
@end ifnottex
@iftex
See Section "Readline Init File" in @cite{GNU Readline Library},
@end iftex
for details.
@seealso{readline_read_init_file}
@end deftypefn */)
{
  if (args.length () != 0)
    print_usage ();

  command_editor::re_read_init_file ();

  return ovl ();
}

DEFMETHOD (add_input_event_hook, interp, args, ,
           doc: /* -*- texinfo -*-
@deftypefn  {} {@var{id} =} add_input_event_hook (@var{fcn})
@deftypefnx {} {@var{id} =} add_input_event_hook (@var{fcn}, @var{data})
Add the named function or function handle @var{fcn} to the list of functions
to call periodically when Octave is waiting for input.

The function should have the form

@example
@var{fcn} (@var{data})
@end example

If @var{data} is omitted, Octave calls the function without any arguments.

The returned identifier may be used to remove the function handle from the
list of input hook functions.
@seealso{remove_input_event_hook}
@end deftypefn */)
{
  int nargin = args.length ();

  if (nargin < 1 || nargin > 2)
    print_usage ();

  octave_value user_data;

  if (nargin == 2)
    user_data = args(1);

  input_system& input_sys = interp.get_input_system ();

  hook_function hook_fcn (args(0), user_data);

  input_sys.add_input_event_hook (hook_fcn);

  return ovl (hook_fcn.id ());
}

DEFMETHOD (remove_input_event_hook, interp, args, ,
           doc: /* -*- texinfo -*-
@deftypefn  {} {} remove_input_event_hook (@var{name})
@deftypefnx {} {} remove_input_event_hook (@var{fcn_id})
Remove the named function or function handle with the given identifier
from the list of functions to call periodically when Octave is waiting
for input.
@seealso{add_input_event_hook}
@end deftypefn */)
{
  int nargin = args.length ();

  if (nargin < 1 || nargin > 2)
    print_usage ();

  std::string hook_fcn_id = args(0).xstring_value ("remove_input_event_hook: argument not valid as a hook function name or id");

  bool warn = (nargin < 2);

  input_system& input_sys = interp.get_input_system ();

  if (! input_sys.remove_input_event_hook (hook_fcn_id) && warn)
    warning ("remove_input_event_hook: %s not found in list",
             hook_fcn_id.c_str ());

  return ovl ();
}

DEFMETHOD (PS1, interp, args, nargout,
           doc: /* -*- texinfo -*-
@deftypefn  {} {@var{val} =} PS1 ()
@deftypefnx {} {@var{old_val} =} PS1 (@var{new_val})
@deftypefnx {} {@var{old_val} =} PS1 (@var{new_val}, "local")
Query or set the primary prompt string.

When executing interactively, Octave displays the primary prompt when it is
ready to read a command.

The default value of the primary prompt string is
@qcode{'octave:@backslashchar{}#> '}.  To change it, use a command like

@example
PS1 ('\u@@\H> ')
@end example

@noindent
which will result in the prompt @samp{boris@@kremvax> } for the user
@samp{boris} logged in on the host @samp{kremvax.kgb.su}.  Note that two
backslashes are required to enter a backslash into a double-quoted
character string.  @xref{Strings}.

You can also use ANSI escape sequences if your terminal supports them.
This can be useful for coloring the prompt.  For example,

@example
PS1 ('\[\033[01;31m\]\s:\#> \[\033[0m\]')
@end example

@noindent
will give the default Octave prompt a red coloring.

When called from inside a function with the @qcode{"local"} option, the
variable is changed locally for the function and any subroutines it calls.
The original variable value is restored when exiting the function.
@seealso{PS2, PS4}
@end deftypefn */)
{
  return interp.PS1 (args, nargout);
}

DEFMETHOD (PS2, interp, args, nargout,
           doc: /* -*- texinfo -*-
@deftypefn  {} {@var{val} =} PS2 ()
@deftypefnx {} {@var{old_val} =} PS2 (@var{new_val})
@deftypefnx {} {@var{old_val} =} PS2 (@var{new_val}, "local")
Query or set the secondary prompt string.

The secondary prompt is printed when Octave is expecting additional input to
complete a command.  For example, if you are typing a @code{for} loop that
spans several lines, Octave will print the secondary prompt at the beginning
of each line after the first.  The default value of the secondary prompt
string is @qcode{"> "}.

When called from inside a function with the @qcode{"local"} option, the
variable is changed locally for the function and any subroutines it calls.
The original variable value is restored when exiting the function.
@seealso{PS1, PS4}
@end deftypefn */)
{
  return interp.PS2 (args, nargout);
}

DEFMETHOD (completion_append_char, interp, args, nargout,
           doc: /* -*- texinfo -*-
@deftypefn  {} {@var{val} =} completion_append_char ()
@deftypefnx {} {@var{old_val} =} completion_append_char (@var{new_val})
@deftypefnx {} {@var{old_val} =} completion_append_char (@var{new_val}, "local")
Query or set the internal character variable that is appended to
successful command-line completion attempts.

The default value is @qcode{" "} (a single space).

When called from inside a function with the @qcode{"local"} option, the
variable is changed locally for the function and any subroutines it calls.
The original variable value is restored when exiting the function.
@end deftypefn */)
{
  input_system& input_sys = interp.get_input_system ();

  return input_sys.completion_append_char (args, nargout);
}

DEFMETHOD (__request_drawnow__,, args, ,
           doc: /* -*- texinfo -*-
@deftypefn  {} {} __request_drawnow__ ()
@deftypefnx {} {} __request_drawnow__ (@var{flag})
Undocumented internal function.
@end deftypefn */)
{
  int nargin = args.length ();

  if (nargin > 1)
    print_usage ();

  if (nargin == 0)
    Vdrawnow_requested = true;
  else
    Vdrawnow_requested = args(0).bool_value ();

  return ovl ();
}

DEFMETHOD (__gud_mode__, interp, args, nargout,
           doc: /* -*- texinfo -*-
@deftypefn {} {@var{state} =} __gud_mode__ ()
Undocumented internal function.
@end deftypefn */)
{
  input_system& input_sys = interp.get_input_system ();

  return input_sys.gud_mode (args, nargout);
}

DEFMETHOD (mfile_encoding, interp, args, nargout,
           doc: /* -*- texinfo -*-
@deftypefn  {} {@var{current_encoding} =} mfile_encoding ()
@deftypefnx {} {} mfile_encoding (@var{new_encoding})
@deftypefnx {} {@var{old_encoding} =} mfile_encoding (@var{new_encoding})
Query or set the encoding that is used for reading m-files.

The input and output are strings naming an encoding, e.g.,
@nospell{@qcode{"utf-8"}}.

This encoding is used by Octave's parser when reading m-files unless a
different encoding was set for a specific directory containing m-files using
the function @code{dir_encoding} or in a file @file{.oct-config} in that
directory.

The special value @qcode{"system"} selects the encoding that matches the system
locale.

If the m-file encoding is changed after the m-files have already been parsed,
the files have to be parsed again for that change to take effect.  That can be
triggered with the command @code{clear all}.

Additionally, this encoding is used to load and save files with the built-in
editor in Octave's GUI.

@seealso{dir_encoding}
@end deftypefn */)
{
  input_system& input_sys = interp.get_input_system ();

  return input_sys.mfile_encoding (args, nargout);
}

DEFALIAS (__mfile_encoding__, mfile_encoding);

DEFMETHOD (dir_encoding, interp, args, nargout,
           doc: /* -*- texinfo -*-
@deftypefn  {} {@var{current_encoding} =} dir_encoding (@var{dir})
@deftypefnx {} {} dir_encoding (@var{dir}, @var{new_encoding})
@deftypefnx {} {} dir_encoding (@var{dir}, "delete")
@deftypefnx {} {@var{old_encoding} =} dir_encoding (@var{dir}, @var{new_encoding})
Query or set the @var{encoding} that is used for reading m-files in @var{dir}.

The per-directory encoding overrides the (globally set) m-file encoding,
@pxref{XREFmfile_encoding,,@code{mfile_encoding}}.

The string @var{DIR} must match how the directory would appear in the load
path.

The @var{new_encoding} input must be a valid encoding identifier or
@qcode{"delete"}.  In the latter case, any per-directory encoding is removed
and the (globally set) m-file encoding will be used for the given @var{dir}.

The currently or previously used encoding is returned only if an output
argument is requested.

The directory encoding is automatically read from the file @file{.oct-config}
when a new path is added to the load path (for example with @code{addpath}).
To set the encoding for all files in the same folder, that file must contain
a line starting with @qcode{"encoding="} followed by the encoding identifier.

For example to set the file encoding for all files in the same folder to
ISO 8859-1 (Latin-1), create a file @file{.oct-config} with the following
content:

@example
encoding=iso8859-1
@end example

If the file encoding is changed after the files have already been parsed, the
files have to be parsed again for that change to take effect.  That can be done
with the command @code{clear all}.

@seealso{addpath, path, mfile_encoding}
@end deftypefn */)
{
  int nargin = args.length ();

  if (nargin < 1 || nargin > 2)
    print_usage ();

  std::string dir
    = args(0).xstring_value ("dir_encoding: DIR must be a string");

  octave_value retval;

  input_system& input_sys = interp.get_input_system ();

  if (nargout > 0)
    retval = input_sys.dir_encoding (dir);

  if (nargin > 1)
    {
      std::string encoding
        = args(1).xstring_value ("dir_encoding: ENCODING must be a string");

      input_sys.set_dir_encoding (dir, encoding);
    }

  return ovl (retval);

}

DEFMETHOD (auto_repeat_debug_command, interp, args, nargout,
           doc: /* -*- texinfo -*-
@deftypefn  {} {@var{val} =} auto_repeat_debug_command ()
@deftypefnx {} {@var{old_val} =} auto_repeat_debug_command (@var{new_val})
@deftypefnx {} {@var{old_val} =} auto_repeat_debug_command (@var{new_val}, "local")
Query or set the internal variable that controls whether debugging
commands are automatically repeated when the input line is empty (typing
just @key{RET}).

When called from inside a function with the @qcode{"local"} option, the
variable is changed locally for the function and any subroutines it calls.
The original variable value is restored when exiting the function.
@end deftypefn */)
{
  input_system& input_sys = interp.get_input_system ();

  return input_sys.auto_repeat_debug_command (args, nargout);
}

OCTAVE_END_NAMESPACE(octave)
