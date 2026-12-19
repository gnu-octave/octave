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

// Use the GNU readline library for command line editing and history.

#if ! defined (octave_input_h)
#define octave_input_h 1

#include "octave-config.h"

#include <cstddef>
#include <cstdio>

#include <memory>
#include <optional>
#include <string>
#include <unordered_map>

#include "hook-fcn.h"
#include "oct-time.h"
#include "ovl.h"
#include "pager.h"

// TRUE after a call to completion_matches.
extern OCTINTERP_API bool octave_completion_matches_called;

// TRUE if the plotting system has requested a call to drawnow at
// the next user prompt.
extern OCTINTERP_API bool Vdrawnow_requested;

extern OCTINTERP_API octave::sys::time Vlast_prompt_time;

class octave_value;

OCTAVE_BEGIN_NAMESPACE(octave)

class interpreter;

enum class input_prompt { terminal, user, main, debugger };

struct gui_readline_draft
{
  std::string text;
  int point = 0;
  int mark = 0;
  int history_pos = -1;
};

// Each REPL, including a nested debugger, owns its unfinished edit.
struct gui_command_prompt
{
  bool history_continuation = false;
  std::optional<gui_readline_draft> draft;
  std::string command;
};

struct debugger_prompt_wakeup { };

class input_system
{
public:

  input_system (interpreter& interp);

  void initialize (bool line_editing);

  octave_value PS1 (const octave_value_list& args, int nargout);

  std::string PS1 () const { return m_PS1; }

  std::string PS1 (const std::string& s)
  {
    std::string val = m_PS1;
    m_PS1 = s;
    return val;
  }

  void set_PS1 (const std::string& s) { m_PS1 = s; }

  octave_value PS2 (const octave_value_list& args, int nargout);

  std::string PS2 () const { return m_PS2; }

  std::string PS2 (const std::string& s)
  {
    std::string val = m_PS2;
    m_PS2 = s;
    return val;
  }

  void set_PS2 (const std::string& s) { m_PS2 = s; }

  std::string last_debugging_command () const
  {
    return m_last_debugging_command;
  }

  std::string last_debugging_command (const std::string& s)
  {
    std::string val = m_last_debugging_command;
    m_last_debugging_command = s;
    return val;
  }

  octave_value
  completion_append_char (const octave_value_list& args, int nargout);

  char completion_append_char () const
  {
    return m_completion_append_char;
  }

  char completion_append_char (char c)
  {
    char val = m_completion_append_char;
    m_completion_append_char = c;
    return val;
  }

  void set_completion_append_char (char c) { m_completion_append_char = c; }

  octave_value gud_mode (const octave_value_list& args, int nargout);

  bool gud_mode () const { return m_gud_mode; }

  bool gud_mode (bool flag)
  {
    bool val = m_gud_mode;
    m_gud_mode = flag;
    return val;
  }

  void set_gud_mode (bool flag) { m_gud_mode = flag; }

  octave_value mfile_encoding (const octave_value_list& args, int nargout);

  std::string mfile_encoding () const { return m_mfile_encoding; }

  std::string mfile_encoding (const std::string& s)
  {
    std::string val = m_mfile_encoding;
    m_mfile_encoding = s;
    return val;
  }

  void set_mfile_encoding (const std::string& s) { m_mfile_encoding = s; }

  std::string dir_encoding (const std::string& dir);

  void set_dir_encoding (const std::string& dir, std::string& enc);

  octave_value
  auto_repeat_debug_command (const octave_value_list& args, int nargout);

  bool auto_repeat_debug_command () const
  {
    return m_auto_repeat_debug_command;
  }

  bool auto_repeat_debug_command (bool val)
  {
    bool old_val = m_auto_repeat_debug_command;
    m_auto_repeat_debug_command = val;
    return old_val;
  }

  bool yes_or_no (const std::string& prompt);

  std::string interactive_input (const std::string& s, bool& eof,
                                 bool interactive = false);

  std::string interactive_input (const std::string& s, bool& eof,
                                 input_prompt prompt);

  octave_value_list
  get_user_input (const octave_value_list& args, int nargout);

  bool have_input_event_hooks () const;

  void add_input_event_hook (const hook_function& hook_fcn);

  bool remove_input_event_hook (const std::string& hook_fcn_id);

  void clear_input_event_hooks ();

  void run_input_event_hooks ();

  // Accessed only on the interpreter thread.  A primary prompt claims the
  // command slot.  A History row keeps it available for its continuations.
  static gui_command_prompt *& command_prompt ();

  static bool inside_gui_readline ();

  static bool at_suspended_gui_prompt (std::size_t stack_size);

  static bool suspend_gui_readline ();

  void run_gui_input_events (bool quit_requested = false);
  void wait_for_gui_ready ();

private:

  interpreter& m_interpreter;

  // Primary prompt string.
  std::string m_PS1;

  // Secondary prompt string.
  std::string m_PS2;

  // Character to append after successful command-line completion
  // attempts.
  char m_completion_append_char;

  // TRUE if we are running in the Emacs GUD mode.
  bool m_gud_mode;

  // Codepage which is used to read .m files
  std::string m_mfile_encoding;

  // map of directories -> used mfile encoding
  std::unordered_map<std::string, std::string> m_dir_encoding;

  // TRUE means repeat last debug command if the user just types RET.
  bool m_auto_repeat_debug_command;

  // If we are in debugging mode, this is the last command entered,
  // so that we can repeat the previous command if the user just
  // types RET.
  std::string m_last_debugging_command;

  hook_function_list m_input_event_hook_functions;

  bool m_initialized;

  std::string gnu_readline (const std::string& s, bool& eof,
                            input_prompt prompt);
};

class base_reader
{
public:

  friend class input_reader;

  base_reader (interpreter& interp)
    : m_interpreter (interp)
  { }

  OCTAVE_DISABLE_CONSTRUCT_COPY_MOVE (base_reader)

  virtual ~base_reader () = default;

  virtual std::string get_input (const std::string& prompt, bool& eof) = 0;

  virtual std::string input_source () const { return s_in_src; }

  std::string octave_gets (const std::string& prompt, bool& eof, input_prompt purpose);

  virtual bool input_from_terminal () const { return false; }

  virtual bool input_from_file () const { return false; }

  virtual bool input_from_eval_string () const { return false; }

protected:

  interpreter& m_interpreter;

private:

  static const std::string s_in_src;
};

class input_reader
{
public:

  input_reader () = delete;

  input_reader (interpreter& interp, input_prompt purpose = input_prompt::terminal);

  input_reader (interpreter& interp, FILE *file);

  input_reader (interpreter& interp, FILE *file, const std::string& enc);

  input_reader (interpreter& interp, const std::string& str);

  OCTAVE_DEFAULT_COPY_DELETE (input_reader)

  std::string get_input (const std::string& prompt, bool& eof)
  {
    return m_rep->get_input (prompt, eof);
  }

  std::string input_source () const
  {
    return m_rep->input_source ();
  }

  bool input_from_terminal () const
  {
    return m_rep->input_from_terminal ();
  }

  bool input_from_file () const
  {
    return m_rep->input_from_file ();
  }

  bool input_from_eval_string () const
  {
    return m_rep->input_from_eval_string ();
  }

private:

  std::shared_ptr<base_reader> m_rep;
};

OCTAVE_END_NAMESPACE(octave)

#endif
