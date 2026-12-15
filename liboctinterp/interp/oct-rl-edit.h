////////////////////////////////////////////////////////////////////////
//
// Copyright (C) 2000-2026 The Octave Project Developers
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

#if ! defined (octave_oct_rl_edit_h)
#define octave_oct_rl_edit_h 1

#include "octave-config.h"

#if defined (__cplusplus)
#  include <cstdio>
#else
#  include <stdio.h>
#endif

typedef int (*rl_startup_hook_fcn_ptr) (void);

typedef int (*rl_pre_input_hook_fcn_ptr) (void);

typedef int (*rl_event_hook_fcn_ptr) (void);

typedef void (*rl_void_fcn_ptr) (void);

typedef void (*rl_prep_term_fcn_ptr) (int);

typedef int (*rl_getc_fcn_ptr) (FILE *);

typedef void (*rl_line_handler_fcn_ptr) (char *);

typedef void (*rl_completion_display_fcn_ptr) (char **, int, int);

typedef int (*rl_fcn_ptr) (int, int);

typedef char ** (*rl_attempted_completion_fcn_ptr) (const char *, int, int);

typedef char * (*rl_completer_fcn_ptr) (const char *, int);

typedef char * (*rl_completion_hook_fcn_ptr) (void);

typedef char * (*rl_quoting_fcn_ptr) (char *, int, char *);

typedef char * (*rl_dequoting_fcn_ptr) (char *, int);

typedef int (*rl_char_is_quoted_fcn_ptr) (char *, int);

typedef int (*rl_command_fcn_ptr) (int, int);

#if defined (__cplusplus)
extern "C"
{
#endif

extern void octave_rl_redisplay (void);

extern int octave_rl_screen_height (void);

extern int octave_rl_screen_width (void);

extern void octave_rl_enable_paren_matching (int);

extern int octave_rl_erase_empty_line (int);

extern void octave_rl_clear_screen (int skip_redisplay);

extern void octave_rl_resize_terminal (void);

extern void octave_rl_resize_terminal (void);

extern void octave_rl_set_screen_size (int ht, int wd);

extern void octave_rl_restore_terminal_state (void);

extern char * octave_rl_copy_line (void);

extern OCTINTERP_API void
octave_rl_replace_line (const char *s, int clear_undo);

extern void octave_rl_kill_full_line (void);

extern OCTINTERP_API void octave_rl_insert_text (const char *);
extern void octave_rl_replace_text (const char *, int, int);
extern void octave_rl_delete_text (int start, int end);

extern int octave_rl_newline (int, int);

extern OCTINTERP_API const char * octave_rl_line_buffer (void);

extern const char * octave_rl_display_prompt (void);

extern int octave_rl_mark (void);
extern void octave_rl_restore_position (int point, int mark);

extern OCTINTERP_API int octave_rl_point (void);

extern int octave_rl_do_undo (void);

extern void octave_rl_clear_undo_list (void);

extern void octave_rl_set_name (const char *);

extern char * octave_rl_readline (const char *);

extern void octave_rl_set_input_stream (FILE *);

extern FILE * octave_rl_get_input_stream (void);

extern void octave_rl_set_output_stream (FILE *);

extern FILE * octave_rl_get_output_stream (void);

extern void octave_rl_read_init_file (const char *);

extern void octave_rl_re_read_init_file (void);

extern int octave_rl_filename_completion_desired (int);

extern int octave_rl_filename_quoting_desired (int);

extern int octave_rl_prefer_env_winsize (int);

extern void octave_rl_done (int);

extern char * octave_rl_filename_completion_function (const char *, int);

extern void octave_rl_set_basic_word_break_characters (const char *);

extern void octave_rl_set_completer_word_break_characters (const char *);

extern const char * octave_rl_get_completer_word_break_characters (void);

extern void octave_rl_set_completion_word_break_hook (rl_completion_hook_fcn_ptr);

extern void octave_rl_set_basic_quote_characters (const char *);

extern void octave_rl_set_filename_quote_characters (const char *);

extern void octave_rl_set_completer_quote_characters (const char *);

extern void octave_rl_set_completion_append_character (char);

extern void
octave_rl_set_completion_function (rl_attempted_completion_fcn_ptr);

extern void
octave_rl_set_quoting_function (rl_quoting_fcn_ptr);

extern void
octave_rl_set_dequoting_function (rl_dequoting_fcn_ptr);

extern void octave_rl_set_char_is_quoted_function (rl_char_is_quoted_fcn_ptr);

extern void octave_rl_set_startup_hook (rl_startup_hook_fcn_ptr);

extern rl_startup_hook_fcn_ptr octave_rl_get_startup_hook (void);

extern void octave_rl_set_pre_input_hook (rl_startup_hook_fcn_ptr);

extern rl_pre_input_hook_fcn_ptr octave_rl_get_pre_input_hook (void);

extern void octave_rl_set_event_hook (rl_event_hook_fcn_ptr f);

extern rl_event_hook_fcn_ptr octave_rl_get_event_hook (void);

extern char **
octave_rl_completion_matches (const char *, rl_completer_fcn_ptr);

extern char octave_rl_prompt_start_ignore (void);

extern char octave_rl_prompt_end_ignore (void);

extern void octave_rl_add_defun (const char *, rl_fcn_ptr, int);

extern void octave_rl_set_terminal_name (const char *);

extern void octave_rl_initialize (void);

extern OCTINTERP_API void
octave_rl_set_redisplay_function (rl_void_fcn_ptr);

extern OCTINTERP_API rl_void_fcn_ptr octave_rl_get_redisplay_function (void);

extern OCTINTERP_API void
octave_rl_set_prep_term_function (rl_prep_term_fcn_ptr);

extern OCTINTERP_API rl_prep_term_fcn_ptr
octave_rl_get_prep_term_function (void);

extern OCTINTERP_API void
octave_rl_set_deprep_term_function (rl_void_fcn_ptr);

extern OCTINTERP_API rl_void_fcn_ptr
octave_rl_get_deprep_term_function (void);

extern OCTINTERP_API void
octave_rl_set_getc_function (rl_getc_fcn_ptr);

extern OCTINTERP_API rl_getc_fcn_ptr octave_rl_get_getc_function (void);

extern rl_event_hook_fcn_ptr
octave_rl_set_input_available_hook (rl_event_hook_fcn_ptr);

extern OCTINTERP_API void
octave_rl_set_completion_display_matches_hook (rl_completion_display_fcn_ptr);

extern OCTINTERP_API rl_completion_display_fcn_ptr
octave_rl_get_completion_display_matches_hook (void);

extern OCTINTERP_API int octave_rl_completion_display_width (void);

extern OCTINTERP_API int octave_rl_print_completions_horizontally (void);

extern OCTINTERP_API void
octave_rl_callback_handler_install (const char *, rl_line_handler_fcn_ptr);

extern OCTINTERP_API void
octave_rl_callback_handler_remove (void);

extern int octave_rl_in_history_search (void);

extern int octave_rl_reading_more_input (void);

extern void octave_rl_cancel_history_search (void);

extern void octave_rl_callback_sigcleanup (void);

extern void octave_rl_clear_pending_input (void);

extern OCTINTERP_API void
octave_rl_callback_read_char (void);

/* Return nonzero if octave_rl_callback_read_char must be called again
   before Readline is given another key.  */
extern int octave_rl_callback_unfinished (void);

extern OCTINTERP_API int octave_rl_stuff_char (int);

extern int octave_rl_history_search_forward (int, int);

extern int octave_rl_history_search_backward (int, int);

extern int octave_rl_ctrl (char);

extern int octave_rl_meta (char);

extern void octave_rl_recover_from_interrupt (void);

#if defined (__cplusplus)
}
#endif

#endif
