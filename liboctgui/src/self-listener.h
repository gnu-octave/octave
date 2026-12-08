////////////////////////////////////////////////////////////////////////
//
// self-listener: redirection of output streams
//
// Copyright (C) 2024-2026 The Octave Project Developers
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

#if ! defined (octave_self_listener_h)
#define octave_self_listener_h 1

#include <QByteArray>
#include <QThread>

#include <atomic>
#include <cstddef>
#include <string>
#include <vector>

class self_listener : public QThread
{
  Q_OBJECT

public:

  explicit self_listener (const std::vector<int>& fds,
                          const QString& caller = QString (),
                          QObject *parent = nullptr);

  ~self_listener () override;

  struct redir_stream
  {
    int fd;         // File descriptor of stream
    int old_fd;     // Store file descriptor for restore later
    int pipe_fd;    // file descriptor of pipe used for redirection
    qint64 bytes_read = 0;

    int available () const;
  };

  const std::vector<redir_stream>& streams () const { return m_redir_streams; }
  int read (std::size_t index, QByteArray& buffer, int count);

Q_SIGNALS:

  void ready_read (std::size_t index);
  void stopping ();
  void report_error (const QString& title, const QString& message);

protected:

  void run () override;

private:

  void stop ();
  void restore_streams ();
  void error_msg (const QString& msg, const std::string& err_str = std::string ());

  QString m_caller;

  std::vector<redir_stream> m_redir_streams;
  std::atomic<bool> m_stopping {false};
};

#endif
