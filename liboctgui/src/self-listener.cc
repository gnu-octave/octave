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

////////////////////////////////////////////////////////////////////////
//
// TODO:
//    * We might want to filter output so that terminal escape sequences
//      are processed (see the Unix version of the legacy terminal widget)
//    * Maybe the self_listener could use a QString object instead
//      of a character array + length buffer?
//    * See also https://github.com/dmikushin/stdcapture and the stack
//      overflow discussion linked there.
//
////////////////////////////////////////////////////////////////////////

#if defined (HAVE_CONFIG_H)
#  include "config.h"
#endif

#include <algorithm>
#include <cerrno>
#include <climits>
#include <cstddef>
#include <cstring>

#include <unistd.h>

#if defined (OCTAVE_USE_WINDOWS_API)
#  include <io.h>
#  include <windows.h>
#else
#  include <poll.h>
#  include <sys/ioctl.h>
#  include <QSocketNotifier>
#endif

#include <QCoreApplication>
#include <QMessageBox>

#include "self-listener.h"

#include "fcntl-wrappers.h"
#include "oct-syscalls.h"

// The queue mutex serializes the availability check, read and enqueue.
int
self_listener::redir_stream::available () const
{
#if defined (OCTAVE_USE_WINDOWS_API)
  auto handle = reinterpret_cast<HANDLE> (_get_osfhandle (pipe_fd));
  DWORD size = 0;
  if (! PeekNamedPipe (handle, nullptr, 0, nullptr, &size, nullptr))
    return -1;
  return std::min<DWORD> (size, INT_MAX);
#else
  int size = 0;
  int status;
  do
    status = ::ioctl (pipe_fd, FIONREAD, &size);
  while (status < 0 && errno == EINTR);
  return status < 0 ? -1 : size;
#endif
}

int
self_listener::read (std::size_t index, QByteArray& buffer, int count)
{
  auto& stream = m_redir_streams[index];
  int start = buffer.size ();
  buffer.resize (start + count);
  int n;
  do
    n = ::read (stream.pipe_fd, buffer.data () + start, count);
  while (n < 0 && errno == EINTR);
  if (n < 0)
    {
      std::string err = std::strerror (errno);
      // The caller holds the queue mutex.  Stop and report on the GUI thread.
      QMetaObject::invokeMethod (this, [this, fd = stream.fd, err] ()
      {
        if (! m_stopping)
          {
            error_msg (tr ("Error reading from redirected stream fd = %1.").arg (fd), err);
            stop ();
          }
      }, Qt::QueuedConnection);
    }
  buffer.truncate (start + std::max<int> (n, 0));
  if (n > 0)
    stream.bytes_read += n;
  return n;
}

self_listener::self_listener (const std::vector<int>& fds,
                              const QString& caller,
                              QObject *parent)
  : QThread (parent),
    m_caller (caller),
    m_redir_streams ()
{
  connect (QCoreApplication::instance (), &QCoreApplication::aboutToQuit,
           this, &self_listener::stop);

  // Detach from the queue before the widget deletes its children.
  if (parent)
    connect (parent, &QObject::destroyed, this, &self_listener::stop);

  connect (this, &self_listener::finished,
           this, &self_listener::stop);

  connect (this, &self_listener::report_error, this,
           [this] (const QString& title, const QString& message)
           {
             if (! m_stopping)
               QMessageBox::critical (nullptr, title, message);
           });

  m_redir_streams.reserve (fds.size ());
  for (int fd : fds)
    {
      // Only the dup2 onto stdout or stderr should be inherited.  A child
      // holding the read end of its own output pipe can block forever.
      int old_fd = octave_dup_cloexec_wrapper (fd);
      if (old_fd < 0)
        {
          error_msg (tr ("Can not dup redirected stream with fd = %1.").arg (fd));
          return;
        }

      int pipe_fd[2] {};
      if (octave_pipe_cloexec_wrapper (pipe_fd) < 0)
        {
          std::string error_str = std::strerror (errno);
          ::close (old_fd);
          error_msg (tr ("Cannot create pipe for redirecting stream with fd = %1:")
                     .arg (fd), error_str);
          return;
        }
      std::string error_str;
      if (octave::sys::dup2 (pipe_fd[1], fd, error_str) < 0)
        {
          ::close (pipe_fd[0]);
          ::close (pipe_fd[1]);
          ::close (old_fd);
          error_msg (tr ("Cannot redirect stream with fd = %1.").arg (fd),
                     error_str);
          return;
        }

      ::close (pipe_fd[1]);

      m_redir_streams.push_back ({fd, old_fd, pipe_fd[0]});
    }
}

self_listener::~self_listener ()
{
  stop ();
}

void
self_listener::stop ()
{
  if (m_stopping.exchange (true))
    return;

  // Detach from the queue and wake a reader waiting for space before
  // joining it or closing any pipe descriptor.
  Q_EMIT stopping ();
  restore_streams ();
  quit ();
  wait ();

  for (const auto& rs : m_redir_streams)
    ::close (rs.pipe_fd);
}

void
self_listener::run ()
{
  if (m_redir_streams.empty () || m_stopping)
    return;

#if defined (OCTAVE_USE_WINDOWS_API)

  while (! m_stopping)
    {
      bool read_any = false;
      std::size_t broken_streams = 0;
      for (std::size_t i = 0; i < m_redir_streams.size (); ++i)
        {
          const auto& rs = m_redir_streams[i];
          int pending = rs.available ();
          if (pending > 0)
            {
              Q_EMIT ready_read (i);
              read_any = true;
            }
          else if (pending < 0)
            {
              DWORD err = GetLastError ();
              if (err != ERROR_BROKEN_PIPE)
                {
                  error_msg (tr ("Error while listening to redirected stream fd = %1.")
                             .arg (rs.fd), std::to_string (err));
                  return;
                }
              ++broken_streams;
            }
        }
      if (broken_streams == m_redir_streams.size ())
        break;
      if (! read_any)
        msleep (5);
    }

#else

  // The thread event loop wakes for pipe input and for quit (), even if
  // a subprocess still holds a copy of a redirected write descriptor.
  QObject owner;
  for (std::size_t i = 0; i < m_redir_streams.size (); ++i)
    {
      int pipe_fd = m_redir_streams[i].pipe_fd;
      auto *notifier = new QSocketNotifier (pipe_fd, QSocketNotifier::Read,
                                            &owner);
      connect (notifier, &QSocketNotifier::activated, notifier,
               [this, i, pipe_fd, notifier] ()
               {
                 // The interpreter may already have drained this notification.
                 struct pollfd ready {pipe_fd, POLLIN, 0};
                 if (::poll (&ready, 1, 0) > 0)
                   {
                     if (ready.revents & POLLIN)
                       Q_EMIT ready_read (i);
                     else if (ready.revents & (POLLHUP | POLLERR | POLLNVAL))
                       notifier->setEnabled (false);
                   }
               });
    }

  exec ();
#endif
}

void
self_listener::restore_streams ()
{
  for (auto& rs : m_redir_streams)
    if (rs.old_fd >= 0)
      {
        octave::sys::dup2 (rs.old_fd, rs.fd);
        ::close (rs.old_fd);
        rs.old_fd = -1;
      }
}

void
self_listener::error_msg (const QString& msg, const std::string& err_str)
{
  QString title = QString ("Octave");
  QString info = QString ();

  if (! m_caller.isEmpty ())
    {
      title = title + QString (" ") + m_caller;
      info = QString (tr ("\nOutput redirection in ")) +
             m_caller + QString (tr (" won't work."));
    }

  std::string err_msg = err_str;
  if (err_msg.empty ())
    err_msg = std::strerror (errno);

  QString error_message = msg + info +
                          QString (tr ("\nError: ")) +
                          QString::fromStdString (err_msg);

  Q_EMIT report_error (title, error_message);
}
