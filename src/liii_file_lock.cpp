//
// Copyright (C) 2026 The Goldfish Scheme Authors
//
// Licensed under the Apache License, Version 2.0 (the "License");
// you may not use this file except in compliance with the License.
// You may obtain a copy of the License at
//
// http://www.apache.org/licenses/LICENSE-2.0
//
// Unless required by applicable law or agreed to in writing, software
// distributed under the License is distributed on an "AS IS" BASIS,
// WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
// See the License for the specific language governing permissions and
// limitations under the License.
//

#include "s7.h"
#include <cerrno>
#include <chrono>
#include <cstdio>
#include <cstring>
#include <mutex>
#include <new>
#include <tbox/tbox.h>
#include <thread>
#include <unordered_map>

#ifdef TB_CONFIG_OS_WINDOWS
#include <windows.h>
#elif !defined(__EMSCRIPTEN__)
#include <fcntl.h>
#include <sys/file.h>
#include <sys/stat.h>
#include <unistd.h>
#endif

namespace goldfish {

inline void
glue_define (s7_scheme* sc, const char* name, const char* desc, s7_function f, s7_int required, s7_int optional) {
  s7_pointer cur_env= s7_curlet (sc);
  s7_pointer func   = s7_make_typed_function (sc, name, f, required, optional, false, desc, NULL);
  s7_define (sc, cur_env, s7_make_symbol (sc, name), func);
}

struct FileLockHandle {
#ifdef TB_CONFIG_OS_WINDOWS
  HANDLE     file      = INVALID_HANDLE_VALUE;
  OVERLAPPED overlapped= {};
#else
  int fd= -1;
#endif
  bool locked= false;
};

static std::mutex                             g_file_lock_type_mtx;
static std::unordered_map<s7_scheme*, s7_int> g_file_lock_type_tags;

static s7_int
file_lock_type_tag (s7_scheme* sc) {
  std::lock_guard<std::mutex> lock (g_file_lock_type_mtx);
  auto                        it= g_file_lock_type_tags.find (sc);
  return (it != g_file_lock_type_tags.end ()) ? it->second : 0;
}

static s7_pointer
file_lock_os_error (s7_scheme* sc, const char* message, int error_code) {
  char text[512];
#ifdef TB_CONFIG_OS_WINDOWS
  std::snprintf (text, sizeof (text), "%s (Windows error %d)", message, error_code);
#else
  std::snprintf (text, sizeof (text), "%s: %s", message, std::strerror (error_code));
#endif
  return s7_error (sc, s7_make_symbol (sc, "os-error"), s7_list (sc, 1, s7_make_string (sc, text)));
}

static bool
file_lock_handle_p (s7_scheme* sc, s7_pointer obj) {
  return s7_is_c_object (obj) && s7_c_object_type (obj) == file_lock_type_tag (sc);
}

static FileLockHandle*
file_lock_handle_value (s7_pointer obj) {
  return static_cast<FileLockHandle*> (s7_c_object_value (obj));
}

static void
file_lock_handle_close (FileLockHandle* lock) {
  if (lock == nullptr) return;
#ifdef TB_CONFIG_OS_WINDOWS
  if (lock->file != INVALID_HANDLE_VALUE) {
    if (lock->locked) UnlockFileEx (lock->file, 0, 1, 0, &lock->overlapped);
    CloseHandle (lock->file);
    lock->file= INVALID_HANDLE_VALUE;
  }
#elif !defined(__EMSCRIPTEN__)
  if (lock->fd >= 0) {
    if (lock->locked) flock (lock->fd, LOCK_UN);
    close (lock->fd);
    lock->fd= -1;
  }
#endif
  lock->locked= false;
}

static void
file_lock_handle_free (void* value) {
  auto* lock= static_cast<FileLockHandle*> (value);
  if (lock != nullptr) {
    file_lock_handle_close (lock);
    delete lock;
  }
}

static s7_pointer
f_file_lock_p (s7_scheme* sc, s7_pointer args) {
  return s7_make_boolean (sc, file_lock_handle_p (sc, s7_car (args)));
}

static s7_pointer
f_file_lock_acquire (s7_scheme* sc, s7_pointer args) {
  s7_pointer path_arg= s7_car (args);
  if (!s7_is_string (path_arg)) {
    return s7_error (sc, s7_make_symbol (sc, "type-error"),
                     s7_list (sc, 2, s7_make_string (sc, "file-lock-acquire: path must be a string"), path_arg));
  }
  if (std::strlen (s7_string (path_arg)) != static_cast<size_t> (s7_string_length (path_arg))) {
    return s7_error (sc, s7_make_symbol (sc, "value-error"),
                     s7_list (sc, 1, s7_make_string (sc, "file-lock-acquire: path must not contain NUL bytes")));
  }
  s7_int timeout_ms= 0;
  if (s7_is_pair (s7_cdr (args))) {
    s7_pointer timeout_arg= s7_cadr (args);
    if (!s7_is_integer (timeout_arg)) {
      return s7_error (
          sc, s7_make_symbol (sc, "type-error"),
          s7_list (sc, 2, s7_make_string (sc, "file-lock-acquire: timeout-ms must be an integer"), timeout_arg));
    }
    timeout_ms= s7_integer (timeout_arg);
    if (timeout_ms < 0) {
      return s7_error (
          sc, s7_make_symbol (sc, "value-error"),
          s7_list (sc, 2, s7_make_string (sc, "file-lock-acquire: timeout-ms must be non-negative"), timeout_arg));
    }
  }

#ifdef __EMSCRIPTEN__
  return file_lock_os_error (sc, "file-lock-acquire: operating-system locks are unavailable on WebAssembly", ENOSYS);
#else
  auto* lock= new (std::nothrow) FileLockHandle;
  if (lock == nullptr) {
    return file_lock_os_error (sc, "file-lock-acquire: unable to allocate lock handle", ENOMEM);
  }
  const char* path= s7_string (path_arg);
#ifdef TB_CONFIG_OS_WINDOWS
  wchar_t wide_path[32768];
  if (MultiByteToWideChar (CP_UTF8, MB_ERR_INVALID_CHARS, path, -1, wide_path,
                           static_cast<int> (sizeof (wide_path) / sizeof (wide_path[0]))) == 0) {
    int error_code= static_cast<int> (GetLastError ());
    delete lock;
    return file_lock_os_error (sc, "file-lock-acquire: invalid UTF-8 path", error_code);
  }
  lock->file= CreateFileW (wide_path, GENERIC_READ | GENERIC_WRITE, FILE_SHARE_READ | FILE_SHARE_WRITE, nullptr,
                           OPEN_ALWAYS, FILE_ATTRIBUTE_NORMAL | FILE_FLAG_OPEN_REPARSE_POINT, nullptr);
  if (lock->file == INVALID_HANDLE_VALUE) {
    int error_code= static_cast<int> (GetLastError ());
    delete lock;
    return file_lock_os_error (sc, "file-lock-acquire: unable to open lock file", error_code);
  }
  BY_HANDLE_FILE_INFORMATION info;
  if (!GetFileInformationByHandle (lock->file, &info)) {
    int error_code= static_cast<int> (GetLastError ());
    file_lock_handle_close (lock);
    delete lock;
    return file_lock_os_error (sc, "file-lock-acquire: unable to inspect lock file", error_code);
  }
  if ((info.dwFileAttributes & (FILE_ATTRIBUTE_REPARSE_POINT | FILE_ATTRIBUTE_DIRECTORY)) != 0) {
    file_lock_handle_close (lock);
    delete lock;
    return file_lock_os_error (sc, "file-lock-acquire: lock file must not be a reparse point or directory",
                               ERROR_ACCESS_DENIED);
  }
#else
  struct stat pre_st;
  if (lstat (path, &pre_st) == 0 && !S_ISREG (pre_st.st_mode)) {
    delete lock;
    return file_lock_os_error (sc, "file-lock-acquire: lock file must be a regular file (not a symlink or special file)",
                               EINVAL);
  }
  int open_flags= O_RDWR | O_CREAT;
#ifdef O_CLOEXEC
  open_flags|= O_CLOEXEC;
#endif
#ifdef O_NOFOLLOW
  open_flags|= O_NOFOLLOW;
#endif
#ifdef O_NONBLOCK
  open_flags|= O_NONBLOCK;
#endif
  lock->fd= open (path, open_flags, 0666);
  if (lock->fd < 0) {
    int error_code= errno;
    delete lock;
    return file_lock_os_error (sc, "file-lock-acquire: unable to open lock file", error_code);
  }
  struct stat st;
  if (fstat (lock->fd, &st) != 0) {
    int error_code= errno;
    file_lock_handle_close (lock);
    delete lock;
    return file_lock_os_error (sc, "file-lock-acquire: unable to inspect lock file", error_code);
  }
  if (!S_ISREG (st.st_mode)) {
    file_lock_handle_close (lock);
    delete lock;
    return file_lock_os_error (sc, "file-lock-acquire: lock file must be a regular file", EINVAL);
  }
  int fd_flags= fcntl (lock->fd, F_GETFD);
  if (fd_flags < 0 || fcntl (lock->fd, F_SETFD, fd_flags | FD_CLOEXEC) < 0) {
    int error_code= errno;
    file_lock_handle_close (lock);
    delete lock;
    return file_lock_os_error (sc, "file-lock-acquire: unable to prevent lock inheritance", error_code);
  }
#endif

  const auto start= std::chrono::steady_clock::now ();
  const auto max_wait_ms=
      std::chrono::duration_cast<std::chrono::milliseconds> ((std::chrono::steady_clock::time_point::max) () - start)
          .count ();
  const auto deadline= timeout_ms > max_wait_ms ? (std::chrono::steady_clock::time_point::max) ()
                                                : start + std::chrono::milliseconds (timeout_ms);
  for (;;) {
#ifdef TB_CONFIG_OS_WINDOWS
    if (LockFileEx (lock->file, LOCKFILE_EXCLUSIVE_LOCK | LOCKFILE_FAIL_IMMEDIATELY, 0, 1, 0, &lock->overlapped)) {
      lock->locked= true;
      return s7_make_c_object (sc, file_lock_type_tag (sc), lock);
    }
    int error_code= static_cast<int> (GetLastError ());
    if (error_code != ERROR_LOCK_VIOLATION) {
      file_lock_handle_close (lock);
      delete lock;
      return file_lock_os_error (sc, "file-lock-acquire: unable to lock file", error_code);
    }
#else
    if (flock (lock->fd, LOCK_EX | LOCK_NB) == 0) {
      lock->locked= true;
      return s7_make_c_object (sc, file_lock_type_tag (sc), lock);
    }
    int error_code= errno;
    if (error_code == EINTR) {
      // A signal interrupted the syscall; retry immediately without
      // consuming any of the wait budget, so a spurious EINTR can never
      // turn a successful acquisition into a bogus timeout.
      if (std::chrono::steady_clock::now () >= deadline) {
        file_lock_handle_close (lock);
        delete lock;
        return s7_f (sc);
      }
      continue;
    }
    if (error_code != EACCES && error_code != EWOULDBLOCK && error_code != EAGAIN) {
      file_lock_handle_close (lock);
      delete lock;
      return file_lock_os_error (sc, "file-lock-acquire: unable to lock file", error_code);
    }
#endif
    const auto now= std::chrono::steady_clock::now ();
    if (now >= deadline) {
      file_lock_handle_close (lock);
      delete lock;
      return s7_f (sc);
    }
    const auto remaining_ms= std::chrono::duration_cast<std::chrono::milliseconds> (deadline - now).count ();
    const auto sleep_ms    = remaining_ms < 5 ? remaining_ms : 5;
    if (sleep_ms > 0) {
      std::this_thread::sleep_for (std::chrono::milliseconds (sleep_ms));
    }
  }
#endif
}

static s7_pointer
f_file_lock_release (s7_scheme* sc, s7_pointer args) {
  s7_pointer lock_arg= s7_car (args);
  if (!file_lock_handle_p (sc, lock_arg)) {
    return s7_error (
        sc, s7_make_symbol (sc, "type-error"),
        s7_list (sc, 2, s7_make_string (sc, "file-lock-release!: argument must be a lock handle"), lock_arg));
  }
  FileLockHandle* lock= file_lock_handle_value (lock_arg);
  if (lock == nullptr || !lock->locked) return s7_unspecified (sc);
#ifdef __EMSCRIPTEN__
  return file_lock_os_error (sc, "file-lock-release!: operating-system locks are unavailable on WebAssembly", ENOSYS);
#else
#ifdef TB_CONFIG_OS_WINDOWS
  if (!UnlockFileEx (lock->file, 0, 1, 0, &lock->overlapped)) {
    int error_code= static_cast<int> (GetLastError ());
    file_lock_handle_close (lock);
    return file_lock_os_error (sc, "file-lock-release!: unable to unlock file", error_code);
  }
  lock->locked= false;
  if (!CloseHandle (lock->file)) {
    int error_code= static_cast<int> (GetLastError ());
    lock->file    = INVALID_HANDLE_VALUE;
    return file_lock_os_error (sc, "file-lock-release!: unable to close lock file", error_code);
  }
  lock->file= INVALID_HANDLE_VALUE;
#else
  if (flock (lock->fd, LOCK_UN) < 0) {
    int error_code= errno;
    file_lock_handle_close (lock);
    return file_lock_os_error (sc, "file-lock-release!: unable to unlock file", error_code);
  }
  lock->locked= false;
  if (close (lock->fd) < 0) {
    int error_code= errno;
    lock->fd      = -1;
    return file_lock_os_error (sc, "file-lock-release!: unable to close lock file", error_code);
  }
  lock->fd= -1;
#endif
  return s7_unspecified (sc);
#endif
}

static s7_pointer
f_file_lock_write_metadata (s7_scheme* sc, s7_pointer args) {
  s7_pointer lock_arg= s7_car (args);
  if (!file_lock_handle_p (sc, lock_arg)) {
    return s7_error (
        sc, s7_make_symbol (sc, "type-error"),
        s7_list (sc, 2, s7_make_string (sc, "g_file_lock_write-metadata: argument must be a lock handle"), lock_arg));
  }
  s7_pointer content_arg= s7_cadr (args);
  if (!s7_is_string (content_arg)) {
    return s7_error (
        sc, s7_make_symbol (sc, "type-error"),
        s7_list (sc, 2, s7_make_string (sc, "g_file_lock_write-metadata: content must be a string"), content_arg));
  }
  FileLockHandle* lock= file_lock_handle_value (lock_arg);
  if (lock == nullptr || !lock->locked) {
    return s7_error (sc, s7_make_symbol (sc, "value-error"),
                     s7_list (sc, 1, s7_make_string (sc, "g_file_lock_write-metadata: lock is not held")));
  }
#ifdef __EMSCRIPTEN__
  return file_lock_os_error (sc, "g_file_lock_write-metadata: operating-system locks are unavailable on WebAssembly",
                             ENOSYS);
#else
  const char* content= s7_string (content_arg);
  size_t      length = std::strlen (content);
#ifdef TB_CONFIG_OS_WINDOWS
  LARGE_INTEGER position;
  position.QuadPart= 1;
  if (!SetFilePointerEx (lock->file, position, nullptr, FILE_BEGIN) || !SetEndOfFile (lock->file)) {
    return file_lock_os_error (sc, "g_file_lock_write-metadata: unable to truncate lock file",
                               static_cast<int> (GetLastError ()));
  }
  size_t written= 0;
  while (written < length) {
    DWORD chunk= static_cast<DWORD> (length - written);
    DWORD count= 0;
    if (!WriteFile (lock->file, content + written, chunk, &count, nullptr) || count == 0) {
      return file_lock_os_error (sc, "g_file_lock-write-metadata: unable to write lock file",
                                 static_cast<int> (GetLastError ()));
    }
    written+= count;
  }
#else
  if (ftruncate (lock->fd, 1) < 0) {
    return file_lock_os_error (sc, "g_file_lock-write-metadata: unable to truncate lock file", errno);
  }
  size_t written= 0;
  while (written < length) {
    ssize_t count= pwrite (lock->fd, content + written, length - written, static_cast<off_t> (written + 1));
    if (count < 0 && errno == EINTR) continue;
    if (count <= 0) {
      return file_lock_os_error (sc, "g_file_lock-write-metadata: unable to write lock file", errno);
    }
    written+= static_cast<size_t> (count);
  }
#endif
  return s7_unspecified (sc);
#endif
}

static s7_pointer
f_file_lock_read_metadata (s7_scheme* sc, s7_pointer args) {
  s7_pointer path_arg= s7_car (args);
  if (!s7_is_string (path_arg)) {
    return s7_error (sc, s7_make_symbol (sc, "type-error"),
                     s7_list (sc, 2, s7_make_string (sc, "file-lock metadata path must be a string"), path_arg));
  }
  if (std::strlen (s7_string (path_arg)) != static_cast<size_t> (s7_string_length (path_arg))) {
    return s7_error (sc, s7_make_symbol (sc, "value-error"),
                     s7_list (sc, 1, s7_make_string (sc, "file-lock: path must not contain NUL bytes")));
  }
  const char* path= s7_string (path_arg);
  char        content[4096];
  size_t      length= 0;
#ifdef __EMSCRIPTEN__
  return s7_f (sc);
#elif defined(TB_CONFIG_OS_WINDOWS)
  wchar_t wide_path[32768];
  if (MultiByteToWideChar (CP_UTF8, MB_ERR_INVALID_CHARS, path, -1, wide_path,
                           static_cast<int> (sizeof (wide_path) / sizeof (wide_path[0]))) == 0) {
    return file_lock_os_error (sc, "file-lock: invalid metadata path", static_cast<int> (GetLastError ()));
  }
  HANDLE file= CreateFileW (wide_path, GENERIC_READ, FILE_SHARE_READ | FILE_SHARE_WRITE, nullptr, OPEN_EXISTING,
                            FILE_ATTRIBUTE_NORMAL | FILE_FLAG_OPEN_REPARSE_POINT, nullptr);
  if (file == INVALID_HANDLE_VALUE) return s7_f (sc);
  BY_HANDLE_FILE_INFORMATION info;
  if (!GetFileInformationByHandle (file, &info)) {
    int error_code= static_cast<int> (GetLastError ());
    CloseHandle (file);
    return s7_f (sc);
  }
  if ((info.dwFileAttributes & (FILE_ATTRIBUTE_REPARSE_POINT | FILE_ATTRIBUTE_DIRECTORY)) != 0) {
    CloseHandle (file);
    return s7_f (sc);
  }
  LARGE_INTEGER position;
  position.QuadPart= 1;
  if (!SetFilePointerEx (file, position, nullptr, FILE_BEGIN)) {
    int error_code= static_cast<int> (GetLastError ());
    CloseHandle (file);
    return file_lock_os_error (sc, "file-lock: unable to seek metadata", error_code);
  }
  DWORD count= 0;
  if (!ReadFile (file, content, static_cast<DWORD> (sizeof (content) - 1), &count, nullptr)) {
    int error_code= static_cast<int> (GetLastError ());
    CloseHandle (file);
    return file_lock_os_error (sc, "file-lock: unable to read metadata", error_code);
  }
  length= count;
  CloseHandle (file);
#else
  int open_flags= O_RDONLY;
#ifdef O_CLOEXEC
  open_flags|= O_CLOEXEC;
#endif
#ifdef O_NOFOLLOW
  open_flags|= O_NOFOLLOW;
#endif
#ifdef O_NONBLOCK
  open_flags|= O_NONBLOCK;
#endif
  int fd= open (path, open_flags);
  if (fd < 0) return s7_f (sc);
#ifndef O_CLOEXEC
  int fd_flags= fcntl (fd, F_GETFD);
  if (fd_flags < 0 || fcntl (fd, F_SETFD, fd_flags | FD_CLOEXEC) < 0) {
    int error_code= errno;
    close (fd);
    return file_lock_os_error (sc, "file-lock: unable to prevent metadata inheritance", error_code);
  }
#endif
  struct stat st;
  if (fstat (fd, &st) != 0) {
    int error_code= errno;
    close (fd);
    return file_lock_os_error (sc, "file-lock: unable to inspect metadata file", error_code);
  }
  if (!S_ISREG (st.st_mode)) {
    close (fd);
    return s7_f (sc);
  }
  while (length < sizeof (content) - 1) {
    ssize_t count= pread (fd, content + length, sizeof (content) - 1 - length, static_cast<off_t> (length + 1));
    if (count < 0 && errno == EINTR) continue;
    if (count < 0) {
      int error_code= errno;
      close (fd);
      return file_lock_os_error (sc, "file-lock: unable to read metadata", error_code);
    }
    if (count == 0) break;
    length+= static_cast<size_t> (count);
  }
  close (fd);
#endif
  if (length == 0) return s7_f (sc);
  content[length]= '\0';
  return s7_make_string (sc, content);
}

static s7_pointer
f_file_lock_hostname (s7_scheme* sc, s7_pointer args) {
#ifdef TB_CONFIG_OS_WINDOWS
  wchar_t wide_name[256];
  DWORD   wide_size= static_cast<DWORD> (sizeof (wide_name) / sizeof (wide_name[0]));
  if (!GetComputerNameW (wide_name, &wide_size)) {
    return file_lock_os_error (sc, "file-lock-acquire: unable to read hostname", static_cast<int> (GetLastError ()));
  }
  char name[512];
  int  size= WideCharToMultiByte (CP_UTF8, 0, wide_name, static_cast<int> (wide_size), name,
                                  static_cast<int> (sizeof (name) - 1), nullptr, nullptr);
  if (size <= 0) {
    return file_lock_os_error (sc, "file-lock-acquire: unable to encode hostname", static_cast<int> (GetLastError ()));
  }
  name[size]= '\0';
  return s7_make_string (sc, name);
#elif defined(__EMSCRIPTEN__)
  return s7_make_string (sc, "unknown");
#else
  char name[256];
  if (gethostname (name, sizeof (name) - 1) != 0) {
    return file_lock_os_error (sc, "file-lock-acquire: unable to read hostname", errno);
  }
  name[sizeof (name) - 1]= '\0';
  return s7_make_string (sc, name);
#endif
}

void
glue_liii_file_lock (s7_scheme* sc) {
  s7_int tag= s7_make_c_type (sc, "file-lock");
  s7_c_type_set_free (sc, tag, file_lock_handle_free);
  {
    std::lock_guard<std::mutex> lock (g_file_lock_type_mtx);
    g_file_lock_type_tags[sc]= tag;
  }
  glue_define (sc, "g_file_lock?", "(g_file_lock? obj) => boolean", f_file_lock_p, 1, 0);
  glue_define (sc, "g_file_lock_acquire", "(g_file_lock_acquire path [timeout-ms]) => lock-handle or #f",
               f_file_lock_acquire, 1, 1);
  glue_define (sc, "g_file_lock_release!", "(g_file_lock_release! lock-handle) => unspecified", f_file_lock_release, 1,
               0);
  glue_define (sc, "g_file_lock_write-metadata", "(g_file_lock_write-metadata lock-handle content) => unspecified",
               f_file_lock_write_metadata, 2, 0);
  glue_define (sc, "g_file_lock_read_metadata", "(g_file_lock_read_metadata path) => string or #f",
               f_file_lock_read_metadata, 1, 0);
  glue_define (sc, "g_file_lock_hostname", "(g_file_lock_hostname) => string", f_file_lock_hostname, 0, 0);
}

} // namespace goldfish
