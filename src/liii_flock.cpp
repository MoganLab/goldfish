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
#include <new>
#include <tbox/tbox.h>
#include <thread>

#ifdef TB_CONFIG_OS_WINDOWS
#include <windows.h>
#elif !defined(__EMSCRIPTEN__)
#include <fcntl.h>
#include <sys/file.h>
#include <unistd.h>
#endif

namespace goldfish {

inline void
glue_define (s7_scheme* sc, const char* name, const char* desc, s7_function f, s7_int required, s7_int optional) {
  s7_pointer cur_env= s7_curlet (sc);
  s7_pointer func   = s7_make_typed_function (sc, name, f, required, optional, false, desc, NULL);
  s7_define (sc, cur_env, s7_make_symbol (sc, name), func);
}

struct FlockHandle {
#ifdef TB_CONFIG_OS_WINDOWS
  HANDLE     file      = INVALID_HANDLE_VALUE;
  OVERLAPPED overlapped= {};
#else
  int fd= -1;
#endif
  bool locked= false;
};

static s7_int flock_type_tag= -1;

static s7_pointer
flock_os_error (s7_scheme* sc, const char* message, int error_code) {
  char text[512];
#ifdef TB_CONFIG_OS_WINDOWS
  std::snprintf (text, sizeof (text), "%s (Windows error %d)", message, error_code);
#else
  std::snprintf (text, sizeof (text), "%s: %s", message, std::strerror (error_code));
#endif
  return s7_error (sc, s7_make_symbol (sc, "os-error"), s7_list (sc, 1, s7_make_string (sc, text)));
}

static bool
flock_handle_p (s7_pointer obj) {
  return s7_is_c_object (obj) && s7_c_object_type (obj) == flock_type_tag;
}

static FlockHandle*
flock_handle_value (s7_pointer obj) {
  return static_cast<FlockHandle*> (s7_c_object_value (obj));
}

static void
flock_handle_close (FlockHandle* lock) {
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
flock_handle_free (void* value) {
  auto* lock= static_cast<FlockHandle*> (value);
  if (lock != nullptr) {
    flock_handle_close (lock);
    delete lock;
  }
}

static s7_pointer
f_flock_p (s7_scheme* sc, s7_pointer args) {
  return s7_make_boolean (sc, flock_handle_p (s7_car (args)));
}

static s7_pointer
f_flock_file (s7_scheme* sc, s7_pointer args) {
  s7_pointer path_arg= s7_car (args);
  if (!s7_is_string (path_arg)) {
    return s7_error (sc, s7_make_symbol (sc, "type-error"),
                     s7_list (sc, 2, s7_make_string (sc, "flock-file: path must be a string"), path_arg));
  }
  s7_int timeout_ms= 0;
  if (s7_is_pair (s7_cdr (args))) {
    s7_pointer timeout_arg= s7_cadr (args);
    if (!s7_is_integer (timeout_arg)) {
      return s7_error (sc, s7_make_symbol (sc, "type-error"),
                       s7_list (sc, 2, s7_make_string (sc, "flock-file: timeout-ms must be an integer"), timeout_arg));
    }
    timeout_ms= s7_integer (timeout_arg);
    if (timeout_ms < 0) {
      return s7_error (
          sc, s7_make_symbol (sc, "value-error"),
          s7_list (sc, 2, s7_make_string (sc, "flock-file: timeout-ms must be non-negative"), timeout_arg));
    }
  }

#ifdef __EMSCRIPTEN__
  return flock_os_error (sc, "flock-file: operating-system locks are unavailable on WebAssembly", ENOSYS);
#else
  auto* lock= new (std::nothrow) FlockHandle;
  if (lock == nullptr) {
    return flock_os_error (sc, "flock-file: unable to allocate lock handle", ENOMEM);
  }
  const char* path= s7_string (path_arg);
#ifdef TB_CONFIG_OS_WINDOWS
  wchar_t wide_path[32768];
  if (MultiByteToWideChar (CP_UTF8, MB_ERR_INVALID_CHARS, path, -1, wide_path,
                           static_cast<int> (sizeof (wide_path) / sizeof (wide_path[0]))) == 0) {
    int error_code= static_cast<int> (GetLastError ());
    delete lock;
    return flock_os_error (sc, "flock-file: invalid UTF-8 path", error_code);
  }
  lock->file= CreateFileW (wide_path, GENERIC_READ | GENERIC_WRITE, FILE_SHARE_READ | FILE_SHARE_WRITE, nullptr,
                           OPEN_ALWAYS, FILE_ATTRIBUTE_NORMAL, nullptr);
  if (lock->file == INVALID_HANDLE_VALUE) {
    int error_code= static_cast<int> (GetLastError ());
    delete lock;
    return flock_os_error (sc, "flock-file: unable to open lock file", error_code);
  }
  // Keep the diagnostic bytes readable while locking a separate byte range.
  lock->overlapped.Offset= 4096;
#else
  int open_flags= O_RDWR | O_CREAT;
#ifdef O_CLOEXEC
  open_flags|= O_CLOEXEC;
#endif
  lock->fd= open (path, open_flags, 0666);
  if (lock->fd < 0) {
    int error_code= errno;
    delete lock;
    return flock_os_error (sc, "flock-file: unable to open lock file", error_code);
  }
  int fd_flags= fcntl (lock->fd, F_GETFD);
  if (fd_flags < 0 || fcntl (lock->fd, F_SETFD, fd_flags | FD_CLOEXEC) < 0) {
    int error_code= errno;
    flock_handle_close (lock);
    delete lock;
    return flock_os_error (sc, "flock-file: unable to prevent lock inheritance", error_code);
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
      return s7_make_c_object (sc, flock_type_tag, lock);
    }
    int error_code= static_cast<int> (GetLastError ());
    if (error_code != ERROR_LOCK_VIOLATION) {
      flock_handle_close (lock);
      delete lock;
      return flock_os_error (sc, "flock-file: unable to lock file", error_code);
    }
#else
    if (flock (lock->fd, LOCK_EX | LOCK_NB) == 0) {
      lock->locked= true;
      return s7_make_c_object (sc, flock_type_tag, lock);
    }
    int error_code= errno;
    if (error_code == EINTR) continue;
    if (error_code != EWOULDBLOCK && error_code != EAGAIN) {
      flock_handle_close (lock);
      delete lock;
      return flock_os_error (sc, "flock-file: unable to lock file", error_code);
    }
#endif
    if (std::chrono::steady_clock::now () >= deadline) {
      flock_handle_close (lock);
      delete lock;
      return s7_f (sc);
    }
    std::this_thread::sleep_for (std::chrono::milliseconds (5));
  }
#endif
}

static s7_pointer
f_flock_release (s7_scheme* sc, s7_pointer args) {
  s7_pointer lock_arg= s7_car (args);
  if (!flock_handle_p (lock_arg)) {
    return s7_error (sc, s7_make_symbol (sc, "type-error"),
                     s7_list (sc, 2, s7_make_string (sc, "flock-release!: argument must be a lock handle"), lock_arg));
  }
  FlockHandle* lock= flock_handle_value (lock_arg);
  if (lock == nullptr || !lock->locked) return s7_unspecified (sc);
#ifdef __EMSCRIPTEN__
  return flock_os_error (sc, "flock-release!: operating-system locks are unavailable on WebAssembly", ENOSYS);
#else
#ifdef TB_CONFIG_OS_WINDOWS
  if (!UnlockFileEx (lock->file, 0, 1, 0, &lock->overlapped)) {
    int error_code= static_cast<int> (GetLastError ());
    flock_handle_close (lock);
    return flock_os_error (sc, "flock-release!: unable to unlock file", error_code);
  }
  lock->locked= false;
  if (!CloseHandle (lock->file)) {
    int error_code= static_cast<int> (GetLastError ());
    lock->file    = INVALID_HANDLE_VALUE;
    return flock_os_error (sc, "flock-release!: unable to close lock file", error_code);
  }
  lock->file= INVALID_HANDLE_VALUE;
#else
  if (flock (lock->fd, LOCK_UN) < 0) {
    int error_code= errno;
    flock_handle_close (lock);
    return flock_os_error (sc, "flock-release!: unable to unlock file", error_code);
  }
  lock->locked= false;
  if (close (lock->fd) < 0) {
    int error_code= errno;
    lock->fd      = -1;
    return flock_os_error (sc, "flock-release!: unable to close lock file", error_code);
  }
  lock->fd= -1;
#endif
  return s7_unspecified (sc);
#endif
}

static s7_pointer
f_flock_write_metadata (s7_scheme* sc, s7_pointer args) {
  s7_pointer lock_arg= s7_car (args);
  if (!flock_handle_p (lock_arg)) {
    return s7_error (
        sc, s7_make_symbol (sc, "type-error"),
        s7_list (sc, 2, s7_make_string (sc, "g_flock-write-metadata: argument must be a lock handle"), lock_arg));
  }
  s7_pointer content_arg= s7_cadr (args);
  if (!s7_is_string (content_arg)) {
    return s7_error (
        sc, s7_make_symbol (sc, "type-error"),
        s7_list (sc, 2, s7_make_string (sc, "g_flock-write-metadata: content must be a string"), content_arg));
  }
  FlockHandle* lock= flock_handle_value (lock_arg);
  if (lock == nullptr || !lock->locked) {
    return s7_error (sc, s7_make_symbol (sc, "value-error"),
                     s7_list (sc, 1, s7_make_string (sc, "g_flock-write-metadata: lock is not held")));
  }
#ifdef __EMSCRIPTEN__
  return flock_os_error (sc, "g_flock-write-metadata: operating-system locks are unavailable on WebAssembly", ENOSYS);
#else
  const char* content= s7_string (content_arg);
  size_t      length = std::strlen (content);
#ifdef TB_CONFIG_OS_WINDOWS
  LARGE_INTEGER position;
  position.QuadPart= 0;
  if (!SetFilePointerEx (lock->file, position, nullptr, FILE_BEGIN) || !SetEndOfFile (lock->file)) {
    return flock_os_error (sc, "g_flock-write-metadata: unable to truncate lock file",
                           static_cast<int> (GetLastError ()));
  }
  size_t written= 0;
  while (written < length) {
    DWORD chunk= static_cast<DWORD> (length - written);
    DWORD count= 0;
    if (!WriteFile (lock->file, content + written, chunk, &count, nullptr) || count == 0) {
      return flock_os_error (sc, "g_flock-write-metadata: unable to write lock file",
                             static_cast<int> (GetLastError ()));
    }
    written+= count;
  }
#else
  if (ftruncate (lock->fd, 0) < 0) {
    return flock_os_error (sc, "g_flock-write-metadata: unable to truncate lock file", errno);
  }
  size_t written= 0;
  while (written < length) {
    ssize_t count= pwrite (lock->fd, content + written, length - written, static_cast<off_t> (written));
    if (count < 0 && errno == EINTR) continue;
    if (count <= 0) {
      return flock_os_error (sc, "g_flock-write-metadata: unable to write lock file", errno);
    }
    written+= static_cast<size_t> (count);
  }
#endif
  return s7_unspecified (sc);
#endif
}

static s7_pointer
f_flock_hostname (s7_scheme* sc, s7_pointer args) {
#ifdef TB_CONFIG_OS_WINDOWS
  wchar_t wide_name[256];
  DWORD   wide_size= static_cast<DWORD> (sizeof (wide_name) / sizeof (wide_name[0]));
  if (!GetComputerNameW (wide_name, &wide_size)) {
    return flock_os_error (sc, "flock-file: unable to read hostname", static_cast<int> (GetLastError ()));
  }
  char name[512];
  int  size= WideCharToMultiByte (CP_UTF8, 0, wide_name, static_cast<int> (wide_size), name,
                                  static_cast<int> (sizeof (name) - 1), nullptr, nullptr);
  if (size <= 0) {
    return flock_os_error (sc, "flock-file: unable to encode hostname", static_cast<int> (GetLastError ()));
  }
  name[size]= '\0';
  return s7_make_string (sc, name);
#elif defined(__EMSCRIPTEN__)
  return s7_make_string (sc, "unknown");
#else
  char name[256];
  if (gethostname (name, sizeof (name) - 1) != 0) {
    return flock_os_error (sc, "flock-file: unable to read hostname", errno);
  }
  name[sizeof (name) - 1]= '\0';
  return s7_make_string (sc, name);
#endif
}

void
glue_liii_flock (s7_scheme* sc) {
  if (flock_type_tag < 0) {
    flock_type_tag= s7_make_c_type (sc, "file-lock");
    s7_c_type_set_free (sc, flock_type_tag, flock_handle_free);
  }
  glue_define (sc, "g_flock?", "(g_flock? obj) => boolean", f_flock_p, 1, 0);
  glue_define (sc, "g_flock-file", "(g_flock-file path [timeout-ms]) => lock-handle or #f", f_flock_file, 1, 1);
  glue_define (sc, "g_flock-release!", "(g_flock-release! lock-handle) => unspecified", f_flock_release, 1, 0);
  glue_define (sc, "g_flock-write-metadata", "(g_flock-write-metadata lock-handle content) => unspecified",
               f_flock_write_metadata, 2, 0);
  glue_define (sc, "g_flock-hostname", "(g_flock-hostname) => string", f_flock_hostname, 0, 0);
}

} // namespace goldfish
