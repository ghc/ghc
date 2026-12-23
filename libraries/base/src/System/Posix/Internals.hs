{-# LANGUAGE CPP #-}
{-# LANGUAGE Safe #-}
{-# OPTIONS_HADDOCK not-home #-}

-- |
-- Module      :  System.Posix.Internals
-- Copyright   :  (c) The University of Glasgow, 1992-2002
-- License     :  see libraries/base/LICENSE
--
-- Maintainer  :  ghc-devs@haskell.org
-- Stability   :  internal
-- Portability :  non-portable (requires POSIX)
--
-- POSIX support layer for the standard libraries.
--
-- /The API of this module is unstable and not meant to be consumed by the general public./
-- If you absolutely must depend on it, make sure to use a tight upper
-- bound, e.g., @base < 4.X@ rather than @base < 5@, because the interface can
-- change rapidly without much warning.
--
-- This module is built on *every* platform, including Win32.
--
-- Non-POSIX compliant in order to support the following features:
--  * S_ISSOCK (no sockets in POSIX)
--

#include "HsBaseConfig.h"

module System.Posix.Internals
  ( -- TODO: deprecate
    CFLock, CGroup, CLconv, CPasswd, CSigaction, CSigset, CStat, CTermios
  , CTm, CTms, CUtimbuf, CUtsname
  , FD
  , puts
  , fdFileSize
  , fileType
  , fdStat
  , fdType
  , statGetType
  , statGetType_maybe
  , ioe_unknownfiletype
  , fdGetMode
  , withFilePath
  , newFilePath
  , peekFilePath
#if !defined(mingw32_HOST_OS)
  , peekFilePathLen
#endif
  , checkForInteriorNuls
  , throwInternalNulError
  , setEcho
  , getEcho
  , setCooked
#if defined(HTYPE_TCFLAG_T)
  , tcSetAttr
  , get_saved_termios
  , set_saved_termios
#elif defined(mingw32_HOST_OS)
  , ioe_unk_error
  , set_console_buffering
  , set_console_echo
  , get_console_echo
  , is_console
#endif
  , setNonBlockingFD
#if !defined(mingw32_HOST_OS)
  , setCloseOnExec
#endif
  , CFilePath
  , c_interruptible_open
  , c_safe_open
  , hostIsThreaded
  , c_open
  , c_interruptible_open_
  , rtsIsThreaded_
  , c_safe_open_
  , c_fstat
  , lstat
  , c_access
  , c_chmod
  , c_close
  , c_creat
  , c_dup
  , c_dup2
  , c_isatty
  , c_lseek
  , c_read
  , c_safe_read
  , c_umask
  , c_write
  , c_safe_write
  , c_pipe
  , c_unlink
  , c_utime
  , c_getpid
  , c_stat
  , c_ftruncate
#if defined(javascript_HOST_ARCH)
  , c_openat
#endif
#if !defined(mingw32_HOST_OS)
  , c_fcntl_read
  , c_fcntl_write
  , c_fcntl_lock
  , c_link
  , c_mkfifo
  , c_tcgetattr
  , c_tcsetattr
  , c_waitpid
#endif
#if !defined(mingw32_HOST_OS) && !defined(javascript_HOST_ARCH)
  , c_fork
#endif
#if defined(javascript_HOST_ARCH) \
 || (!defined(mingw32_HOST_OS) && HAVE_SIGNAL_H)
  , c_sigemptyset
  , c_sigaddset
  , c_sigprocmask
#endif
  , o_RDONLY, o_WRONLY, o_RDWR, o_APPEND, o_CREAT, o_EXCL, o_TRUNC
  , o_NOCTTY, o_NONBLOCK, o_BINARY
  , c_s_isreg, c_s_ischr, c_s_isblk, c_s_isdir, c_s_isfifo
  , s_isreg, s_ischr, s_isblk, s_isdir, s_isfifo
  , sizeof_stat
  , st_mtime, st_size, st_mode, st_dev, st_ino
  , const_echo
  , const_tcsanow
  , const_icanon
  , const_vmin
  , const_vtime
  , const_sigttou
  , const_sig_block
  , const_sig_setmask
  , const_f_getfl
  , const_f_setfl
  , const_f_setfd
  , const_fd_cloexec
#if defined(javascript_HOST_ARCH) || defined(HTYPE_TCFLAG_T)
  , sizeof_termios
  , sizeof_sigset_t
  , c_lflag
  , poke_c_lflag
  , ptr_c_cc
#endif
  , s_issock
#if !defined(mingw32_HOST_OS)
  , c_s_issock
#endif
  , dEFAULT_BUFFER_SIZE
  , sEEK_CUR, sEEK_SET, sEEK_END
  ) where

import GHC.Internal.System.Posix.Internals
