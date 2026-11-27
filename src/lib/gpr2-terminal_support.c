/* Copyright (C) 2026, AdaCore
 * SPDX-License-Identifier: Apache-2.0 WITH LLVM-Exception
 */

#ifdef _WIN32
#include <windows.h>
#ifndef ENABLE_VIRTUAL_TERMINAL_PROCESSING
#define ENABLE_VIRTUAL_TERMINAL_PROCESSING 0x0004
#endif
#else
#include <sys/ioctl.h>
#include <unistd.h>
#endif

/* Check stdout once when choosing the reporter. Do not change console mode. */
int
gpr2_terminal_supported (void)
{
#ifdef _WIN32
  DWORD mode;

  return GetConsoleMode (GetStdHandle (STD_OUTPUT_HANDLE), &mode)
    && (mode & ENABLE_VIRTUAL_TERMINAL_PROCESSING);
#else
  return isatty (STDOUT_FILENO);
#endif
}

/* Query dimensions separately so window resizes do not repeat tty checks. */
int
gpr2_terminal_size (int *width, int *height)
{
#ifdef _WIN32
  CONSOLE_SCREEN_BUFFER_INFO info;

  if (!GetConsoleScreenBufferInfo (GetStdHandle (STD_OUTPUT_HANDLE), &info))
    return 0;

  *width = info.srWindow.Right - info.srWindow.Left + 1;
  *height = info.srWindow.Bottom - info.srWindow.Top + 1;
  return 1;
#elif defined (TIOCGWINSZ)
  struct winsize size;

  if (ioctl (STDOUT_FILENO, TIOCGWINSZ, &size) != 0)
    return 0;

  *width = size.ws_col;
  *height = size.ws_row;
  return 1;
#else
  *width = 0;
  *height = 0;
  return 0;
#endif
}
