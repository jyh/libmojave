/*
 * Get terminal size
 *
 * ----------------------------------------------------------------
 *
 * Copyright (C) 2000-2006 Mojave Group, Caltech
 *
 * This library is free software; you can redistribute it and/or
 * modify it under the terms of the GNU Lesser General Public
 * License as published by the Free Software Foundation,
 * version 2.1 of the License.
 *
 * This library is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
 * Lesser General Public License for more details.
 *
 * You should have received a copy of the GNU Lesser General Public
 * License along with this library; if not, write to the Free Software
 * Foundation, Inc., 51 Franklin Street, Fifth Floor, Boston, MA  02110-1301  USA
 *
 * Additional permission is given to link this library with the
 * OpenSSL project's "OpenSSL" library, and with the OCaml runtime,
 * and you may distribute the linked executables.  See the file
 * LICENSE.libmojave for more details.
 *
 * Authors: Jason Hickey <jyh@cs.caltech.edu>
 *          Aleksey Nogin <nogin@cs.cornell.edu>
 */
#include <stdio.h>
#if defined(__CYGWIN__) || defined(__svr4__)
#   include <sys/termios.h>
#endif
#ifdef WIN32
#   include <Windows.h>
#   pragma warning (disable: 4127 4189 4702)
#else
#   include <unistd.h>
#   include <sys/ioctl.h>
#endif

#include <caml/mlvalues.h>
#include <caml/alloc.h>
#include <caml/memory.h>
#include <caml/fail.h>

value caml_term_size(value arg)
{
    CAMLparam1(arg);
    CAMLlocal1(buf);

    /*
     * Return a pair of numbers.  The fields are set at once: the
     * failure paths below allocate (caml_failwith), and the collector
     * must not find uninitialised fields in a block it can reach.
     */
    buf = caml_alloc_small(2, 0);
    Field(buf, 0) = Val_int(0);
    Field(buf, 1) = Val_int(0);

    /* Get the terminal size, return None on failure */
#ifdef WIN32
    {
        HANDLE fd = *(HANDLE *)Data_custom_val(arg);
        CONSOLE_SCREEN_BUFFER_INFO ConsoleInfo;
        if (! GetConsoleScreenBufferInfo(fd, &ConsoleInfo))
            caml_failwith("lm_termsize.c: caml_term_size: GetConsoleScreenBufferInfo failed");

        Field(buf, 0) = Val_int(ConsoleInfo.dwSize.Y);
        Field(buf, 1) = Val_int(ConsoleInfo.dwSize.X);
    }
#else /* WIN32 */
#ifdef TIOCGWINSZ
    {
        int fd = Int_val(arg);
        struct winsize ws;

        if(ioctl(fd, TIOCGWINSZ, &ws) < 0)
            caml_failwith("lm_termsize.c: caml_term_size: not a terminal");
    
        /* Return the pair of numbers */
        Field(buf, 0) = Val_int(ws.ws_row);
        Field(buf, 1) = Val_int(ws.ws_col);
    }
#else /* TIOCGWINSZ */
   /* Assume that the terminal is 80 by 25 */
   Field(buf, 0) = Val_int( 25 );
   Field(buf, 1) = Val_int( 80 );
#endif /* TIOCGWINSZ */
#endif /* WIN32 */

    CAMLreturn(buf);
}
