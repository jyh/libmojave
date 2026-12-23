/*
 * A pseudo-terminal for test_term_pty, opened by the test itself, so that it
 * needs no script(1) (minimal Alpine and Fedora images ship without it).
 *
 * lm_test_pty_open () returns the master's descriptor and the slave's name
 * (posix_openpt, grantpt, unlockpt, ptsname); the master is opened with
 * O_NOCTTY, so it never becomes the test's controlling terminal.
 * lm_test_pty_set_size fd rows cols sets a terminal's size (TIOCSWINSZ),
 * which is what stty does.
 * lm_test_pty_refused () opens a master and closes it. It returns the
 * system's message when the environment refuses with EPERM or EACCES, and ""
 * in every other case, a failure of another kind included: the test then
 * runs, and lm_test_pty_open reports that failure.
 *
 * Not built on Windows (the test is not run there); the stubs fail there.
 */
#if defined(__linux__) && !defined(_GNU_SOURCE)
#define _GNU_SOURCE /* posix_openpt, grantpt, unlockpt, ptsname in glibc */
#endif

#include <caml/mlvalues.h>
#include <caml/alloc.h>
#include <caml/memory.h>
#include <caml/fail.h>

#ifndef _WIN32
#include <errno.h>
#include <fcntl.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>
#include <sys/ioctl.h>
#include <termios.h>

static void pty_fail(const char *what)
{
    char buf[256];
    snprintf(buf, sizeof(buf), "test_term_pty_stubs: %s: %s", what, strerror(errno));
    caml_failwith(buf);
}

value lm_test_pty_refused(value unit)
{
    CAMLparam1(unit);
    const char *msg = "";
    int fd = posix_openpt(O_RDWR | O_NOCTTY);

    if(fd >= 0)
        close(fd);
    else if(errno == EPERM || errno == EACCES)
        msg = strerror(errno);
    CAMLreturn(caml_copy_string(msg));
}

value lm_test_pty_open(value unit)
{
    CAMLparam1(unit);
    CAMLlocal2(name, result);
    int fd;
    const char *slave;

    fd = posix_openpt(O_RDWR | O_NOCTTY);
    if(fd < 0)
        pty_fail("posix_openpt");
    if(grantpt(fd) < 0) {
        int e = errno;
        close(fd);
        errno = e;
        pty_fail("grantpt");
    }
    if(unlockpt(fd) < 0) {
        int e = errno;
        close(fd);
        errno = e;
        pty_fail("unlockpt");
    }
    slave = ptsname(fd);
    if(slave == NULL) {
        int e = errno;
        close(fd);
        errno = e;
        pty_fail("ptsname");
    }
    name = caml_copy_string(slave);
    result = caml_alloc_tuple(2);
    Store_field(result, 0, Val_int(fd));
    Store_field(result, 1, name);
    CAMLreturn(result);
}

value lm_test_pty_set_size(value fd, value rows, value cols)
{
    CAMLparam3(fd, rows, cols);
    struct winsize ws;

    memset(&ws, 0, sizeof(ws));
    ws.ws_row = (unsigned short) Int_val(rows);
    ws.ws_col = (unsigned short) Int_val(cols);
    if(ioctl(Int_val(fd), TIOCSWINSZ, &ws) < 0)
        pty_fail("ioctl TIOCSWINSZ");
    CAMLreturn(Val_unit);
}

#else /* _WIN32 */

value lm_test_pty_refused(value unit)
{
    caml_failwith("test_term_pty_stubs: no pseudo-terminal on Windows");
    return Val_unit;
}

value lm_test_pty_open(value unit)
{
    caml_failwith("test_term_pty_stubs: no pseudo-terminal on Windows");
    return Val_unit;
}

value lm_test_pty_set_size(value fd, value rows, value cols)
{
    caml_failwith("test_term_pty_stubs: no pseudo-terminal on Windows");
    return Val_unit;
}

#endif /* _WIN32 */
