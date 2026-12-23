(*
 * Simple buffered IO.
 *
 * We have to deal with select on Win32 in some sensible way.
 * The problem is that select does not work with files or
 * pipes.  Here is what we do:
 *
 *    1. If a channel is a file, IO is always possible
 *    2. If polling for read, and the buffer is nonempty, return true
 *    3. If polling for write, and the buffer is empty, return true
 *
 *    Main polling loop:
 *       4. If polling for read on a pipe:
 *          Use PeekNamedPipe
 *       5. If polling for write on a pipe:
 *          Create a thread to perform the write
 *       6. For sockets, use select with a small timeout so
 *          so we can check the pipes periodically.
 *
 * ----------------------------------------------------------------
 *
 * @begin[license]
 * Copyright (C) 2003-2007 Mojave Group, California Institute of Technology
 * and HRL Laboratories, LLC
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
 * Author: Jason Hickey @email{jyh@cs.caltech.edu}
 * Modified By: Aleksey Nogin @email{anogin@hrl.com}
 * @end[license]
 *)
open Lm_symbol
open Lm_location

open Lm_thread_pool

(*
 * The channel may be a file, pipe, or socket.
 * !!!The ordering of these fields is important!!!
 * If you update this, fix the function omake_shell_pipe_kind()
 * in omake_shell_csys.c
 *)
type kind =
   FileChannel
 | PipeChannel
 | SocketChannel

type mode =
   InChannel
 | OutChannel
 | InOutChannel

(*
 * Canonical names.
 *)
let string_sym = Lm_symbol.add ".string"
let fun_sym    = Lm_symbol.add ".fun"

(*
 * The channel has an input and output buffer.
 * In addition, on Win32, we may have threads
 * to perform asynchronous writes on pipes.
 *)
type channel =
   { mutable channel_id   : int;
     channel_fd           : Unix.file_descr option;
     channel_kind         : kind;
     channel_mode         : mode;
     mutable channel_file : symbol;

     (* If not channel_binary, then perform win32 line-ending transformation *)
     mutable channel_binary : bool;

     (*
      * We keep track of line number information.
      * The start_* fields give the line and character
      * number at the beginning of the buffer.
      *
      * The middle_* fields give the information at some
      * arbitrary point between 0 and in_max.
      *)
     mutable start_line    : int;
     mutable start_char    : int;

     mutable middle_index  : int;
     mutable middle_line   : int;
     mutable middle_char   : int;

     (*
      * in_index is the index of the next character in the input.
      * in_max is the total amount of data in the input buffer.
      *)
     mutable in_index     : int;
     mutable in_max       : int;
     mutable in_buffer    : bytes;

     (*
      * In text mode, in_cr is true if the last read ended in '\r'. It is not
      * in the buffer: the next read tells whether it is a line ending.
      *)
     mutable in_cr        : bool;

     (*
      * For lexing from the buffer.
      * lex_index is the current input position when lexing.
      * Invariant: in_index <= lex_index <= in_max
      *)
     mutable lex_index    : int;

     (*
      * out_max is the total amount of data in the output buffer.
      * If out_expand is true, the outbuffer is expanded instead
      * instead of flushing.
      *)
     out_expand           : bool;
     mutable out_max      : int;
     mutable out_buffer   : bytes;

     (*
      * In text mode, the output is double-buffered because
      * of line ending translation.
      * INVARIANT: While a write is pending (write_max is not 0), the write_buffer
      * is the out_buffer if the write was set up in binary mode, and another
      * buffer, twice as large, if it was set up in text mode.
      *
      * write_pid is the pid of the output thread, or 0 if there is no output thread.
      * write_index is the amount of data that has been written to the file.
      * write_max is the total amount of data in the write_buffer.
      * write_out is the amount of data in the out_buffer that the write_buffer
      * was made from; what is added to the out_buffer later is not in it.
      * write_failed is true if the last output thread could not write.
      *)
     mutable write_pid    : int;
     mutable write_index  : int;
     mutable write_max    : int;
     mutable write_out    : int;
     mutable write_failed : bool;
     mutable write_buffer : bytes;

     (*
      * These are the actual read and write functions.
      *)
     mutable read_fun     : bytes -> int -> int -> int;
     mutable write_fun    : bytes -> int -> int -> int
   }

type t = channel

(*
 * This is the normal buffer size.
 *)
let buf_size     = 4096

(*
 * This is the maximum size we allow
 * the input buffer to grow when lexing.
 *)
let lex_buf_size = 1 lsl 18

(*
 * We may be told that this is a pipe, but really figure out what kind it is.
 *)
external pipe_kind : Unix.file_descr -> kind = "omake_shell_pipe_kind"

(*
 * Default readers and writers.
 *
 * XXX: We treat the "broken pipe" errors as EOFs.
 *)
let default_reader fd buf off len =
   match fd with
      Some fd ->
         blocking_section (fun () ->
               try Unix.read fd buf off len with
                  Unix.Unix_error (Unix.EUNKNOWNERR 0, _, _)
                | Unix.Unix_error (Unix.EPIPE, _, _) ->
                     0) ()
    | None ->
         raise (Unix.Unix_error (Unix.EINVAL, "default_reader", ""))

(*
 * Convert a fd to an integer (for debugging).
 *)
(* external int_of_fd : Unix.file_descr -> int = "int_of_fd" *)

(*
 * Write until everything is written or the system refuses, and return how
 * much was written. An error is raised only if that is nothing: Unix.write
 * raises it after a part is written too, and that part would be sent again.
 * The next call meets the error.
 *)
let write_some fd buf off len =
   let rec write count =
      if count = len then
         count
      else
         match Unix.single_write fd buf (off + count) (len - count) with
            0 ->
               count
          | n ->
               write (count + n)
          | exception Unix.Unix_error (error, _, arg) ->
               if count = 0 then
                  raise (Unix.Unix_error (error, "write", arg));
               count
   in
      write 0

let default_writer fd buf off len =
   match fd with
      Some fd ->
         blocking_section (write_some fd buf off) len
    | None ->
         raise (Unix.Unix_error (Unix.EINVAL, "default_writer", ""))

(*
 * Readers and writers for string channels.
 *)
let null_reader _ _ _ =
   0

(* An input-only string channel: refuse a write as a read-only descriptor
 * would (returning 0 made flush_aux loop forever). *)
let null_writer _ _ _ =
   raise (Unix.Unix_error (Unix.EBADF, "Lm_channel.write", "string input channel"))

(*
 * Empty buffer.
 *)
let create file kind mode binary fd =
   let kind =
      match fd with
         Some fd ->
            if kind = PipeChannel then
               pipe_kind fd
            else
               kind
       | None ->
            kind
   in
   let binary = Sys.os_type <> "Win32" || binary in
   let out_buffer = Bytes.create buf_size in
   let write_buffer =
      if binary then
         out_buffer
      else
         Bytes.create (buf_size * 2)
   in
      { channel_id     = 0;
        channel_fd     = fd;
        channel_kind   = kind;
        channel_mode   = mode;
        channel_file   = Lm_symbol.add file;
        channel_binary = Sys.os_type <> "Win32" || binary;

        start_line     = 1;
        start_char     = 0;
        middle_index   = 0;
        middle_line    = 1;
        middle_char    = 0;

        in_index       = 0;
        in_max         = 0;
        in_buffer      = Bytes.create (succ buf_size);
        in_cr          = false;
        lex_index      = 0;

        out_max        = 0;
        out_expand     = false;
        out_buffer     = out_buffer;

        write_pid      = 0;
        write_index    = 0;
        write_max      = 0;
        write_out      = 0;
        write_failed   = false;
        write_buffer   = write_buffer;

        read_fun       = default_reader fd;
        write_fun      = default_writer fd
      }

let set_id info id =
   info.channel_id <- id

let of_bytes file line char s =
   let len = Bytes.length s in
      { channel_id     = 0;
        channel_fd     = None;
        channel_kind   = FileChannel;
        channel_mode   = InChannel;
        channel_file   = file;
        channel_binary = true;

        start_line     = line;
        start_char     = char;
        middle_index   = 0;
        middle_line    = line;
        middle_char    = char;

        in_index     = 0;
        in_max       = len;
        in_buffer    = s;
        in_cr        = false;
        lex_index    = 0;

        out_max      = 0;
        out_expand   = false;
        out_buffer   = Bytes.empty;

        write_pid    = 0;
        write_index  = 0;
        write_max    = 0;
        write_out    = 0;
        write_failed = false;
        write_buffer = Bytes.empty;

        read_fun     = null_reader;
        write_fun    = null_writer
      }

let of_fun read write =
   let out_buffer = Bytes.create buf_size in
   { channel_id     = 0;
     channel_fd     = None;
     channel_kind   = FileChannel;
     channel_mode   = InOutChannel;
     channel_file   = fun_sym;
     channel_binary = true;

     start_line     = 1;
     start_char     = 0;
     middle_index   = 0;
     middle_line    = 1;
     middle_char    = 0;

     in_index     = 0;
     in_max       = 0;
     in_buffer    = Bytes.create buf_size;
     in_cr        = false;
     lex_index    = 0;

     out_max      = 0;
     out_expand   = false;
     out_buffer   = out_buffer;

     write_pid    = 0;
     write_index  = 0;
     write_max    = 0;
     write_out    = 0;
     write_failed = false;
     write_buffer = out_buffer;

     read_fun     = read;
     write_fun    = write
   }

let of_loc_string file line char s =
   of_bytes (Lm_symbol.add file) line char (Bytes.of_string s)

let of_substring s off len =
   of_bytes string_sym 1 0 (Bytes.of_string (String.sub s off len))

let of_string s =
   of_bytes string_sym 1 0 (Bytes.of_string s)

let info channel =
   let id = channel.channel_id in
   let kind = channel.channel_kind in
   let mode = channel.channel_mode in
   let binary = channel.channel_binary in
      id, kind, mode, binary

let name channel =
   Lm_symbol.to_string channel.channel_file

let descr channel =
   match channel.channel_fd with
      Some fd ->
         fd
    | None ->
         raise (Unix.Unix_error (Unix.EINVAL, "descr", ""))

let set_io_functions info reader writer =
   info.read_fun <- reader;
   info.write_fun <- writer

let create_loc_string_aux file line char =
   let out_buffer = Bytes.create buf_size in
   { channel_id     = 0;
     channel_fd     = None;
     channel_kind   = FileChannel;
     channel_mode   = OutChannel;
     channel_file   = file;
     channel_binary = true;

     start_line     = line;
     start_char     = char;
     middle_index   = 0;
     middle_line    = line;
     middle_char    = char;

     in_index     = 0;
     in_max       = 0;
     in_buffer    = Bytes.empty;
     in_cr        = false;
     lex_index    = 0;

     out_max      = 0;
     out_expand   = true;
     out_buffer   = out_buffer;

     write_pid    = 0;
     write_index  = 0;
     write_max    = 0;
     write_out    = 0;
     write_failed = false;
     write_buffer = out_buffer;

     read_fun     = null_reader;
     write_fun    = null_writer
   }

let create_loc_string file line char =
   create_loc_string_aux (Lm_symbol.add file) line char

let create_string () =
   create_loc_string_aux string_sym 1 0

(************************************************************************
 * Line ending translation.
 *)

(*
let debug_get s i =
   eprintf "String.get: %d[%d]@." (String.length s) i;
   String.get s i

let debug_set s i c =
   eprintf "String.set: %d[%d]@." (String.length s) i;
   String.set s i c
 *)

let string_get = Bytes.unsafe_get
let string_set = Bytes.unsafe_set

let expand_text obuffer omax wbuffer =
   assert (omax >= 0 && omax <= Bytes.length obuffer && omax * 2 <= Bytes.length wbuffer);
   let rec copy1 src dst =
      if src = omax then
         dst
      else
         match string_get obuffer src with
            '\n' ->
               string_set wbuffer dst '\r';
               string_set wbuffer (succ dst) '\n';
               copy1 (succ src) (dst + 2)
          | c ->
               string_set wbuffer dst c;
               copy1 (succ src) (succ dst)
   in
      copy1 0 0

let squash_text buffer off amount =
   assert (off >= 0 && amount >= 0 && off + amount <= Bytes.length buffer);
   if amount = 0 then
      0
   else
      let max = off + amount in
      let rec copy2 dst src =
         if src = max then
            dst - off
         else if src = max - 1 then
            begin
               string_set buffer dst (string_get buffer src);
               succ dst - off
            end
         else
            match string_get buffer src with
               '\r' when string_get buffer (succ src) = '\n' ->
                  string_set buffer dst '\n';
                  copy2 (succ dst) (src + 2)
             | _ ->
                  string_set buffer dst (string_get buffer src);
                  copy2 (succ dst) (succ src)
      in
         copy2 off off

(************************************************************************
 * Line numbers.
 *)

(*
 * Get the line/char for a particular point in the input buffer.
 *)
let line_of_index info buffer index =
   let start_line = info.start_line in
   let start_char = info.start_char in
   let middle_index = info.middle_index in
   let middle_line = info.middle_line in
   let middle_char = info.middle_char in
   let rec search line char i =
      if i = index then
         begin
            info.middle_index <- index;
            info.middle_line <- line;
            info.middle_char <- char;
            line, char
         end
      else if Bytes.get buffer i = '\n' then
         search (succ line) 0 (succ i)
      else
         search line (succ char) (succ i)
   in
      if index >= middle_index then
         search middle_line middle_char middle_index
      else
         search start_line start_char 0

(*
 * Reset the input buffer.
 * This resets the start line and position.
 *)
let reset_input_buffer info =
   let line, char = line_of_index info info.in_buffer info.in_max in
      info.start_line   <- line;
      info.start_char   <- char;
      info.middle_index <- 0;
      info.middle_line  <- line;
      info.middle_char  <- char;
      info.in_max       <- 0;
      info.in_index     <- 0;
      info.in_cr        <- false;
      info.lex_index    <- 0

(*
 * Drop what has been read from the input buffer, but for its last keep
 * characters.
 *)
let shift_input_buffer info keep =
   let in_buffer = info.in_buffer in
   let in_index = info.in_index in
   let lex_index = info.lex_index in
   let in_max = info.in_max in
   let drop = in_index - keep in
   let line, char = line_of_index info in_buffer drop in
      Bytes.blit in_buffer drop in_buffer 0 (in_max - drop);
      info.start_line   <- line;
      info.start_char   <- char;
      info.middle_index <- 0;
      info.middle_line  <- line;
      info.middle_char  <- char;
      info.in_index     <- keep;
      info.in_max       <- in_max - drop;
      info.lex_index    <- lex_index - drop

(*
 * Make a larger input buffer. The buffer of a string channel is the string,
 * which has no room at all.
 *)
let grow_input_buffer info =
   let buffer = info.in_buffer in
   let new_buffer = Bytes.create (Stdlib.max (Bytes.length buffer * 2) 32) in
      Bytes.blit buffer 0 new_buffer 0 info.in_max;
      info.in_buffer <- new_buffer

(*
 * Put the '\r' that waits into the buffer, for a caller who does not ask
 * whether a '\n' follows.
 *)
let release_cr info =
   if info.in_cr then
      begin
         if info.in_max = Bytes.length info.in_buffer then
            grow_input_buffer info;
         Bytes.set info.in_buffer info.in_max '\r';
         info.in_max <- succ info.in_max;
         info.in_cr  <- false
      end

let set_binary_mode =
   if Sys.os_type = "Win32" then
      (fun info flag ->
         info.channel_binary <- flag;
         if flag then
            release_cr info)
   else
      (fun _ _ -> ())

let set_line info name line =
   shift_input_buffer info 0;
   info.start_line   <- line;
   info.start_char   <- 0;
   info.middle_line  <- line;
   info.middle_char  <- 0;
   info.channel_file <- Lm_symbol.add name

(*
 * Input has a stream of its own on a pipe or a socket, and on a channel with
 * functions and no descriptor: output has no effect on the input, and the
 * location is where reading has reached. A file with a descriptor has one
 * position for both, and a channel for output only has no input.
 *)
let two_streams info =
   info.channel_mode <> OutChannel && (info.channel_kind <> FileChannel || info.channel_fd = None)

(*
 * The write buffer has been written: drop its data from the output buffer.
 * Keep the data that was added after the write buffer was made (the write
 * may have stopped part of the way, or be the work of an output thread).
 * This moves the start line and position, unless they are the input's.
 *)
let release_output_buffer info =
   let written = info.write_out in
   let rest = info.out_max - written in
   if not (two_streams info) then
      begin
         let line, char = line_of_index info info.out_buffer written in
            info.start_line   <- line;
            info.start_char   <- char;
            info.middle_index <- 0;
            info.middle_line  <- line;
            info.middle_char  <- char
      end;
   Bytes.blit info.out_buffer written info.out_buffer 0 rest;
   info.out_max      <- rest;
   info.write_index  <- 0;
   info.write_max    <- 0;
   info.write_out    <- 0

(************************************************************************
 * Output string buffers.
 *)

(*
 * For string buffers, expand the output instead of
 * flushing.
 *)
let expand_output info =
   let buffer = info.out_buffer in
   let max = info.out_max in
      if max = Bytes.length buffer then begin
         let buffer2 = Bytes.create (max * 2) in
            Bytes.blit buffer 0 buffer2 0 max;
            info.out_buffer <- buffer2;
            if info.channel_binary then
               info.write_buffer <- buffer2;
      end

let to_string info =
   let buffer = info.out_buffer in
   let max = info.out_max in
      Bytes.to_string (Bytes.sub buffer 0 max)

(************************************************************************
 * Flushing and filling.
 *)

(*
 * Refuse a range outside the string before anything is done to the channel.
 *)
let check_range name length off len =
   if off < 0 || len < 0 || off > length - len then
      invalid_arg name

(*
 * Flush the input.
 * When output is started, the remaining input is discarded: a file has one
 * position. A channel of two streams keeps its input.
 * Update the current position and line number information.
 *)
let flush_input info =
   if info.channel_kind = FileChannel && (info.in_max <> 0 || info.in_cr) && not (two_streams info) then
      reset_input_buffer info

(*
 * Start the write buffer. The mode may have changed since the last write.
 *)
let setup_write_buffer info =
   if info.write_max = 0 then
      let wmax =
         if info.channel_binary then
            begin
               info.write_buffer <- info.out_buffer;
               info.out_max
            end
         else
            begin
               if info.write_buffer == info.out_buffer then
                  info.write_buffer <- Bytes.create (2 * Bytes.length info.out_buffer);
               expand_text info.out_buffer info.out_max info.write_buffer
            end
      in
         info.write_index <- 0;
         info.write_max <- wmax;
         info.write_out <- info.out_max

(*
 * Flush the buffer, but write only once.
 *)
let flush_output_once info =
   setup_write_buffer info;
   let off = info.write_index in
   let max = info.write_max in
   let buf = info.write_buffer in
   let write = info.write_fun in
   let count = write buf off (max - off) in
   let off' = off + count in
      if off' = max then
         release_output_buffer info
      else
         info.write_index <- off'

(*
 * Flush the buffer, with what is added to it while it is being written.
 *)
let rec flush_aux info =
   info.write_failed <- false;
   setup_write_buffer info;
   let buf = info.write_buffer in
   let writer = info.write_fun in

   (* Now write the data directly *)
   let rec write () =
      let index = info.write_index in
      let max = info.write_max in
      let len = max - index in
         if len <> 0 then
            let count = writer buf index len in
               info.write_index <- index + count;
               write ()
   in
      write ();
      release_output_buffer info;
      if info.out_max <> 0 then
         flush_aux info

let flush_output info =
   let pid = info.write_pid in
      if pid <> 0 then
         Lm_thread_pool.waitpid pid;
      if info.out_expand then
         expand_output info
      else
         flush_aux info

(*
 * The number of output threads that have not finished, over all channels.
 *)
let output_threads = ref 0

(*
 * Start an output thread trying to write the data to the pipe. If it
 * fails, the next flush of the channel meets the error; a write that would
 * only block is tried again. The caller may not hold the lock of
 * Lm_thread_pool, and then the thread can finish before create returns.
 * If create raises, its job may still be in the queue: it does nothing.
 *)
let start_output_thread info =
   if info.write_pid = 0 then
      let live = ref true in
      let finish () =
         if !live then
            begin
               live := false;
               info.write_pid <- 0;
               decr output_threads
            end
      in
         info.write_pid <- -1;
         incr output_threads;
         match
            Lm_thread_pool.create false (fun () ->
                  match if !live then flush_aux info with
                     () ->
                        finish ()
                   | exception Unix.Unix_error ((Unix.EAGAIN | Unix.EWOULDBLOCK | Unix.EINTR), _, _) ->
                        finish ()
                   | exception Unix.Unix_error _ ->
                        info.write_failed <- true;
                        finish ()
                   | exception exn ->
                        info.write_failed <- true;
                        finish ();
                        raise exn)
         with
            pid ->
               if info.write_pid <> 0 then
                  info.write_pid <- pid
          | exception exn ->
               finish ();
               raise exn

let start_output_threads wfd_pipe =
   List.iter start_output_thread wfd_pipe

(*
 * Flush and close the channel. The descriptor is closed whatever the flush
 * does.
 *)
let close info =
   let close_descr () =
      match info.channel_fd with
         Some fd ->
            Unix.close fd
       | None ->
            ()
   in
      flush_input info;
      match flush_output info with
         ()
       | exception Unix.Unix_error _ ->
            close_descr ()
       | exception exn ->
            (try close_descr () with Unix.Unix_error _ -> ());
            raise exn

(*
 * A channel with no output buffer (an input-only string channel) hands its
 * output to the writer at once; flushing frees no room. The channel's own
 * writer refuses it, but one from set_io_functions may take a part.
 *)
let rec write_unbuffered info buf off len =
   if len <> 0 then
      let count = info.write_fun buf off len in
         write_unbuffered info buf (off + count) (len - count)

(*
 * Print a byte.
 *)
let rec output_char info c =
   let max = info.out_max in
   let buffer = info.out_buffer in
      flush_input info;
      if Bytes.length buffer = 0 then
         write_unbuffered info (Bytes.make 1 c) 0 1
      else if max = Bytes.length buffer then
         begin
            flush_output info;
            output_char info c
         end
      else
         begin
            Bytes.set buffer max c;
            info.out_max <- succ max
         end

let output_byte info c =
   output_char info (Char.chr c)

(*
 * Write a substring. If it fits in the buffer, but not in the room that is
 * left, flush before any of it is taken: if the flush raises, the caller can
 * output the same again.
 *)
let rec output_buffer info buf off len =
   let max = info.out_max in
   let buffer = info.out_buffer in
   let avail = Bytes.length buffer - max in
      if len <> 0 then
         begin
            check_range "Lm_channel.output_buffer" (String.length buf) off len;
            flush_input info;
            if Bytes.length buffer = 0 then
               write_unbuffered info (Bytes.of_string (String.sub buf off len)) 0 len
            else if avail = 0 || (len > avail && len <= Bytes.length buffer && not info.out_expand) then
               begin
                  flush_output info;
                  output_buffer info buf off len
               end
            else
               let amount = min avail len in
                  String.blit buf off buffer max amount;
                  info.out_max <- max + amount;
                  output_buffer info buf (off + amount) (len - amount)
         end

let output_string info buf =
   output_buffer info buf 0 (String.length buf)

(*
 * Write allows for partial writes.
 * This is always in binary mode.
 *)
let write info buf off len =
   if info.out_expand then
      (* a string channel: its writer is null_writer, so append as the
       * output_* functions do *)
      begin
         output_buffer info (Bytes.sub_string buf off len) 0 len;
         len
      end
   else
      begin
         if len <> 0 then
            begin
               check_range "Lm_channel.write" (Bytes.length buf) off len;
               flush_input info
            end;
         flush_output info;
         info.write_fun buf off len
      end

(*
 * Check if there is input already in the buffer.
 *)
let poll info =
   let index = info.in_index in
   let max = info.in_max in
      index <> max

(*
 * Read into the input buffer, from off on and at most room characters (more
 * than one). In text mode, translate the line endings, and hold back a '\r'
 * at the end. Nothing changes if the reader raises. The answer is 0 only at
 * the end of the file; a '\r' that was held back is then the last character.
 *)
let rec read_input info off room =
   let buf = info.in_buffer in
   let held = if info.in_cr then 1 else 0 in
   let count =
      try info.read_fun buf (off + held) (room - held) with
         e ->
            (* a reader that has output to a file's channel has cleared it *)
            info.in_cr <- held <> 0;
            raise e
   in
   let total = held + count in
      if held <> 0 then
         Bytes.set buf off '\r';
      info.in_cr <- false;
      if count = 0 || info.channel_binary then
         total
      else if Bytes.get buf (off + total - 1) <> '\r' then
         squash_text buf off total
      else
         begin
            info.in_cr <- true;
            if total = 1 then
               read_input info off room
            else
               squash_text buf off (total - 1)
         end

(*
 * Get data when all of the buffer has been read. Keep the last character: a
 * lexer asks for it, also when the reader has no more or raises.
 *)
let fillbuf info =
   if info.in_index > 1 then
      shift_input_buffer info 1;
   if Bytes.length info.in_buffer - info.in_max <= 1 then
      grow_input_buffer info;
   let max = info.in_max in
   let count = read_input info max (Bytes.length info.in_buffer - max) in
      if count = 0 then
         raise End_of_file;
      if info.in_max = max then
         (* in_index is max already *)
         info.in_max <- max + count
      else
         begin
            (* The reader has output to a file's channel, which discards the
             * input: the location is already past the character that was kept. *)
            Bytes.blit info.in_buffer max info.in_buffer 0 count;
            info.in_index <- 0;
            info.in_max   <- count
         end

(*
 * Get a single char.
 *)
let rec input_char info =
   let index = info.in_index in
   let max = info.in_max in
   let buf = info.in_buffer in
      flush_output info;
      if index = max then
         begin
            fillbuf info;
            input_char info
         end
      else
         let c = Bytes.get buf index in
            info.in_index <- succ index;
            c

(*
 * Translate to an integer.
 *)
let input_byte info =
   Char.code (input_char info)

(*
 * Where the next character of the input stands, and the character before it
 * if there is one in the buffer.
 *)
let input_position info =
   let index = info.in_index in
   let line, char = line_of_index info info.in_buffer index in
   let prev =
      if index = 0 then
         Bytes.empty
      else
         Bytes.sub info.in_buffer (pred index) 1
   in
      line, char, prev

(*
 * Put back what an input function has taken since that position: the reader
 * raised before there was enough. Keep the character before it, as
 * shift_input_buffer does.
 *)
let give_back info (line, char, prev) s off len =
   if len <> 0 then
      let keep = Bytes.length prev in
      let line, char =
         if keep = 0 then
            line, char
         else if Bytes.get prev 0 = '\n' then
            pred line, 0
         else
            line, pred char
      in
      let rest = info.in_max - info.in_index in
      let max = keep + len + rest in
      let buffer = Bytes.create (Stdlib.max max (Bytes.length info.in_buffer)) in
         Bytes.blit prev 0 buffer 0 keep;
         Bytes.blit s off buffer keep len;
         Bytes.blit info.in_buffer info.in_index buffer (keep + len) rest;
         info.in_buffer    <- buffer;
         info.start_line   <- line;
         info.start_char   <- char;
         info.middle_index <- 0;
         info.middle_line  <- line;
         info.middle_char  <- char;
         info.in_index     <- keep;
         info.in_max       <- max;
         info.lex_index    <- keep

(*
 * Read data into a buffer.
 *)
let input_buffer info s off len =
   if len <> 0 then
      check_range "Lm_channel.input_buffer" (Bytes.length s) off len;
   flush_output info;
   let start = input_position info in
   let rec fill off' len' =
      if len' <> 0 then
         let index = info.in_index in
         let avail = info.in_max - index in
            if avail = 0 then
               begin
                  (try fillbuf info; flush_output info with
                      End_of_file ->
                         raise End_of_file
                    | e ->
                         give_back info start s off (off' - off);
                         raise e);
                  fill off' len'
               end
            else
               let amount = min avail len' in
                  Bytes.blit info.in_buffer index s off' amount;
                  info.in_index <- index + amount;
                  fill (off' + amount) (len' - amount)
   in
      fill off len

(*
 * Read a line. If the reader raises in the middle, the line stays in the
 * channel; at the end of the file, a part of a line is a line.
 *)
let input_to_newline info entire =
   flush_output info;
   let start = input_position info in
   let buf = Buffer.create 80 in
   let rec collect () =
      let c = input_char info in
         if c <> '\n' then
            begin
               Buffer.add_char buf c;
               collect ()
            end
         else if entire then
            Buffer.add_char buf c
   in
      (try collect () with
          End_of_file when Buffer.length buf <> 0 ->
             ()
        | e ->
             give_back info start (Buffer.to_bytes buf) 0 (Buffer.length buf);
             raise e);
      Buffer.contents buf

(*
 * Read a line, do not include the line-ending.
 *)
let input_line info =
   input_to_newline info false

(*
 * Read a line, include the line-ending.
 *)
let input_entire_line info =
   input_to_newline info true

(*
 * Read allows for partial reading.
 *)
let read info s off len =
   flush_output info;
   if info.in_index = info.in_max && len > 0 then
      release_cr info;
   let index = info.in_index in
   let avail = info.in_max - index in
      if avail = 0 then
         info.read_fun s off len
      else
         let amount = min len avail in
            Bytes.blit info.in_buffer index s off amount;
            info.in_index <- index + amount;
            amount

(*
 * Export the flusher.
 *)
let flush = flush_output

(*
 * Positioning.
 * The tell function is unreliable on text files.
 *)
let tell info =
   let pos = Unix.lseek (descr info) 0 Unix.SEEK_CUR in
      if info.out_max <> 0 then
         (* the descriptor is past the part that is already written *)
         pos + info.out_max - info.write_index
      else
         (* the descriptor is past the whole buffered input; the
          * position is where reading has reached in it *)
         pos - (info.in_max - info.in_index) - (if info.in_cr then 1 else 0)

let seek info pos whence =
   (* the descriptor first: a channel without one (a string channel)
    * raises here, before its buffered input is discarded *)
   let fd = descr info in
      flush_output info;
      flush_input info;
      Unix.lseek fd pos whence

(*
 * Get the current location.
 *)
let loc info =
   let out_max = info.out_max in
   let in_index = info.in_index in
   let in_buffer = info.in_buffer in
   let out_buffer = info.out_buffer in
   let file = info.channel_file in
   let line, char =
      if out_max <> 0 && not (two_streams info) then
         line_of_index info out_buffer out_max
      else
         line_of_index info in_buffer in_index
   in
      create_loc file line char line char

(************************************************************************
 * Select.
 * Bah, this is tough on Win32.
 *)
let rec classify files pipes sockets fdl =
   match fdl with
      fd :: fdl ->
         let files, pipes, sockets =
            match fd.channel_kind with
               FileChannel ->
                  fd :: files, pipes, sockets
             | PipeChannel ->
                  files, fd :: pipes, sockets
             | SocketChannel ->
                  files, pipes, fd :: sockets
         in
            classify files pipes sockets fdl
    | [] ->
         files, pipes, sockets

(*
 * Find input channels with nonempty buffers.
 *)
let rec find_read_nonempty l rfd =
   match rfd with
      fd :: rfd ->
         let l =
            if fd.in_max <> fd.in_index then
               fd :: l
            else
               l
         in
            find_read_nonempty l rfd
    | [] ->
         l

(*
 * Find output channels that a write will not block: the buffer is empty,
 * or the last write failed and the next one will report it.
 *)
let rec find_write_empty l wfd =
   match wfd with
      fd :: wfd ->
         let l =
            if fd.out_max = 0 || fd.out_expand || fd.write_failed then
               fd :: l
            else
               l
         in
            find_write_empty l wfd
    | [] ->
         l

(*
 * Look at all the input pipes and see if any data is available.
 *)
external peek_pipe : Unix.file_descr -> bool = "omake_shell_peek_pipe"

let rec peek_pipes l pipes =
   match pipes with
      pipe :: pipes ->
         let l =
            if peek_pipe (descr pipe) then
               pipe :: l
            else
               l
         in
            peek_pipes l pipes
    | [] ->
         l

(*
 * Wait without the lock of Lm_thread_pool while an output thread has not
 * finished: it cannot write until it has the lock. A caller that does not
 * hold the lock cannot release it (Sys_error), and has no need to.
 *)
let wait_for_output_threads f =
   if !output_threads = 0 then
      f ()
   else
      let released = ref false in
         try blocking_section (fun () -> released := true; f ()) () with
            Sys_error _ when not !released ->
               f ()

(*
 * Aux function to translate between descriptors and channels.
 *)
let select_aux rfd_sockets wfd_sockets efd_sockets timeout =
   let rfd = List.map descr rfd_sockets in
   let wfd = List.map descr wfd_sockets in
   let efd = List.map descr efd_sockets in
   let rfd, wfd, efd = wait_for_output_threads (fun () -> Unix.select rfd wfd efd timeout) in
   let rfd_sockets = List.filter (fun fd -> List.mem (descr fd) rfd) rfd_sockets in
   let wfd_sockets, wrote =
      List.fold_left (fun (wfd_sockets, wrote) fd ->
            if List.mem (descr fd) wfd then
               let wrote =
                  if fd.out_max <> 0 then
                     begin
                        flush_output_once fd;
                        true
                     end
                  else
                     wrote
               in
                  fd :: wfd_sockets, wrote
            else
               wfd_sockets, wrote) ([], false) wfd_sockets
   in
   let efd_sockets = List.filter (fun fd -> List.mem (descr fd) efd) efd_sockets in
      rfd_sockets, wfd_sockets, efd_sockets, wrote

(*
 * Periodically poll to see if something has happened.
 * If necessary, poll interval is 50msec.
 *)
let poll_interval = 0.050

let rec select_poll rfd_pipes rfd_sockets wfd_pipes wfd_sockets efd_sockets expire =
   let wfd_empty = find_write_empty [] wfd_pipes in
      if wfd_empty <> [] then
         [], wfd_empty, []
      else
         (* Peek at the pipes and see if they are ready for reading *)
         let rfd_pipes_ready = peek_pipes [] rfd_pipes in
            if rfd_pipes_ready <> [] then
               rfd_pipes_ready, [], []
            else
               (* Start the writer threads for the pipes *)
               let () = start_output_threads wfd_pipes in

               (* Compute the nest polling interval *)
               let timeout, final_attempt =
                  if rfd_pipes = [] && wfd_pipes = [] then
                     if expire < 0.0 then
                        (* No limit, as for the pipes below: a negative
                           timeout makes Unix.select wait. *)
                        -1.0, true
                     else
                        let now = Unix.gettimeofday () in
                        let timeout = expire -. now in
                           max timeout 0.0, true
                  else if expire < 0.0 then
                     poll_interval, false
                  else
                     let now = Unix.gettimeofday () in
                     let timeout = expire -. now in
                        if timeout < poll_interval then
                           max timeout 0.0, true
                        else
                           poll_interval, false
               in

               (* Perform the select on the sockets *)
               let rfd, wfd, efd, wrote = select_aux rfd_sockets wfd_sockets efd_sockets timeout in
                  if rfd <> [] || wfd <> [] || efd <> [] then
                     (* Success with a socket *)
                     rfd, wfd, efd

                  else if final_attempt && not wrote then
                     (* Reached the timeout *)
                     [], [], []

                  else
                     (* Timeout occurred, try again *)
                     select_poll rfd_pipes rfd_sockets wfd_pipes wfd_sockets efd_sockets expire

(*
 * If there are no pipes, just call select directly.
 *)
let select rfd wfd efd timeout =
   let rfd_files, rfd_pipes, rfd_sockets = classify [] [] [] rfd in
   let wfd_files, wfd_pipes, wfd_sockets = classify [] [] [] wfd in
   let efd_files, _efd_pipes, efd_sockets = classify [] [] [] efd in
      if rfd_files <> [] || wfd_files <> [] || efd_files <> [] then
         rfd_files, wfd_files, efd_files
      else
         let rfd_nonempty = find_read_nonempty [] rfd_pipes in
         let rfd_nonempty = find_read_nonempty rfd_nonempty rfd_sockets in
            if rfd_nonempty <> [] then
               rfd_nonempty, [], []
            else
               let expire =
                  if timeout <= 0.0 then
                     timeout
                  else
                     Unix.gettimeofday () +. timeout
               in
                  select_poll rfd_pipes rfd_sockets wfd_pipes wfd_sockets efd_sockets expire

(************************************************************************
 * Lexing functions.
 *
 * When the lexer is working, it needs to buffer *all* the input,
 * so we never throw the input away.
 *)
module LexerInput =
struct
   type t = channel

   (*
    * These are special characters used to identify begin-of-file
    * and end-of-file conditions.
    *)
   let eof = -1
   let bof = -2

   (*
    * Start lex mode.
    *)
   let lex_start channel =
      let index = channel.in_index in
      let buffer = channel.in_buffer in
      let prev =
         if index = 0 then
            bof
         else
            Char.code (Bytes.get buffer (pred index))
      in
         channel.lex_index <- channel.in_index;
         prev

   (*
    * Restart at a previous position.
    *)
   let lex_restart channel pos =
      let max = channel.in_max in
      let index = channel.in_index in
         assert (pos >= 0 && pos <= max - index);
         channel.lex_index <- index + pos

   (*
    * Stop lexing.
    * The argument is how much data was read in lex mode.
    *)
   let lex_stop channel pos =
      channel.in_index <- channel.in_index + pos;
      assert(channel.in_index <= channel.in_max)

   (*
    * Get the string matched by the lexer.
    *)
   let lex_string channel pos =
      let start = channel.in_index in
      let buffer = channel.in_buffer in
         Bytes.to_string (Bytes.sub buffer start pos)

   (*
    * Get the string matched by the lexer.
    *)
   let lex_substring channel off len =
      let start = channel.in_index in
      let buffer = channel.in_buffer in
         Bytes.to_string (Bytes.sub buffer (start + off) len)

   (*
    * Fill the buffer in lex mode.
    * We can't discard any of the existing data.
    *)
   let rec lex_fill channel =
      let max = channel.in_max in
      let buffer = channel.in_buffer in
      let start = channel.in_index in
      let len = Bytes.length buffer in
      let amount = len - max in
         (* If we have space, fill it *)
         if amount > 1 then
            let count = read_input channel max amount in
               if count = 0 then
                  eof
               else
                  let c = Bytes.get buffer max in
                     channel.in_max <- max + count;
                     channel.lex_index <- succ max;
                     Char.code c

         (* If we can shift left, do it, but keep the character before the
          * lexeme: if this lexer takes nothing, the next one asks for it *)
         else if start > 1 then
            begin
               shift_input_buffer channel 1;
               lex_fill channel
            end

         (* If the buffer is already too big, return eof *)
         else if len >= lex_buf_size then
            eof

         (*
          * Otherwise grow it.
          *)
         else
            begin
               grow_input_buffer channel;
               lex_fill channel
            end

   (*
    * Get the next character in lex mode.
    *)
   let lex_next channel =
      let max = channel.in_max in
      let buffer = channel.in_buffer in
      let index = channel.lex_index in
         if index = max then
            lex_fill channel
         else
            let c = Bytes.get buffer index in
               channel.lex_index <- succ index;
               Char.code c

   (*
    * Get the current position in lex mode.
    *)
   let lex_pos channel =
      channel.lex_index - channel.in_index

   (*
    * Get the location of the lexeme: off characters from in_index, as
    * lex_string takes them. The lexer has looked past them.
    *)
   let lex_loc channel off =
      let start = channel.in_index in
      let buffer = channel.in_buffer in
      let line1, char1 = line_of_index channel buffer start in
      let line2, char2 = line_of_index channel buffer (start + off) in
         create_loc channel.channel_file line1 char1 line2 char2

   (*
    * Add any remaining buffered text to a buffer.
    *)
   let lex_buffer channel buf =
      release_cr channel;
      let max = channel.in_max in
      let buffer = channel.in_buffer in
      let start = channel.in_index in
         Buffer.add_subbytes buf buffer start (max - start);
         channel.in_index <- max
end

(*
 * -*-
 * Local Variables:
 * End:
 * -*-
 *)
