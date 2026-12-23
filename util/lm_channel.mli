(*
 * Generic buffered IO channel.
 *
 * ----------------------------------------------------------------
 *
 * @begin[license]
 * Copyright (C) 2004 Mojave Group, Caltech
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
 * Author: Jason Hickey
 * @email{jyh@cs.caltech.edu}
 * @end[license]
 *)
open Lm_location

type channel
type t = channel

(*
 * The channel may be a file, pipe, or socket.
 *)
type kind =
   FileChannel
 | PipeChannel
 | SocketChannel

type mode =
   InChannel
 | OutChannel
 | InOutChannel

(* Creation *)
val create        : string -> kind -> mode -> bool -> Unix.file_descr option -> t
val name          : t -> string
val descr         : t -> Unix.file_descr

(*
 * Flush and close the channel. If the flush raises a Unix_error it is
 * ignored, and what was not written is lost; flush first to see the error.
 * Any other exception (of a writer from set_io_functions) is raised after
 * the descriptor is closed.
 *)
val close         : t -> unit
val info          : t -> int * kind * mode * bool

val set_id        : t -> int -> unit

val of_string     : string -> t
val of_substring  : string -> int -> int -> t
val of_loc_string : string -> int -> int -> string -> t
val of_fun        : (bytes -> int -> int -> int) -> (bytes -> int -> int -> int) -> t

(* Output to strings *)
val create_string     : unit -> t
val create_loc_string : string -> int -> int -> t
val to_string         : t -> string

(* Set the file and line number *)
val set_line      : t -> string -> int -> unit

(*
 * Set text vs binary mode. Output that is still in the buffer is written
 * in the new mode, except what a flush or a select has already tried to
 * write: that is finished in the old mode. Flush first if all of it should
 * be written in the old mode. Input that is already in the buffer stays as
 * it was read.
 * No effect unless on Win32.
 *)
val set_binary_mode : t -> bool -> unit

(*
 * The write function is arbitrary and can be replaced. It returns how much
 * it took; a flush calls it again for the rest, and write returns the same
 * number. If it can take nothing it has to raise Unix.Unix_error. One that
 * returns 0 is called again and again, by a flush and by an output to a
 * channel of of_string.
 *
 * The reader can output to the channel. On a file with a descriptor, which has
 * one position, that output discards the input that is not read yet: a lexer
 * must not read such a channel, and after a read that is refused the location
 * is not right.
 *)
val set_io_functions : t ->
   (bytes -> int -> int -> int) ->  (* Reader *)
   (bytes -> int -> int -> int) ->  (* Writer *)
   unit

(* Positioning *)
val tell            : t -> int
val seek            : t -> int -> Unix.seek_command -> int

(*
 * The line and character that the input functions have reached, or the
 * output functions on a channel for output only. On any other channel it is
 * the input's, also when the channel is only written to, except on a file
 * with a descriptor, which has one position. What read takes straight from
 * the descriptor and what write puts there are not counted.
 *)
val loc             : t -> loc

(*
 * Check if there is already input in the buffer. In text mode a "\r" at the
 * end is not counted, nor by select: the input functions have to see first
 * what follows. read gives it at once.
 *)
val poll          : t -> bool

(*
 * Buffered IO. If the reader raises before there is enough (EAGAIN), what has
 * come stays in the channel, and the call can be tried again. At the end of
 * the file input_line and input_entire_line give the part of a line that is
 * there, if any; input_buffer raises End_of_file and has taken what was there.
 *)
val input_char    : t -> char
val input_byte    : t -> int
val input_buffer  : t -> bytes -> int -> int -> unit
val input_line    : t -> string
val input_entire_line : t -> string

(*
 * read is a partial read. It returns the bytes already in the channel's
 * buffer if there are any, and otherwise reads straight from the
 * descriptor into [s]. On a text-mode channel (Windows only) the
 * buffer holds translated text ("\r\n" read as "\n", filled by the
 * input functions above) while a read straight from the descriptor is
 * not translated, so read returns "\r\n" or "\n" depending on what was
 * read before it. Use the input functions to read text.
 *)
val read          : t -> bytes -> int -> int -> int

(*
 * Flush data to the channel. If the write raises, what is not written yet
 * stays in the buffer, and what is output after that joins it; the next
 * flush writes both.
 *)
val flush         : t -> unit

(*
 * Buffered IO. When the buffer has no room these flush it, and raise if that
 * flush does. An output of up to 4096 bytes is then not taken at all, and can
 * be tried again; of a longer one a part may be in the buffer. A channel of
 * of_string has no output buffer: if its writer raises, it may have taken a
 * part already.
 *)
val output_char   : t -> char -> unit
val output_byte   : t -> int -> unit
val output_buffer : t -> string -> int -> int -> unit
val output_string : t -> string -> unit

(*
 * write is a partial write, straight to the descriptor after flushing
 * the buffer: always binary, so "\n" is not written as "\r\n" on a
 * text-mode channel. The output functions above translate.
 * It returns how much it wrote. If the system refuses the rest, that is
 * less than was asked for, and the next write raises the error.
 *)
val write         : t -> bytes -> int -> int -> int

(*
 * Select. A negative timeout waits with no limit. On Windows a pipe is
 * polled every 50 ms, and a pipe writer that still holds buffered output
 * is flushed by an output thread; if that write fails, the writer is ready
 * and its next flush raises the error. In a build without threads (the
 * default profile) that thread cannot start, so select on such a writer
 * raises Invalid_argument "Lm_thread_pool_null.create: threads are not
 * enabled". Flush the channel before selecting on it there. Measured on
 * the Windows CI lanes by test_channel_pipe.
 *)
val select        : t list -> t list -> t list -> float -> t list * t list * t list

(* Lex-mode operations *)
module LexerInput :
sig
   type t = channel

   val lex_start     : t -> int
   val lex_restart   : t -> int -> unit
   val lex_stop      : t -> int -> unit
   val lex_string    : t -> int -> string
   val lex_substring : t -> int -> int -> string
   val lex_next      : t -> int
   val lex_pos       : t -> int
   val lex_buffer    : t -> Buffer.t -> unit
   val lex_loc       : t -> int -> loc
   val bof           : int
   val eof           : int
end

(*!
 * @docoff
 *
 * -*-
 * Local Variables:
 * Caml-master: "compile"
 * End:
 * -*-
 *)
