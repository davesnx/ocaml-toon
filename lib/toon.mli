(** TOON (Token-Oriented Object Notation) encoder and decoder.

    Targets toon-spec: 4.1. *)

type delimiter = Comma | Tab | Pipe

type error = { line : int; message : string }
(** [line] is 1-based; 0 when not tied to a line. *)

val error_to_string : error -> string

val encode : ?delimiter:delimiter -> ?indent_size:int -> Yojson.Safe.t -> string

val decode :
  ?indent_size:int -> ?strict:bool -> string -> (Yojson.Safe.t, error) result
(** An integer that does not fit OCaml's native [int] decodes to [`Intlit] and
    encodes back verbatim. A numeric token whose value is not finite (e.g.
    [1e999]) is a decode error. *)

val pp : Format.formatter -> Yojson.Safe.t -> unit
