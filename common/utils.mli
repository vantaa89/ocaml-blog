open! Core

(** Returns [None] if [list] is empty, [Some x] if [list] contains exactly one
    element [x], and raises with [error_message list] otherwise. *)
val expect_at_most_one : 'a list -> error_message:('a list -> Sexp.t) -> 'a option

val read_minutes : markdown:string -> int

(** Extracts the first image url without the caption from the input markdown to use as a thumbnail *)
val first_image : markdown:string -> string option
