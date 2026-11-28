open! Core
open! Async
open! Import

(** Converts to [TIMESTAMPTZ] without going through [Time_float], unlike
    [Pgx_async.Value.of_time]. Note that [TIMESTAMPTZ] itself only keeps microseconds, so
    a written [Time_ns.t] does not round-trip. *)
val value_of_time_ns : Time_ns.t -> Pgx.Value.t

module type Table = sig
  type t

  val table : string
  val columns : string list
  val create_sql : string list
  val of_row : Pgx.Value.t list -> t
  val to_row : t -> Pgx.Value.t list
end

module User : sig
  type t =
    { id : User_id.t
    ; username : string
    ; email : string
    ; password_hash : string
    ; date_joined : Date.t
    ; last_login : Time_ns.t option
    }

  include Table with type t := t
end

module Image : sig
  type t =
    { id : Image_id.t
    ; filename : string
    ; date : Date.t
    }

  include Table with type t := t

  val url : t -> string
end

module Tag : sig
  type t =
    { id : Tag_id.t
    ; name : string
    }

  include Table with type t := t
end

module Post : sig
  type t =
    { id : Post_id.t
    ; title : string
    ; slug : string
    ; content_en : string option
    ; content_ko : string option
    ; author_id : User_id.t
    ; created_at : Time_ns.t
    ; special_post : bool
    ; hidden : bool
    }

  include Table with type t := t

  val content_by_language : t -> string Language.Map.t

  (** The first image of the post, English first *)
  val thumbnail : t -> string option
end

module Publication : sig
  type t =
    { id : Publication_id.t
    ; title : string
    ; image_id : Image_id.t
    ; authors : string
    ; journal : string
    ; link : string option
    ; hidden : bool
    }

  include Table with type t := t
end

module News : sig
  type t =
    { id : News_id.t
    ; content : string
    ; date : Date.t
    }

  include Table with type t := t
end

module Session : sig
  type t =
    { token_hash : Token.Hash.t
    ; user_id : User_id.t
    ; expires_at : Time_ns.t
    }

  include Table with type t := t
end

module Api_token : sig
  type t =
    { label : string
    ; token_hash : Token.Hash.t
    ; user_id : User_id.t
    ; created_at : Time_ns.t
    }

  include Table with type t := t
end

module Post_tag : sig
  type t =
    { post_id : Post_id.t
    ; tag_id : Tag_id.t
    }

  include Table with type t := t
end

val create_sql : string list
