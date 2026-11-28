open! Core

let expect_at_most_one list ~error_message =
  match list with
  | [] -> None
  | [ x ] -> Some x
  | _ :: _ :: _ -> raise_s (error_message list)
;;

let words_per_minute = 150

let read_minutes ~markdown =
  let words =
    String.split_on_chars markdown ~on:[ ' '; '\n'; '\t'; '\r' ]
    |> List.count ~f:(Fn.non String.is_empty)
  in
  Int.max 1 ((words + words_per_minute - 1) / words_per_minute)
;;

let first_image ~markdown =
  let pattern = Re.Perl.compile_pat {|!\[\]\(([^\s)]*)\)|} in
  let%map.Option match_groups = Re.exec_opt pattern markdown in
  Re.Group.get match_groups 1
;;
