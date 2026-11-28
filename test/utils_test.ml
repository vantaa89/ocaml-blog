open! Core
open! Import

let%expect_test "[first_image] reads only [![](url)], up to the first [)]" =
  let print_first_image markdown =
    print_s [%sexp (Utils.first_image ~markdown : string option)]
  in
  print_first_image "Intro ![](/media/a.png) then ![](/media/b.png)";
  [%expect {| (/media/a.png) |}];
  print_first_image "(see ![](/media/inner.png))";
  [%expect {| (/media/inner.png) |}];
  print_first_image "![alt](/media/alt.png) ![](/media/ spaced.png)";
  [%expect {| () |}]
;;

let%expect_test "[read_minutes] rounds up 150 words a minute, and is at least one" =
  let print_read_minutes ~words =
    let markdown = List.init words ~f:(fun _ -> "word") |> String.concat ~sep:" \n" in
    print_s [%sexp (Utils.read_minutes ~markdown : int)]
  in
  print_read_minutes ~words:0;
  [%expect {| 1 |}];
  print_read_minutes ~words:150;
  [%expect {| 1 |}];
  print_read_minutes ~words:151;
  [%expect {| 2 |}]
;;
