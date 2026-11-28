open! Core
open! Async
open! Import
module Server = Cohttp_async.Server

module Http_route = struct
  let media_url = String.chop_prefix_exn Urls.media_path ~prefix:"/"
  let static_url = "static"

  type t =
    | Media of { path : string }
    | Static of { path : string }
    | Api of Api.Endpoint.t
    | Page of { post : Database_schema.Post.t option }
    | Login
    | Logout
    | Not_found

  let of_request ~db ~now request : t Deferred.t =
    let path = Uri.path (Cohttp.Request.uri request) in
    let segments = String.split path ~on:'/' |> List.filter ~f:(Fn.non String.is_empty) in
    match Cohttp.Request.meth request with
    | `GET | `HEAD ->
      (match segments with
       | [] -> return (Page { post = None })
       | prefix :: rest ->
         let file_path = String.concat rest ~sep:"/" in
         (match String.equal prefix media_url, String.equal prefix static_url with
          | true, true -> return Not_found (* impossible *)
          | true, false -> return (Media { path = file_path })
          | false, true -> return (Static { path = file_path })
          | false, false ->
            (match Route.of_url ~path ~query:String.Map.empty with
             | Not_found _ -> return Not_found
             | Post { slug } | Edit_post { slug } ->
               let%bind viewer =
                 Session_authenticator.current_user_id
                   ~db
                   ~now
                   ~session_token:(Session_authenticator.token request)
                 >>| ok_exn
               in
               (match%map Database.Post.find_by_slug db ~slug >>| ok_exn with
                | None -> Not_found
                | Some post ->
                  (match Database.Post.visible_to ~viewer post with
                   | true -> Page { post = Some post }
                   | false -> Not_found))
             | Home | Posts _ | New_post | About | Search _ | Login ->
               return (Page { post = None }))))
    | `POST ->
      let route =
        match segments with
        | [ "login" ] -> Login
        | [ "logout" ] -> Logout
        | _ -> Not_found
      in
      return route
    | `PUT ->
      let route =
        match segments with
        | [ "api"; "about" ] -> Api About
        | [ "api"; "cv" ] -> Api Cv
        | _ -> Not_found
      in
      return route
    | _ -> return Not_found
  ;;
end

let with_same_origin_check request ~f =
  match
    Cohttp.Request.headers request |> Cohttp_async_websocket.Header.origin_and_host_match
  with
  | Ok () -> f ()
  | Error error ->
    Log.Global.info_s [%message "Rejected cross-origin request" (error : Error.t)];
    Server.respond_string ~status:`Forbidden "Forbidden"
;;

let serve_file ~docroot ~path =
  (* [resolve_local_file] strips [..] before decoding, so decode first for [..%2f]. *)
  let path = Uri.pct_decode path in
  let file = Cohttp.Path.resolve_local_file ~docroot ~uri:(Uri.make ~path ()) in
  match%bind Sys.is_file file with
  | `Yes -> Server.respond_with_file file
  | `No | `Unknown -> Server.respond_string ~status:`Not_found "File not found"
;;

let serve_index
      ~static_dir
      ~status
      ~path_and_query
      ~(post : Database_schema.Post.t option)
  =
  let file = static_dir ^/ "index.html" in
  match%bind Sys.file_exists file with
  | `No | `Unknown -> Server.respond_string ~status:`Not_found "File not found"
  | `Yes ->
    let%bind template = Reader.file_contents file in
    let escape value =
      let escaped = Buffer.create (String.length value) in
      Cmarkit_html.buffer_add_html_escaped_string escaped value;
      Buffer.contents escaped
    in
    let title =
      Option.value_map post ~default:Owner_profile.info.name ~f:(fun post -> post.title)
    in
    let thumbnail =
      Option.bind post ~f:Database_schema.Post.thumbnail
      |> Option.value ~default:Urls.placeholder_thumbnail
    in
    let absolute url =
      (* Not concatenation, since a thumbnail may be an external url, which [resolve]
         leaves as it is. *)
      Uri.of_string url
      |> Uri.resolve "https" (Uri.of_string Owner_profile.info.url)
      |> Uri.to_string
    in
    let html =
      List.fold
        [ "{{title}}", escape title
        ; "{{site_name}}", escape Owner_profile.info.name
        ; "{{url}}", escape (absolute path_and_query)
        ; "{{image}}", escape (absolute thumbnail)
        ]
        ~init:template
        ~f:(fun html (pattern, with_) -> String.substr_replace_all html ~pattern ~with_)
    in
    Server.respond_string
      ~status
      ~headers:
        (Cohttp.Header.of_list
           [ "content-type", "text/html; charset=utf-8"
             (* The about post's HTML and markdown's raw HTML are shown as they are *)
           ; ( "content-security-policy"
             , "script-src 'self' https://cdn.jsdelivr.net; object-src 'none'; frame-src \
                'none'; base-uri 'none'; form-action 'self'" )
           ])
      html
;;

let serve ~time_source db (config : Config.t) =
  let session_authenticator = Session_authenticator.create ~config ~time_source in
  let http_handler (config : Config.t) () ~body _address request =
    let now = Time_source.now time_source in
    let%bind route = Http_route.of_request ~db ~now request in
    let path_and_query = Uri.path_and_query (Cohttp.Request.uri request) in
    let dispatch () =
      match route with
      | Media { path } -> serve_file ~docroot:config.media_dir ~path
      | Static { path } -> serve_file ~docroot:config.static_dir ~path
      | Page { post } ->
        serve_index ~static_dir:config.static_dir ~status:`OK ~path_and_query ~post
      | Login -> Session_authenticator.login session_authenticator ~db ~now ~body request
      | Logout -> Session_authenticator.logout ~db request
      | Api endpoint -> Api.respond ~db ~media_dir:config.media_dir ~body endpoint request
      | Not_found ->
        serve_index
          ~static_dir:config.static_dir
          ~status:`Not_found
          ~path_and_query
          ~post:None
    in
    match Cohttp.Request.meth request with
    | `GET -> dispatch ()
    | `HEAD ->
      let%bind response, body = dispatch () in
      let%map () = Cohttp_async.Body.drain body in
      (* [encoding] specifies how the recipient knows the end of the body *)
      { response with encoding = Fixed 0L }, Cohttp_async.Body.empty
    | `POST | `PUT | `PATCH | `DELETE | `CONNECT | `OPTIONS | `TRACE | `Other _ ->
      (* A status-changing method should be checked for same-origin. [`GET] and [`HEAD]
         are exempt because browsers omit [Origin] on ordinary navigations. *)
      (match route with
       | Api _ (* Token-authenticated APIs are exempted from same-origin check *)
       | Not_found
         (* This enables API requests with wrong path to see a 404 rather than a 403 *) ->
         dispatch ()
       | Media _ | Static _ | Page _ | Login | Logout ->
         with_same_origin_check request ~f:dispatch)
  in
  Rpc_websocket.Rpc.serve
    ~where_to_listen:(Tcp.Where_to_listen.of_port config.port)
    ~implementations:(Rpc_implementations.implementations ~db ~time_source config)
    ~initial_connection_state:(fun () initiated_from _address _connection ->
      let session_token =
        match (initiated_from : Rpc_websocket.Rpc.Connection_initiated_from.t) with
        | Tcp -> None
        | Websocket_request request -> Session_authenticator.token request
      in
      { session_token })
    ~http_handler:(http_handler config)
    ~on_handler_error:
      (`Call
          (fun address exn ->
            Log.Global.error_s
              [%message
                "Error while handling request"
                  (address : Socket.Address.Inet.t)
                  (exn : Exn.t)]))
    ()
;;
