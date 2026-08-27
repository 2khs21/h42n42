(* .eliom: 한 파일에 서버(OCaml)와 클라이언트(JS) 코드를 같이 씀.
   [%%shared] 둘 다 / [%%server] 서버만 / [%%client] 브라우저만 *)

[%%shared
open Eliom_lib
open Eliom_content
open Html.D (* HTML을 OCaml 값으로 만드는 TyXML. D = Deferred *)
]

(* Eliom 앱 등록. 이 모듈로 페이지를 붙이면 클라이언트 JS도 같이 실림. *)
module H42n42_app =
  Eliom_registration.App (
  struct
    let application_name = "h42n42"
    let global_data_path = None
  end)

(* 라우트: GET /  (Path [] = 루트, unit = 쿼리 파라미터 없음) *)
let main_service =
  Eliom_service.create
    ~path:(Eliom_service.Path [])
    ~meth:(Eliom_service.Get Eliom_parameter.unit)
    ()

(* 핸들러: main_service에 HTML을 붙임.
   (fun () () -> ...) 첫 ()는 GET, 둘째 ()는 POST 파라미터.
   Lwt.return = 비동기 결과. Eliom_tools.D.html = html/head/body 뼈대.
   Html.D = 클라이언트가 Manip으로 고칠 수 있는 노드. css 경로는 static/ 기준. *)
let () =
  H42n42_app.register
    ~service:main_service
    (fun () () ->
       let counter = span [txt "0"] in
       let _ =
         [%client
           (Lwt.async (fun () ->
              let rec loop n =
                let%lwt () = Js_of_ocaml_lwt.Lwt_js.sleep 1. in
                Html.Manip.replaceChildren ~%counter
                  [txt (string_of_int n)];
                loop (n + 1)
              in
              loop 1)
            : unit)
         ]
       in
       (* 경기장(800x440) 안쪽 좌표. fst/snd = 튜플 1번째/2번째.
          Html.D div라서 ~%creet 로 브라우저에서 집을 수 있음. *)
       let start = (380, 190) in
       let creet =
         div
           (* ~a = HTML 속성. a_class → class="creet" (크기/색은 CSS).
              a_style → left/top (원의 왼쪽 위 모서리). [] = 자식 없음. *)
           ~a:[a_class ["creet"];
               a_style ("left: " ^ string_of_int (fst start) ^ "px; "
                        ^ "top: " ^ string_of_int (snd start) ^ "px;")]
           []
       in
       (* Creet 전용 Lwt. 카운터와 별 스레드. 0.05초마다 좌표만 바꾸고 벽은 아직 안 봄. *)
       let _ =
         [%client
           (Lwt.async (fun () ->
              let rec loop x y =
                let%lwt () = Js_of_ocaml_lwt.Lwt_js.sleep 0.05 in
                let x = x +. 2. in
                let y = y +. 1. in
                Html.Manip.SetCss.left ~%creet
                  (string_of_int (int_of_float x) ^ "px");
                Html.Manip.SetCss.top ~%creet
                  (string_of_int (int_of_float y) ^ "px");
                loop x y
              in
              loop 380. 190.)
            : unit)
         ]
       in
       Lwt.return
         (Eliom_tools.D.html
            ~title:"h42n42"
            ~css:[["css";"h42n42.css"]]
            Html.D.(body [
              h1 [txt "h42n42"];
              p [txt "Keep Creets away from the toxic river."];
              p [txt "Drag sick Creets to the hospital to heal them."];
              p [counter];
              (* 위→아래: 강 / 경기장 / 병원. creet는 arena 자식이라 left/top이 회색 영역 기준. *)
              div ~a:[a_class ["board"]] [
                div ~a:[a_class ["river"]] [txt "river"];
                div ~a:[a_class ["arena"]] [creet];
                div ~a:[a_class ["hospital"]] [txt "hospital"];
              ];
            ])))

(* 브라우에서만 실행. js_of_eliom이 JS로 컴파일하고, 출력은 서버가 아니라 콘솔로 감 *)
let%client _ =
  print_endline "hello from client"