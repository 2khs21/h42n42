(* .eliom: 한 파일에 서버(OCaml)와 클라이언트(JS) 코드를 같이 씀.
   [%%shared] 둘 다 / [%%server] 서버만 / [%%client] 브라우저만 *)

[%%shared
open Eliom_lib
open Eliom_content
open Html.D (* HTML을 OCaml 값으로 만드는 TyXML. D = DOM(고유 id). F는 일회용 *)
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
       (* let _ = 값을 안 씀. [%client] = 이 HTML을 보낼 때 브라우저에서 실행할 코드.
          Lwt.async = 루프를 백그라운드로 시작, 페이지 생성은 안 기다림.
          rec / let%lwt 문법은 아래 Creet loop 주석과 같음. *)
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
              a_style → left/top (원의 왼쪽 위 모서리). [] = 자식 없음.
              ^ 는 문자열 이어붙이기. *)
           ~a:[a_class ["creet"];
               a_style ("left: " ^ string_of_int (fst start) ^ "px; "
                        ^ "top: " ^ string_of_int (snd start) ^ "px;")]
           []
       in
       (* Creet 전용 Lwt. 카운터와 별 스레드.
          지름 40 → left 0~760, top 0~400. 강/병원은 아직 안 들어감. *)
       let _ =
         [%client
           (Lwt.async (fun () ->
              (* rec: 함수가 자기 자신을 다시 부를 수 있음. 없으면 loop 이름이 안 보임.
                 인자가 곧 상태. OCaml은 x := x+1 대신 다음 호출에 새 값을 넘김.
                 380. 처럼 점 = float. 2 는 int, 2. 는 float. +. -. 는 float 전용 연산. *)
              let rec loop x y vx vy =
                (* sleep 은 Lwt.t (나중에 끝나는 약속). Unix.sleep 처럼 탭을 안 멈춤.
                   let%lwt () = 약속이 끝날 때까지 이 함수만 양보. lwt_ppx 가 bind 로 바꿈.
                   0.05 = 0.05초. *)
                let%lwt () = Js_of_ocaml_lwt.Lwt_js.sleep 0.05 in
                let x = x +. vx in
                let y = y +. vy in
                (* let vx, x = ... 튜플 두 값을 한 번에 묶음.
                   if then else 도 값임 (문장이 아님). -. vx = float 부호 반전. *)
                let vx, x =
                  if x < 0. then (-. vx, 0.)
                  else if x > 760. then (-. vx, 760.)
                  else (vx, x)
                in
                let vy, y =
                  if y < 0. then (-. vy, 0.)
                  else if y > 400. then (-. vy, 400.)
                  else (vy, y)
                in
                (* ~%creet : 서버가 만든 DOM을 클라이언트로 주입 *)
                Html.Manip.SetCss.left ~%creet
                  (string_of_int (int_of_float x) ^ "px");
                Html.Manip.SetCss.top ~%creet
                  (string_of_int (int_of_float y) ^ "px");
                loop x y vx vy (* 재귀 = 다음 프레임. 맨 안쪽 식이 반환값 *)
              in
              loop 380. 190. 2. 1.) (* 첫 호출: 위치, 속도 *)
            : unit) (* : unit = [%client] 조각의 타입. 없으면 추론 실패할 수 있음 *)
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