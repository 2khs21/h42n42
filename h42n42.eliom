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
       (* spawn: div 하나 만들고 그 Creet만의 Lwt를 시작. 반환값은 그 div.
          x y vx vy 는 float. ~% 로 클라이언트 loop에 넘김. *)
       let spawn x y vx vy =
         let creet =
           div
             (* ~a = HTML 속성. a_class → class="creet".
                ^ 는 문자열 이어붙이기. [] = 자식 없음. *)
             ~a:[a_class ["creet"];
                 a_style ("left: " ^ string_of_int (int_of_float x) ^ "px; "
                          ^ "top: " ^ string_of_int (int_of_float y) ^ "px;")]
             []
         in
         let _ =
           [%client
             (Lwt.async (fun () ->
                (* 난수 시드. 없으면 새로고침마다 같은 수열 *)
                Random.self_init ();
                (* rec: 함수가 자기 자신을 다시 부를 수 있음. 없으면 loop 이름이 안 보임.
                   인자가 곧 상태. OCaml은 x := x+1 대신 다음 호출에 새 값을 넘김.
                   380. 처럼 점 = float. +. -. 는 float 전용 연산. *)
                let rec loop x y vx vy steps =
                  (* sleep 은 Lwt.t (나중에 끝나는 약속). Unix.sleep 처럼 탭을 안 멈춤.
                     let%lwt () = 약속이 끝날 때까지 이 함수만 양보. lwt_ppx 가 bind 로 바꿈. *)
                  let%lwt () = Js_of_ocaml_lwt.Lwt_js.sleep 0.05 in
                  (* steps 가 0 이면 방향만 새로. 속도 크기는 2. 로 유지.
                     Random.float a = 0. 이상 a 미만. Random.int n = 0 이상 n-1 이하.
                     2. *. 3.14159 ≈ 한 바퀴(라디안). cos/sin = 그 각도의 x/y.
                     80 + Random.int 40 → 80~119프레임 × 0.05초 ≈ 4~6초에 한 번. *)
                  let steps, vx, vy =
                    if steps <= 0 then
                      let angle = Random.float (2. *. 3.14159) in
                      (80 + Random.int 40, 2. *. cos angle, 2. *. sin angle)
                    else
                      (steps - 1, vx, vy)
                  in
                  let x = x +. vx in
                  let y = y +. vy in
                  (* let vx, x = 튜플 두 값을 한 번에 묶음.
                     if then else 도 값임. -. vx = float 부호 반전. *)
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
                  (* ~%creet : 이 spawn 이 만든 DOM만 주입. 마리마다 다른 값 *)
                  Html.Manip.SetCss.left ~%creet
                    (string_of_int (int_of_float x) ^ "px");
                  Html.Manip.SetCss.top ~%creet
                    (string_of_int (int_of_float y) ^ "px");
                  loop x y vx vy steps
                in
                (* ~%x : 서버의 spawn 인자를 클라이언트로. 마리마다 Lwt.async 가 따로 돔.
                   80 = 첫 방향 전환까지 대기 프레임 *)
                loop ~%x ~%y ~%vx ~%vy 80)
              : unit)
           ]
         in
         creet
       in
       (* List.map f list = 각 원소에 f를 적용한 새 리스트.
          fun (x, y, vx, vy) -> 튜플을 네 인자로 풀기.
          속도가 달라서 경로가 다름. 겹침 판정 없음 = 통과. *)
       let creets =
         List.map
           (fun (x, y, vx, vy) -> spawn x y vx vy)
           [
             (380., 190., 2., 1.);
             (80., 60., -2., 1.);
             (500., 40., 1., -2.);
             (200., 300., -1., -1.);
             (620., 180., 2., -1.);
             (40., 220., 1., 2.);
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
              (* 위→아래: 강 / 경기장 / 병원. creets 는 div 리스트 = arena 의 자식들 *)
              div ~a:[a_class ["board"]] [
                div ~a:[a_class ["river"]] [txt "river"];
                div ~a:[a_class ["arena"]] creets;
                div ~a:[a_class ["hospital"]] [txt "hospital"];
              ];
            ])))

(* 브라우에서만 실행. js_of_eliom이 JS로 컴파일하고, 출력은 서버가 아니라 콘솔로 감 *)
let%client _ =
  print_endline "hello from client"