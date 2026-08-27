(* .eliom: 한 파일에 서버(OCaml)와 클라이언트(JS) 코드를 같이 씀.
   [%%shared] 둘 다 / [%%server] 서버만 / [%%client] 브라우저만 *)

[%%shared
open Eliom_lib
open Eliom_content
open Html.D (* HTML을 OCaml 값으로 만드는 TyXML. D = DOM(고유 id). F는 일회용 *)
]

[%%client
(* 모든 Creet 의 좌표·병 여부를 한 리스트에. spawn 이 각자 자기 ref 를 넣음 *)
let flock = ref []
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
             (* let open M in = 이 블록 안에서만 M 의 이름(Dom, Js, Dom_html)을 씀 *)
             (let open Js_of_ocaml in
              (* ref : 상자. !x 읽기, x := v 쓰기. C 의 ! 부정과 다름.
                 걷기 루프와 드래그가 같은 좌표를 나눠 가짐. *)
              let x = ref ~%x in
              let y = ref ~%y in
              let vx = ref ~%vx in
              let vy = ref ~%vy in
              let dragging = ref false in
              (* false = 건강, true = 병. 강(y <= 0)에 닿으면 true *)
              let sick = ref false in
              (* flock 에 이 마리의 상자를 넣음. 다른 마리가 거리 계산에 씀 *)
              flock := (x, y, sick, dragging) :: !flock;
              (* To_dom.of_div : 이 값이 div 일 때 HTMLElement. of_element 는 parentElement 가 없음 *)
              let creet_dom = Html.To_dom.of_div ~%creet in
              let contaminate () =
                if not !sick then begin
                  sick := true;
                  vx := !vx *. 0.85;
                  vy := !vy *. 0.85;
                  Html.Manip.Class.add ~%creet "sick"
                end
              in
              let heal () =
                if !sick then begin
                  sick := false;
                  (* 병일 때 0.85 배였으므로 되돌림. 다음 랜덤 방향은 speed 2. *)
                  vx := !vx /. 0.85;
                  vy := !vy /. 0.85;
                  Html.Manip.Class.remove ~%creet "sick"
                end
              in
              (* 난수 시드. 없으면 새로고침마다 같은 수열 *)
              Random.self_init ();
              Lwt.async (fun () ->
                let rec loop steps =
                  let%lwt () = Js_of_ocaml_lwt.Lwt_js.sleep 0.05 in
                  (* steps 가 0 이면 방향만 새로. 속도 크기 2.
                     Random.float a = 0. 이상 a 미만. Random.int n = 0..n-1.
                     2. *. 3.14159 ≈ 한 바퀴(라디안). cos/sin = 그 각도의 x/y. *)
                  let steps, nvx, nvy =
                    if steps <= 0 then
                      let angle = Random.float (2. *. 3.14159) in
                      let speed = if !sick then 1.7 else 2. in
                      (80 + Random.int 40, speed *. cos angle, speed *. sin angle)
                    else
                      (steps - 1, !vx, !vy)
                  in
                  vx := nvx;
                  vy := nvy;
                  (* not !dragging : 상자의 bool 을 읽고 부정. 드래그 중이면 물리 생략 *)
                  if not !dragging then begin
                    x := !x +. !vx;
                    y := !y +. !vy;
                    let nvx, nx =
                      if !x < 0. then (-. !vx, 0.)
                      else if !x > 760. then (-. !vx, 760.)
                      else (!vx, !x)
                    in
                    let nvy, ny =
                      if !y < 0. then (-. !vy, 0.)
                      else if !y > 400. then (-. !vy, 400.)
                      else (!vy, !y)
                    in
                    vx := nvx;
                    vy := nvy;
                    x := nx;
                    y := ny;
                    (* 드래그 중이면 오염 안 됨. 이미 병이면 한 번만.
                       y <= 0 : 경기장 윗변 = 강과 맞닿음 *)
                    if (not !sick) && !y <= 0. then contaminate ();
                    (* 건강이고, 안 잡힌 상태일 때만 전염을 받음.
                       중심 거리 <= 20+20. 겹쳐 있는 동안 매 프레임 2%.
                       Random.float 1. < 0.02 = 2%.
                       List.iter : 리스트 각 원소에 함수. != 는 물리 비교(같은 ref 인가). *)
                    if (not !sick) && (not !dragging) then
                      List.iter
                        (fun (ox, oy, osick, _) ->
                           if ox != x && !osick then
                             let dx = (!x +. 20.) -. (!ox +. 20.) in
                             let dy = (!y +. 20.) -. (!oy +. 20.) in
                             if dx *. dx +. dy *. dy <= 40. *. 40.
                                && Random.float 1. < 0.02
                             then contaminate ())
                        !flock;
                    Html.Manip.SetCss.left ~%creet
                      (string_of_int (int_of_float !x) ^ "px");
                    Html.Manip.SetCss.top ~%creet
                      (string_of_int (int_of_float !y) ^ "px")
                  end;
                  loop steps
                in
                loop 80);
              (* mousedowns : 누를 때마다 핸들러. 두 번째 인자는 "다음 클릭까지 취소"용 Lwt.
                 move/up 은 document 에서 받음 = 원 밖으로 커서가 나가도 드래그 유지. *)
              Lwt.async (fun () ->
                Js_of_ocaml_lwt.Lwt_js_events.mousedowns creet_dom (fun ev _ ->
                  dragging := true;
                  Html.Manip.Class.add ~%creet "dragging";
                  Dom.preventDefault ev;
                  let rec follow () =
                    (* Lwt.pick : 리스트 중 먼저 끝나는 것만 쓰고 나머지는 취소 *)
                    Lwt.pick [
                      (let%lwt ev =
                         Js_of_ocaml_lwt.Lwt_js_events.mousemove
                           Dom_html.document
                       in
                       (* offsetParent = position:relative 인 arena (CSS left/top 기준점).
                          getBoundingClientRect = 화면상 사각형.
                          clientX/Y 는 뷰포트 좌표. -20. 은 원 반지름.
                          Js.Opt.get o f = JS null 이면 f ()
                          :> 는 타입을 더 넓은 HTMLElement 로 보는 것 *)
                       let parent =
                         Js.Opt.get creet_dom##.offsetParent
                           (fun () -> (creet_dom :> Dom_html.element Js.t))
                       in
                       let r = parent##getBoundingClientRect in
                       (* Js.to_float : JS Number 를 OCaml float 로. ##. 필드는 number_t 인 경우가 많음 *)
                       x := Js.to_float ev##.clientX -. Js.to_float r##.left -. 20.;
                       y := Js.to_float ev##.clientY -. Js.to_float r##.top -. 20.;
                       Html.Manip.SetCss.left ~%creet
                         (string_of_int (int_of_float !x) ^ "px");
                       Html.Manip.SetCss.top ~%creet
                         (string_of_int (int_of_float !y) ^ "px");
                       follow ());
                      (let%lwt _ =
                         Js_of_ocaml_lwt.Lwt_js_events.mouseup
                           Dom_html.document
                       in
                       dragging := false;
                       Html.Manip.Class.remove ~%creet "dragging";
                       (* 놓은 순간에만 치료. 걸어 y>=400 에 닿는 경로는 여기로 안 옴 *)
                       if !sick && !y >= 400. then heal ();
                       Lwt.return ())
                    ]
                  in
                  follow ()));
              ()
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
