(* .eliom: 한 파일에 서버(OCaml)와 클라이언트(JS) 코드를 같이 씀.
   [%%shared] 둘 다 / [%%server] 서버만 / [%%client] 브라우저만 *)

[%%shared
open Eliom_lib
open Eliom_content
open Html.D (* HTML을 OCaml 값으로 만드는 TyXML. D = DOM(고유 id). F는 일회용 *)
]

[%%client
(* 모든 Creet 의 좌표·병 여부를 한 리스트에. spawn_one 이 각자 자기 ref 를 넣음 *)
let flock = ref []

(* 전역 속력 배율. 모든 마리의 이동에 곱함. 1. 에서 시작해 점점 커짐 *)
let speed_mul = ref 1.

(* 건강이 0마리면 true. 오버레이를 한 번만 띄움 *)
let game_over = ref false

(* 브라우저에서 Creet 하나 만들고 Lwt 시작. 서버는 이걸 부르기만 함. *)
let spawn_one arena x y vx vy =
  (* let open M in = 이 블록 안에서만 M 의 이름(Dom, Js, Dom_html)을 씀 *)
  let open Js_of_ocaml in
  let creet =
    div
      (* ~a = HTML 속성. a_class → class="creet".
         ^ 는 문자열 이어붙이기. [] = 자식 없음. *)
      ~a:[a_class ["creet"];
          a_style ("left: " ^ string_of_int (int_of_float x) ^ "px; "
                   ^ "top: " ^ string_of_int (int_of_float y) ^ "px;")]
      []
  in
  Html.Manip.appendChild arena creet;
  (* ref : 상자. !x 읽기, x := v 쓰기. C 의 ! 부정과 다름.
     걷기 루프와 드래그가 같은 좌표를 나눠 가짐. *)
  let x = ref x in
  let y = ref y in
  let vx = ref vx in
  let vy = ref vy in
  let dragging = ref false in
  (* false = 건강, true = 병. 강(y <= 0)에 닿으면 true *)
  let sick = ref false in
  let size = ref 40. in
  let berserk = ref false in
  let mean = ref false in
  let alive = ref true in
  (* flock 에 이 마리의 상자를 넣음. 다른 마리가 거리 계산에 씀 *)
  flock := (x, y, sick, dragging, size) :: !flock;
  (* To_dom.of_div : 이 값이 div 일 때 HTMLElement. of_element 는 parentElement 가 없음 *)
  let creet_dom = Html.To_dom.of_div creet in
  let die () =
    if !alive then begin
      alive := false;
      (* List.filter p xs = p 가 참인 것만 남김. != 로 이 마리의 x ref 를 뺌 *)
      flock := List.filter (fun (ox, _, _, _, _) -> ox != x) !flock;
      Html.Manip.removeChild arena creet
    end
  in
  let rec evolve () =
    let%lwt () = Js_of_ocaml_lwt.Lwt_js.sleep 10. in
    if not !alive then Lwt.return ()
    else if !berserk then begin
      size := !size *. 1.1;
      Html.Manip.SetCss.width creet (string_of_int (int_of_float !size) ^ "px");
      Html.Manip.SetCss.height creet (string_of_int (int_of_float !size) ^ "px");
      (* 40 * 1.1^15 ≈ 167. 4배=160 이면 사망 *)
      if !size >= 160. then (die (); Lwt.return ()) else evolve ()
    end
    else if !mean then Lwt.return ()
    else if !sick then begin
      (* r < 0.1 Berserk, 0.1 <= r < 0.2 Mean, 그 외 일반 병. 둘 다 안 됨 *)
      let r = Random.float 1. in
      if r < 0.1 then begin
        berserk := true;
        Html.Manip.Class.remove creet "sick";
        Html.Manip.Class.add creet "berserk"
      end
      else if r < 0.2 then begin
        mean := true;
        size := 40. *. 0.85;
        Html.Manip.SetCss.width creet (string_of_int (int_of_float !size) ^ "px");
        Html.Manip.SetCss.height creet (string_of_int (int_of_float !size) ^ "px");
        Html.Manip.Class.remove creet "sick";
        Html.Manip.Class.add creet "mean";
        Lwt.async (fun () ->
          let%lwt () = Js_of_ocaml_lwt.Lwt_js.sleep 60. in
          die ();
          Lwt.return ())
      end;
      evolve ()
    end
    else Lwt.return ()
  in
  let contaminate () =
    if not !sick then begin
      sick := true;
      vx := !vx *. 0.85;
      vy := !vy *. 0.85;
      Html.Manip.Class.add creet "sick";
      Lwt.async (fun () -> evolve ())
    end
  in
  let heal () =
    (* Berserk / Mean 은 치료 불가 *)
    if !sick && not !berserk && not !mean then begin
      sick := false;
      vx := !vx /. 0.85;
      vy := !vy /. 0.85;
      Html.Manip.Class.remove creet "sick"
    end
  in
  (* 난수 시드. 없으면 새로고침마다 같은 수열 *)
  Random.self_init ();
  Lwt.async (fun () ->
    let rec loop steps =
      if not !alive then Lwt.return ()
      else begin
      let%lwt () = Js_of_ocaml_lwt.Lwt_js.sleep 0.05 in
      if !mean then begin
        (* List.fold_left : 리스트를 돌며 누적값 갱신. 가장 가까운 건강의 중심.
           == 는 같은 ref 인지. match 는 경우 나누기. None/Some = 값 없음/있음. *)
        let mx = !x +. !size /. 2. in
        let my = !y +. !size /. 2. in
        let nearest =
          List.fold_left
            (fun acc (ox, oy, osick, _, osize) ->
               if !osick || ox == x then acc
               else
                 let cx = !ox +. !osize /. 2. in
                 let cy = !oy +. !osize /. 2. in
                 let d = (mx -. cx) *. (mx -. cx) +. (my -. cy) *. (my -. cy) in
                 match acc with
                 | None -> Some (d, cx, cy)
                 | Some (best, _, _) ->
                     if d < best then Some (d, cx, cy) else acc)
            None !flock
        in
        match nearest with
        | None -> ()
        | Some (_, cx, cy) ->
            let dx = cx -. mx in
            let dy = cy -. my in
            let len = sqrt (dx *. dx +. dy *. dy) in
            if len > 0.001 then begin
              vx := 1.7 *. dx /. len;
              vy := 1.7 *. dy /. len
            end
      end;
      (* steps 가 0 이면 방향만 새로. Mean 은 추적만 함.
         Random.float a = 0. 이상 a 미만. Random.int n = 0..n-1. *)
      let steps, nvx, nvy =
        if !mean then (steps, !vx, !vy)
        else if steps <= 0 then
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
        x := !x +. !vx *. !speed_mul;
        y := !y +. !vy *. !speed_mul;
        let max_x = 800. -. !size in
        let max_y = 440. -. !size in
        let nvx, nx =
          if !x < 0. then (-. !vx, 0.)
          else if !x > max_x then (-. !vx, max_x)
          else (!vx, !x)
        in
        let nvy, ny =
          if !y < 0. then (-. !vy, 0.)
          else if !y > max_y then (-. !vy, max_y)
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
           중심 거리 <= r1+r2. 겹쳐 있는 동안 매 프레임 2%. *)
        if (not !sick) && (not !dragging) then
          List.iter
            (fun (ox, oy, osick, _, osize) ->
               if ox != x && !osick then
                 let dx = (!x +. !size /. 2.) -. (!ox +. !osize /. 2.) in
                 let dy = (!y +. !size /. 2.) -. (!oy +. !osize /. 2.) in
                 let r = !size /. 2. +. !osize /. 2. in
                 if dx *. dx +. dy *. dy <= r *. r
                    && Random.float 1. < 0.02
                 then contaminate ())
            !flock;
        Html.Manip.SetCss.left creet
          (string_of_int (int_of_float !x) ^ "px");
        Html.Manip.SetCss.top creet
          (string_of_int (int_of_float !y) ^ "px")
      end;
      loop steps
      end
    in
    loop 80);
  (* mousedowns : 누를 때마다 핸들러. 두 번째 인자는 "다음 클릭까지 취소"용 Lwt.
     move/up 은 document 에서 받음 = 원 밖으로 커서가 나가도 드래그 유지. *)
  Lwt.async (fun () ->
    Js_of_ocaml_lwt.Lwt_js_events.mousedowns creet_dom (fun ev _ ->
      if !berserk || !mean || not !alive then Lwt.return ()
      else begin
      dragging := true;
      Html.Manip.Class.add creet "dragging";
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
              clientX/Y 는 뷰포트 좌표. size/2 는 원 반지름.
              Js.Opt.get o f = JS null 이면 f ()
              :> 는 타입을 더 넓은 HTMLElement 로 보는 것 *)
           let parent =
             Js.Opt.get creet_dom##.offsetParent
               (fun () -> (creet_dom :> Dom_html.element Js.t))
           in
           let r = parent##getBoundingClientRect in
           (* Js.to_float : JS Number 를 OCaml float 로. ##. 필드는 number_t 인 경우가 많음 *)
           x := Js.to_float ev##.clientX -. Js.to_float r##.left -. !size /. 2.;
           y := Js.to_float ev##.clientY -. Js.to_float r##.top -. !size /. 2.;
           Html.Manip.SetCss.left creet
             (string_of_int (int_of_float !x) ^ "px");
           Html.Manip.SetCss.top creet
             (string_of_int (int_of_float !y) ^ "px");
           follow ());
          (let%lwt _ =
             Js_of_ocaml_lwt.Lwt_js_events.mouseup
               Dom_html.document
           in
           dragging := false;
           Html.Manip.Class.remove creet "dragging";
           (* 놓은 순간에만 치료. 걸어 y>=400 에 닿는 경로는 여기로 안 옴 *)
           if !sick && not !berserk && not !mean && !y >= 400. then heal ();
           Lwt.return ())
        ]
      in
      follow ()
      end));
  ()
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
       let arena = div ~a:[a_class ["arena"]] [] in
       let overlay = div ~a:[a_class ["overlay"]] [txt "GAME OVER"] in
       (* ignore : spawn_one 반환값 () 를 버림. [%client] 가 페이지 로드 때 spawn_one 실행 *)
       List.iter
         (fun (x, y, vx, vy) ->
            ignore
              ([%client (spawn_one ~%arena ~%x ~%y ~%vx ~%vy : unit)]))
         [
           (380., 190., 2., 1.);
           (80., 60., -2., 1.);
           (500., 40., 1., -2.);
           (200., 300., -1., -1.);
           (620., 180., 2., -1.);
           (40., 220., 1., 2.);
         ];
       (* Creet Lwt 와 별 타이머. 건강이 1마리 이상이면 5초마다 1마리.
          List.exists p xs = 하나라도 p 가 참이면 true *)
       let _ =
         [%client
           (Lwt.async (fun () ->
              let rec ramp () =
                let%lwt () = Js_of_ocaml_lwt.Lwt_js.sleep 8. in
                (* 8초마다 10%p. 약 80초면 2배, 이후 더 빨라짐 *)
                speed_mul := !speed_mul +. 0.1;
                ramp ()
              in
              ramp ());
            Lwt.async (fun () ->
              let rec breed () =
                let%lwt () = Js_of_ocaml_lwt.Lwt_js.sleep 5. in
                let any_healthy =
                  List.exists (fun (_, _, sick, _, _) -> not !sick) !flock
                in
                if any_healthy then begin
                  let angle = Random.float (2. *. 3.14159) in
                  spawn_one ~%arena
                    (Random.float 720.)
                    (40. +. Random.float 320.)
                    (2. *. cos angle)
                    (2. *. sin angle)
                end;
                breed ()
              in
              breed ());
            Lwt.async (fun () ->
              let rec watch () =
                let%lwt () = Js_of_ocaml_lwt.Lwt_js.sleep 0.2 in
                (* flock <> [] : 시작 직후 빈 리스트로 끝나지 않게.
                   not (List.exists ...) = 건강이 한 마리도 없음 *)
                if not !game_over
                   && !flock <> []
                   && not (List.exists (fun (_, _, sick, _, _) -> not !sick) !flock)
                then begin
                  game_over := true;
                  Html.Manip.Class.add ~%overlay "visible";
                  Lwt.return ()
                end
                else watch ()
              in
              watch ())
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
              (* 위→아래: 강 / 경기장 / 병원. Creet 은 클라이언트가 arena 에 append *)
              div ~a:[a_class ["board"]] [
                div ~a:[a_class ["river"]] [txt "river"];
                arena;
                div ~a:[a_class ["hospital"]] [txt "hospital"];
                overlay;
              ];
            ])))

(* 브라우에서만 실행. js_of_eliom이 JS로 컴파일하고, 출력은 서버가 아니라 콘솔로 감 *)
let%client _ =
  print_endline "hello from client"
