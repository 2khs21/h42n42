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
   Lwt.return = 비동기 결과. Eliom_tools.F.html = html/head/body 뼈대.
   Html.F = Functional(정적 HTML). css 경로는 static/ 기준. *)
let () =
  H42n42_app.register
    ~service:main_service
    (fun () () ->
       Lwt.return
         (Eliom_tools.F.html
            ~title:"h42n42"
            ~css:[["css";"h42n42.css"]]
            Html.F.(body [
              h1 [txt "h42n42"];
              p [txt "Keep Creets away from the toxic river."];
              p [txt "Drag sick Creets to the hospital to heal them."];
            ])))

(* 브라우에서만 실행. js_of_eliom이 JS로 컴파일하고, 출력은 서버가 아니라 콘솔로 감 *)
let%client _ =
  print_endline "hello from client"