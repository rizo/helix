open Helix

exception Subscriber_raised

let report line =
  Jx.log line;
  match Stdweb.Dom.Document.get_element_by_id "root" with
  | Some root -> Html.mount root (Html.div [] [ Html.text line ])
  | None -> failwith "no #root"

let () =
  Jx.Obj.call2_unit Jx.global_this "addEventListener" Jx.Encoder.string Jx.Encoder.fun1
    "unhandledrejection" (fun ev ->
      if Jx.Obj.get ev "reason" Jx.Decoder.any == Subscriber_raised then
        report "PASS subscriber exception propagates")

let () =
  Http.get ~decode:Http.Decoder.text ~url:"data:text/plain,hello" ()
  |> Signal.sub (function
    | Some (Ok _) -> raise Subscriber_raised
    | _ -> report "FAIL subscriber exception was caught")
