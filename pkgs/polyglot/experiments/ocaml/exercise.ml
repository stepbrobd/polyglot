open Polyglot

let get = function
  | Ok x -> x
  | Error msg -> failwith msg
;;

let load path = Json.read path |> get |> Schema_json.decode |> get

let render doc expected =
  let text = Polyglot_native.Render.document (get doc) in
  if text <> expected then failwith (Printf.sprintf "Expected\n%s\nGot\n%s" expected text)
;;

let bind schema =
  let open Bind in
  let build = document schema in
  let options =
    Named.options
      [ Options.check_names `Response `Warn
      ; Options.server_id (Text_none_hostname.text "hostname")
      ; Options.forwarders [ Forwarder.server ~port:65535L "192.0.2.1" ]
      ]
  in
  let zone = Named.zone_primary "example.test" [ Zone_primary.check_names `Fail ] in
  render
    (build [ options; zone ])
    {|options {
check-names response warn;
server-id "hostname";
forwarders { 192.0.2.1 port 65535; };
};
zone "example.test" {
type primary;
check-names fail;
};|};
  let server = Forwarder.server ~port:65536L "192.0.2.1" in
  assert (Result.is_error (build [ Named.options [ Options.forwarders [ server ] ] ]));
  let inet address = Named.controls [ Named_controls.inet address [] ] in
  let cache size = Named.options [ Options.max_cache_size size ] in
  List.iter
    (fun entry -> assert (Result.is_error (build [ entry ])))
    [ inet (`Value "*"); cache (`Value "default") ];
  List.iter
    (fun entry -> assert (Result.is_ok (build [ entry ])))
    [ inet `Star; cache `Default; inet (`Value "192.0.2.1"); cache (`Value "1M") ]
;;

let bird two three =
  let open Bird3 in
  let build = document three in
  let base = Root.template_bgp "upstream" [ Bgp.local_as (`Number 64512L) ] in
  let transit =
    Root.protocol_bgp
      ~from:"upstream"
      "transit6"
      [ Bgp.neighbor ~address:"2001:db8::1" ~as_:(`Number 64513L) ()
      ; Bgp.hold_time (`Number 60L)
      ; Bgp.hold_time (`Symbol "session_hold")
      ; Bgp.ipv6 [ Bgp_channel.import `None; Bgp_channel.export `None ]
      ]
  in
  render
    (build [ Root.define "session_hold" 30L; base; transit ])
    {|define session_hold = 30;
template bgp upstream {
local as 64512;
}
protocol bgp transit6 from upstream {
neighbor 2001:db8::1 as 64513;
hold time 60;
hold time session_hold;
ipv6 {
import none;
export none;
};
}|};
  let router =
    Builder.Branch
      ( "rtrid"
      , [ Branch ("ROUTER ID idval ';'", [ Branch ("IP4", [ Leaf "192.0.2.10" ]) ]) ] )
  in
  render (Bird2.document two [ Bird2.Root.declarations router ]) "router id 192.0.2.10 ;";
  assert (Result.is_error (build [ Root.declarations (Branch ("rtrid", [])) ]));
  assert (Result.is_error (Bird2.document three []))
;;

let () =
  bind (load Sys.argv.(1));
  bird (load Sys.argv.(2)) (load Sys.argv.(3))
;;
