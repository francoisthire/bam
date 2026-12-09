open Tezt_bam

let () =
  Pbt.register ~__FILE__ ~title:"Capture output during a property test"
    ~tags:["capture"] ~minimum_number_of_samples:1 ~stop_after:(`Count 1)
    ~gen:(Std.int ())
    ~property:(fun _ -> Ok ())
    ()

let () =
  Test.register ~__FILE__ ~title:"Standard streams are inherited after capture"
    ~tags:["capture"]
  @@ fun () ->
  (* The shell must be able to duplicate both inherited descriptors. *)
  let status = Sys.command ": 3>&1 4>&2" in
  if status <> 0 then
    Test.fail "Could not inherit stdout and stderr (exit %d)" status ;
  Lwt.return_unit

let () = Test.run ()
