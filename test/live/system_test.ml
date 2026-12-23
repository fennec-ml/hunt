open Hunt.System

(* a container may have no init to collect it: then a killed orphan stays in the table, a zombie *)
let zombie pid =
  match In_channel.with_open_bin (Printf.sprintf "/proc/%d/stat" pid) In_channel.input_all with
  | stat -> contains stat ") Z"
  | exception Sys_error _ -> false

let lives pid = match Unix.kill pid 0 with () -> not (zombie pid) | exception Unix.Unix_error _ -> false

(* and whether anybody does whom a program started, by its pid *)
let group_lives pid =
  let one p =
    match In_channel.with_open_bin (Printf.sprintf "/proc/%s/stat" p) In_channel.input_all with
    | stat -> Scanf.sscanf (String.sub stat (String.rindex stat ')') 40) ") %c %d %d" (fun state _ group -> group = pid && state <> 'Z')
    | exception Sys_error _ -> false
  in
  match Unix.kill (-pid) 0 with
  | () -> (not (Sys.file_exists "/proc/self/stat")) || Array.exists one (Sys.readdir "/proc")
  | exception Unix.Unix_error _ -> false

let%system "a command: its output and how it ended" = fun sb ->
  check "output" (succeed sb [ "sh"; "-c"; "echo out; echo err >&2" ] = "out\nerr\n");
  check "status" ((run_cmd sb [ "sh"; "-c"; "exit 3" ]).status = Unix.WEXITED 3);
  check "environment" (succeed sb ~env:[ ("DEN", "sand") ] [ "sh"; "-c"; "echo $DEN" ] = "sand\n");
  check "a failure names the command and its end"
    (match succeed sb [ "sh"; "-c"; "echo why; exit 1" ] with _ -> false | exception Failure m -> contains m "exit code 1");
  check "no such program" (match run_cmd sb [ "no-such-program" ] with _ -> false | exception Failure m -> contains m "no-such-program")

let%system "what a program reads, and where its complaints go" = fun sb ->
  check "text" (succeed sb ~stdin:"b\na\n" [ "sort" ] = "a\nb\n");
  check "nothing" (succeed sb [ "cat" ] = "");
  check "stdout alone" (succeed sb ~stderr:"err.txt" [ "sh"; "-c"; "echo out; echo err >&2" ] = "out\n" && read sb "err.txt" = "err\n");
  check "a refusal" (refuse sb ~code:3 [ "sh"; "-c"; "echo no; exit 3" ] = "no\n");
  check "that did not come" (match refuse sb [ "true" ] with _ -> false | exception Failure m -> contains m "expected a failure")

let%system "a conversation" = fun sb ->
  let cat = spawn sb ~input:Pipe [ "cat" ] in
  send cat "one\n";
  wait_output cat "one";
  close_input cat;
  check "it ends with its input" (wait_exit cat () = Unix.WEXITED 0);
  let ask = "if [ -t 0 ] && [ -t 1 ]; then printf 'Name? '; read n; echo \"Hello, $n\"; else echo 'not a terminal'; fi" in
  check "a pipe" (contains (succeed sb [ "sh"; "-c"; ask ]) "not a terminal");
  let p = spawn sb ~input:Terminal [ "sh"; "-c"; ask ] in
  wait_output p "Name? ";
  send p "Ada\n";
  wait_output p "Hello, Ada\n";
  let p = spawn sb ~input:Terminal [ "cat" ] in
  close_input p;
  check "and Control-D" (wait_exit p () = Unix.WEXITED 0)

let%system "a program that reads late holds up nobody" = fun sb ->
  let late = spawn sb ~input:Pipe [ "sh"; "-c"; "until [ -f go ]; do sleep 0.01; done; wc -c" ] in
  Eio.Fiber.both
    (fun () -> send late (String.make 200_000 'x'); close_input late) (* more than a pipe holds *)
    (fun () -> write sb "go" (succeed sb [ "echo"; "now" ]));
  check "all of it" (wait_exit late () = Unix.WEXITED 0 && String.trim (output late) = "200000")

let%system "how long it takes" = fun sb -> check "quick" (median_ms ~runs:3 (fun () -> succeed sb [ "true" ]) < 2000.)

let%system "files" = fun sb ->
  copy sb "app" "copied";
  check "copied, and still a program" (exists sb "copied/server.exe" && Unix.access (Filename.concat (dir sb) "copied/server.exe") [ Unix.X_OK ] = ());
  write sb "a/b/c.txt" "one";
  with_edit sb "a/b/c.txt" String.uppercase_ascii (fun () -> check "edited" (read sb "a/b/c.txt" = "ONE"));
  check "put back" (read sb "a/b/c.txt" = "one");
  rm sb "a";
  check "gone" (not (exists sb "a/b/c.txt"))

let%system "a program that runs" = fun sb ->
  let p = spawn sb [ "sh"; "-c"; "echo up; while true; do sleep 1; done" ] in
  wait_output p "up";
  check "alive" (alive p);
  check "a wait that runs out" (match wait_output p ~timeout:0.1 "never" with () -> false | exception Timeout m -> contains m "never");
  stop p;
  check "ended" (not (alive p))

let%system "what it started ends with it" = fun sb ->
  let p = spawn sb [ "sh"; "-c"; "sleep 300 & echo $! > child; echo up; wait" ] in
  wait_output p "up";
  let child = int_of_string (String.trim (read sb "child")) in
  check "alive" (lives child);
  stop p;
  wait_until ~timeout:2. (fun () -> not (lives child))

(* five times, for that takes a moment to hit *)
let%system "and what is just being started" = fun sb ->
  let starts = "echo $$; (i=0; while [ $i != 20 ]; do sleep 300 & i=$((i+1)); done) &" in
  for _ = 1 to 5 do
    let pid = int_of_string (String.trim (succeed sb [ "sh"; "-c"; starts ])) in
    wait_until ~timeout:2. (fun () -> not (group_lives pid))
  done

let%system "a server's life" = fun sb ->
  let port = free_port sb in
  let server = spawn sb [ "app/server.exe"; string_of_int port ] in
  wait_ready server ~port ();
  let r = request port "/json" in
  check "answers" (r.status = 200 && json_field r "items.0.name" = Some "pear");
  signal server Sys.sigkill;
  check "killed" (wait_exit server () = Unix.WSIGNALED Sys.sigkill);
  wait_until (fun () -> not (port_open port))

let%system "a server that dies is not waited for" = fun sb ->
  let port = free_port sb in
  let p = spawn sb [ "sh"; "-c"; "echo cannot open the database; exit 2" ] in
  check "says why" (match wait_ready p ~port () with () -> false | exception e -> contains (Printexc.to_string e) "cannot open the database")

let%system_manual "runs only when asked" = fun _ -> failwith "nobody asked"

(* a port that another program takes at the last moment *)
let () =
  let others = ref [] in
  let app =
    Hunt.App.command (fun port ->
        if List.length !others < 2 then begin
          let socket = Unix.socket ~cloexec:true PF_INET SOCK_STREAM 0 in
          Unix.bind socket (ADDR_INET (Unix.inet_addr_loopback, port));
          others := socket :: !others
        end;
        [ "app/server.exe"; string_of_int port ])
  in
  Hunt.Http.(suite "an app whose port was taken" ~app (fun () ->
      get "/" ~expect:[ status 200 ];
      List.iter Unix.close !others;
      Hunt_unit.check_eq "tries" ~expected:3 ~got:(List.length !others + 1)))
