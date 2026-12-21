type t = {
  mutable jobs : int;
  priority : string -> int;
  run : string -> unit Lwt.t;
  queue : (string, int) Hashtbl.t;  (* key -> submission number *)
  running : (string, unit) Hashtbl.t;
  rerun : (string, unit) Hashtbl.t;  (* submitted while running *)
  mutable counter : int;
  mutable on_change : unit -> unit;
}

let create ~jobs ~priority ~run = {
  jobs = max 1 jobs; priority; run;
  queue = Hashtbl.create 64;
  running = Hashtbl.create 8;
  rerun = Hashtbl.create 8;
  counter = 0;
  on_change = ignore;
}

let mem t key = Hashtbl.mem t.queue key || Hashtbl.mem t.running key
let queued t = Hashtbl.length t.queue
let running t = Hashtbl.length t.running
let on_change t f = t.on_change <- f

let enqueue t key =
  if not (Hashtbl.mem t.queue key) then (
    t.counter <- t.counter + 1;
    Hashtbl.replace t.queue key t.counter)

let pick t =
  Hashtbl.fold (fun key n best ->
    let p = t.priority key in
    match best with
    | Some (_, p', n') when (p', n') <= (p, n) -> best
    | _ -> Some (key, p, n)) t.queue None

let rec pump t =
  if Hashtbl.length t.running < t.jobs then
    match pick t with
    | None -> ()
    | Some (key, _, _) ->
      Hashtbl.remove t.queue key;
      Hashtbl.replace t.running key ();
      Lwt.async (fun () ->
        (* Yield first: even a job that does not block finishes in a later turn of the
           event loop, so that the server keeps answering requests and [pump] does not
           recurse. *)
        Lwt.finalize
          (fun () ->
            Lwt.catch (fun () -> Lwt.bind (Lwt.pause ()) (fun () -> t.run key))
              (fun e -> Log.error "job %s: %s" key (Printexc.to_string e); Lwt.return_unit))
          (fun () ->
            Hashtbl.remove t.running key;
            if Hashtbl.mem t.rerun key then (Hashtbl.remove t.rerun key; enqueue t key);
            pump t;
            t.on_change ();
            Lwt.return_unit));
      pump t

let set_jobs t n = t.jobs <- max 1 n; pump t

let submit t key =
  if Hashtbl.mem t.running key then Hashtbl.replace t.rerun key ()
  else enqueue t key;
  pump t;
  t.on_change ()
