module Monitor = struct
  exception Recoverable of exn

  let recoverable e = Recoverable e

  type t =
    { goto : exn -> unit;
      frames : (exn -> exn) list  (** Exception decorators, innermost first *)
    }

  (** The exception currently jumping to a root, if any. *)
  let escaping : exn option ref = Local_store.s_ref None

  (* When omnidirectionality is disabled, jobs just raise normally. *)
  let disabled = { goto = raise; frames = [] }

  let none = { goto = raise; frames = [] }

  let current_ref : t ref = Local_store.s_ref none

  let current () =
    let t = !current_ref in
    if not (Repr.phys_equal t none)
    then t
    else if not (Language_extension.is_enabled Omnidirectionality)
    then disabled
    else
      Misc.fatal_error
        "Typing_scheduler.Monitor.current: current only defined under a root"

  let with_current t body =
    let saved = !current_ref in
    current_ref := t;
    Misc.try_finally body ~always:(fun () -> current_ref := saved)

  let try_ body ~with_ =
    try
      if not (Language_extension.is_enabled Omnidirectionality)
      then body ()
      else
        let t = current () in
        with_current { t with frames = with_ :: t.frames } body
    with e -> (
      (* [with_ e] cannot match on the [Goto] exception.

         If [body ()] raises a [Recoverable e], then we raise [e] to match
         the existing [Typing_recovery.log_and_raise] behaviour. *)
      match with_ e with
      | Recoverable e | e -> raise e)

  let root body =
    if not (Language_extension.is_enabled Omnidirectionality)
    then body ()
    else
      let exception Goto of exn in
      let goto exn =
        let exn = Goto exn in
        escaping := Some exn;
        raise exn
      in
      try with_current { frames = []; goto } body
      with Goto exn ->
        escaping := None;
        raise exn

  let run_job t job =
    try with_current t job
    with exn -> (
      match !escaping with
      | Some exn' when exn == exn' ->
        raise exn (* an inner job's escape; ignore it *)
      | _ -> (
        match
          List.fold_left (fun exn decorate -> decorate exn) exn t.frames
        with
        | Recoverable _ -> ()
        | exn -> t.goto exn))
end

module Job = struct
  type t = unit -> unit

  let run t ~monitor ~guard =
    Misc.try_finally
      (fun () -> Monitor.run_job monitor t)
      ~always:(fun () -> Typing_guard.release guard)

  module With_context = struct
    type nonrec t =
      { job : t;
        monitor : Monitor.t;
        guard : Typing_guard.t;
        mutable skip : bool
      }

    let create job ~guard ~monitor =
      Typing_guard.acquire guard;
      { job; monitor; guard; skip = false }

    let run { monitor; job; skip; guard } =
      if not skip then run job ~monitor ~guard

    let undo t = t.skip <- true

    let drop t = if not t.skip then Typing_guard.release t.guard
  end
end

type t = { jobs : Job.With_context.t Queue.t }

module Change = struct
  (** To support backtracking in the scheduler, we need to backtrack on [add]
      and [take] operations:
      - For [add], we use a [skip] bit on jobs. The scheduler will clear up any
        skipped garbage jobs on [run]
      - For [take], we log the [job] taken from the scheduler.
      - For [clear], we log the jobs that were removed. *)
  type nonrec t =
    | Add of Job.With_context.t
    | Take of t * Job.With_context.t
    | Clear of t * Job.With_context.t Queue.t

  let undo = function
    | Add job -> Job.With_context.undo job
    | Take (t, job) ->
      (* [job]'s effects should be undone, thus requeuing is ok. *)
      Queue.add job t.jobs
    | Clear (t, jobs) ->
      Queue.transfer t.jobs jobs;
      Queue.transfer jobs t.jobs
end

include With_backtracking.Make (Change)

let create () = { jobs = Queue.create () }

let add ?(monitor = Monitor.current ()) ~guard t job =
  if not (Language_extension.is_enabled Omnidirectionality)
  then job ()
  else if
    Language_extension.(
      is_at_least Omnidirectionality Omnidirectionality.Scheduler_policy.Delayed)
  then (
    let job = Job.With_context.create job ~monitor ~guard in
    log (Add job);
    Queue.add job t.jobs)
  else (
    Typing_guard.acquire guard;
    Job.run job ~monitor ~guard)

let take t =
  let next_job = Queue.take t.jobs in
  (* Ignore skipped jobs *)
  if not next_job.skip then log (Take (t, next_job));
  next_job

let run t =
  while not (Queue.is_empty t.jobs) do
    let next_job = take t in
    Job.With_context.run next_job
  done

let clear t =
  if not (Queue.is_empty t.jobs)
  then (
    let jobs = Queue.create () in
    Queue.transfer t.jobs jobs;
    Queue.iter Job.With_context.drop jobs;
    log (Clear (t, jobs)))

let is_empty t = Queue.is_empty t.jobs
