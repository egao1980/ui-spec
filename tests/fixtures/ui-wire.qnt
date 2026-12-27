module UiWire {
  const maxEvents: int
  const inOrder: List[int]
  const maxCommit: int
  const maxRun: int
  const history: int
  type Link = Away | Connecting | Connected | Detached
  type Tag = Hello | Events | Ack | Resync | Welcome | Tree | Ops | Results
  type Status = Unused | Waiting | Sent | Answered
  type Verdict = NoVerdict | Applied | RefusedGone | RefusedStale | RefusedAcked | LocalGone
  type Fault = None | WatermarkIgnored | ForgetsUnacked | ReplaysToNewRun | SeenEarly | OutboxDropped | GapApplied | AsksAgain | SecretTold | CountsFromHanded
  type Event = { id: int, made: int, aimed: int }
  type Answer = { id: int, verdict: Verdict }
  type Message = { tag: Tag, ofRun: int, commit: int, from: int, seen: int, title: int, node: int, events: List[Event], answers: List[Answer] }
  type Prefix = { kept: List[Message], left: int }
  type RunSide = { known: bool, link: Link, acked: int, ackedCommit: int, handed: int, judgedTo: int, memory: (int -> Verdict), times: (int -> int), out: List[Message], answers: List[Answer] }
  type ViewSide = { link: Link, ofRun: int, commit: int, title: int, node: int, synced: bool, asked: bool, moved: bool, news: bool, early: bool, status: (int -> Status), verdict: (int -> Verdict), made: (int -> int), aimed: (int -> int), out: List[Message] }
  var runId: int
  var commit: int
  var title: int
  var node: int
  var births: int
  var titleAt: int
  var nodeAt: int
  var secrets: int
  var known: bool
  var link: Link
  var acked: int
  var ackedCommit: int
  var judgedTo: int
  var handed: int
  var memory: (int -> Verdict)
  var toRun: List[Message]
  var toView: List[Message]
  var viewLink: Link
  var viewRun: int
  var viewCommit: int
  var viewTitle: int
  var viewNode: int
  var synced: bool
  var asked: bool
  var moved: bool
  var status: (int -> Status)
  var verdict: (int -> Verdict)
  var made: (int -> int)
  var aimed: (int -> int)
  var answers: List[Answer]
  var leaked: bool
  var times: (int -> int)
  var firstHere: Set[int]
  var early: bool
  var lost: int
  var fault: Fault
  val ids = 1.to(maxEvents)
  val blank = { tag: Ack, ofRun: 0, commit: 0, from: 0, seen: 0, title: 0, node: -1, events: [], answers: [] }
  def allSent(m: (int -> Status)): Set[int] = ids.filter((i => (m.get(i) == Sent)))
  def allWaiting(m: (int -> Status)): Set[int] = ids.filter((i => (m.get(i) == Waiting)))
  /// Rule 9: the highest id N such that the view holds a result for every id up to N.
  def settled(m: (int -> Status)): int = ids.filter((i => 1.to(i).forall((j => (m.get(j) == Answered))))).size()
  /// What UI-RESYNC answers from commit C: the ops while the run keeps every commit after it, else the tree (also from 0).
  def frameFrom(c: int, seen: int): Message = (if (((c > 0) and (c >= (commit - history)))) { tag: Ops, ofRun: 0, commit: commit, from: c, seen: seen, title: (if ((titleAt > c)) title else 0), node: (if ((nodeAt > c)) node else -1), events: [], answers: [] } else { tag: Tree, ofRun: 0, commit: commit, from: 0, seen: seen, title: title, node: node, events: [], answers: [] })
  /// One event: the watermark first, then what the run remembers, then the event rules (:gone at 10, :stale at 20).
  def judged(r: RunSide, e: Event): Verdict = (if (((e.id <= r.acked) and (fault != WatermarkIgnored))) RefusedAcked else (if ((r.memory.get(e.id) != NoVerdict)) r.memory.get(e.id) else (if (((node == 0) or (e.aimed != node))) RefusedGone else (if (((e.made > 0) and (e.made < (commit - history)))) RefusedStale else Applied))))
  def deliver(r: RunSide, e: Event): RunSide = {
    val v = judged(r, e)
    {
      val fresh = ((v != RefusedAcked) and (r.memory.get(e.id) == NoVerdict))
      r.with("answers", r.answers.append({ id: e.id, verdict: v })).with("memory", (if (fresh) r.memory.put(e.id, v) else r.memory)).with("times", (if ((fresh and (v == Applied))) r.times.put(e.id, (r.times.get(e.id) + 1)) else r.times)).with("judgedTo", (if ((fresh and (e.id > r.judgedTo))) e.id else r.judgedTo))
    }
  }
  def sayToView(r: RunSide, m: Message): RunSide = r.with("out", r.out.append(m))
  /// The run end handles one message.
  def take(r: RunSide, m: Message): RunSide = match m.tag {
    | Hello => {
      val back = (r.known and ((m.ofRun == 0) or (m.ofRun == runId)))
      {
        val base = (if (not(back)) 0 else (if ((m.commit != 0)) m.commit else (if (((r.ackedCommit == 0) and (fault == CountsFromHanded))) r.handed else r.ackedCommit)))
        val memoryNow = (if (back) r.memory else ids.mapBy((i => NoVerdict)))
        val ackedNow = (if (back) r.acked else 0)
        val judgedNow = (if (back) r.judgedTo else 0)
        { known: true, link: Connected, acked: ackedNow, ackedCommit: (if (back) r.ackedCommit else 0), handed: commit, judgedTo: judgedNow, memory: memoryNow, times: r.times, out: r.out.append(blank.with("tag", Welcome).with("ofRun", runId)).append(frameFrom(base, judgedNow)), answers: r.answers }
      }
    }
    | Events => {
      val after = m.events.foldl(r.with("answers", []), ((acc, e) => deliver(acc, e)))
      sayToView(after, blank.with("tag", Results).with("answers", after.answers)).with("answers", after.answers.foldl(r.answers, ((l, a) => l.append(a))))
    }
    | Ack => r.with("acked", (if ((m.seen > r.acked)) m.seen else r.acked)).with("ackedCommit", (if ((m.commit > r.ackedCommit)) m.commit else r.ackedCommit))
    | Resync => sayToView(r, frameFrom(m.commit, r.judgedTo))
    | _ => r
  }
  /// A result is taken once.
  def answerEvent(w: ViewSide, i: int, v: Verdict): ViewSide = (if ((w.status.get(i) == Sent)) w.with("status", w.status.put(i, Answered)).with("verdict", w.verdict.put(i, v)).with("news", true) else w)
  /// Rule 7: the tree of a new run is here. What was sent is gone with the old run; what waits goes to the button of the new tree, with no commit, or is gone.
  def addressAgain(w: ViewSide): ViewSide = (if (not(w.moved)) w else {
    val there = (w.node != 0)
    {
      val gone = ids.filter((i => (((w.status.get(i) == Sent) and (fault != ReplaysToNewRun)) or ((w.status.get(i) == Waiting) and not(there) and (fault != OutboxDropped)))))
      { link: w.link, ofRun: w.ofRun, commit: w.commit, title: w.title, node: w.node, synced: w.synced, asked: w.asked, moved: (fault == OutboxDropped), news: w.news, early: w.early, status: ids.mapBy((i => (if (i.in(gone)) Answered else w.status.get(i)))), verdict: ids.mapBy((i => (if (i.in(gone)) LocalGone else w.verdict.get(i)))), made: ids.mapBy((i => (if (((w.status.get(i) == Answered) or i.in(gone))) w.made.get(i) else 0))), aimed: ids.mapBy((i => (if (((w.status.get(i) == Answered) or i.in(gone))) w.aimed.get(i) else w.node))), out: w.out }
    }
  })
  def eventsIn(w: ViewSide, which: Set[int]): List[Event] = inOrder.foldl([], ((l, i) => (if (i.in(which)) l.append({ id: i, made: w.made.get(i), aimed: w.aimed.get(i) }) else l)))
  /// Rule 6: on the first frame of a channel, the events with no result under their ids, then the outbox.
  def replayOutbox(w: ViewSide): ViewSide = (if (w.synced) w else {
    val sent = allSent(w.status)
    val waiting = allWaiting(w.status)
    {
      val events = eventsIn(w, (if ((fault == OutboxDropped)) (if (w.moved) Set() else waiting) else waiting)).foldl(eventsIn(w, sent), ((l, e) => l.append(e)))
      w.with("synced", true).with("status", ids.mapBy((i => (if (i.in(waiting)) Sent else w.status.get(i))))).with("out", (if ((events.length() == 0)) w.out else w.out.append(blank.with("tag", Events).with("events", events))))
    }
  })
  /// The frame fits: the view has its commit from now on.
  def show(w: ViewSide, m: Message): ViewSide = {
    val shown = { link: w.link, ofRun: w.ofRun, commit: m.commit, title: (if ((m.title == 0)) w.title else m.title), node: (if ((m.node == -1)) w.node else m.node), synced: w.synced, asked: false, moved: w.moved, news: true, early: (w.early or firstHere.exists((i => ((i <= m.seen) and (w.status.get(i) == Sent))))), status: w.status, verdict: w.verdict, made: w.made, aimed: w.aimed, out: w.out }
    (if ((fault == OutboxDropped)) replayOutbox(addressAgain(shown)).with("moved", false) else replayOutbox(addressAgain(shown)))
  }
  /// The view handles one message (rules 1, 6 and 7).
  def hear(w: ViewSide, m: Message): ViewSide = match m.tag {
    | Welcome => {
      val other = ((w.ofRun != 0) and (w.ofRun != m.ofRun))
      w.with("link", Connected).with("ofRun", m.ofRun).with("moved", (other or w.moved)).with("commit", (if (other) 0 else w.commit))
    }
    | Tree => show(w, m)
    | Ops => (if ((((w.commit != 0) and (m.from == w.commit)) or (fault == GapApplied))) show(w, m) else (if (((w.commit != 0) and (m.commit <= w.commit))) w else (if ((w.asked and (fault != AsksAgain))) w else w.with("asked", true).with("out", w.out.append(blank.with("tag", Resync).with("commit", w.commit))))))
    | Results => m.answers.foldl(w, ((acc, a) => answerEvent(acc, a.id, a.verdict)))
    | _ => w
  }
  /// Rule 9: one ack after what was handled together.
  def acknowledge(w: ViewSide): ViewSide = (if (w.news) w.with("out", w.out.append(blank.with("tag", Ack).with("commit", w.commit).with("seen", settled(w.status)))) else w)
  /// The highest event id on its way to the run.
  def inFlight(): int = allSent(status).fold(0, ((acc, i) => (if ((i > acc)) i else acc)))
  /// The frame of the commit being made; the link is connected.
  def commitFrame(newTitle: int, newNode: int): List[Message] = (if ((link == Connected)) toView.append({ tag: Ops, ofRun: 0, commit: (commit + 1), from: commit, seen: (if (((fault == SeenEarly) and (inFlight > acked))) inFlight else judgedTo), title: newTitle, node: newNode, events: [], answers: [] }) else toView)
  action init = all {
    runId' = 1,
    commit' = 1,
    title' = 1,
    node' = 1,
    births' = 1,
    titleAt' = 1,
    nodeAt' = 1,
    secrets' = 0,
    known' = false,
    link' = Detached,
    acked' = 0,
    ackedCommit' = 0,
    handed' = 0,
    judgedTo' = 0,
    memory' = 1.to(maxEvents).mapBy((i => NoVerdict)),
    toRun' = [],
    toView' = [],
    viewLink' = Away,
    viewRun' = 0,
    viewCommit' = 0,
    viewTitle' = 0,
    viewNode' = 0,
    synced' = false,
    asked' = false,
    moved' = false,
    status' = 1.to(maxEvents).mapBy((i => Unused)),
    verdict' = 1.to(maxEvents).mapBy((i => NoVerdict)),
    made' = 1.to(maxEvents).mapBy((i => 0)),
    aimed' = 1.to(maxEvents).mapBy((i => 0)),
    answers' = [],
    leaked' = false,
    times' = 1.to(maxEvents).mapBy((i => 0)),
    firstHere' = Set(),
    early' = false,
    lost' = 0,
    fault' = None,
  }
  def allButLast(l: List[Message]): List[Message] = l.foldl({ kept: [], left: (l.length() - 1) }, ((acc, m) => (if ((acc.left == 0)) acc else { kept: acc.kept.append(m), left: (acc.left - 1) }))).kept
  /// The view says hello on a new channel, with its commit and the run it knows (rule 5).
  action connect = all {
    (viewLink == Away),
    viewLink' = Connecting,
    synced' = false,
    asked' = false,
    lost' = 0,
    firstHere' = Set(),
    toRun' = toRun.append(blank.with("tag", Hello).with("ofRun", viewRun).with("commit", viewCommit)),
    answers' = [],
    runId' = runId,
    commit' = commit,
    title' = title,
    node' = node,
    births' = births,
    titleAt' = titleAt,
    nodeAt' = nodeAt,
    secrets' = secrets,
    known' = known,
    link' = link,
    acked' = acked,
    ackedCommit' = ackedCommit,
    judgedTo' = judgedTo,
    handed' = handed,
    memory' = memory,
    toView' = toView,
    viewRun' = viewRun,
    viewCommit' = viewCommit,
    viewTitle' = viewTitle,
    viewNode' = viewNode,
    moved' = moved,
    status' = status,
    verdict' = verdict,
    made' = made,
    aimed' = aimed,
    leaked' = leaked,
    times' = times,
    early' = early,
    fault' = fault,
  }
  /// The channel breaks; what is in flight is lost.
  action cut = all {
    (viewLink != Away),
    viewLink' = Away,
    synced' = false,
    asked' = false,
    lost' = 0,
    firstHere' = Set(),
    link' = (if ((link == Connected)) Away else link),
    toRun' = [],
    toView' = [],
    answers' = [],
    runId' = runId,
    commit' = commit,
    title' = title,
    node' = node,
    births' = births,
    titleAt' = titleAt,
    nodeAt' = nodeAt,
    secrets' = secrets,
    known' = known,
    acked' = acked,
    ackedCommit' = ackedCommit,
    judgedTo' = judgedTo,
    handed' = handed,
    memory' = memory,
    viewRun' = viewRun,
    viewCommit' = viewCommit,
    viewTitle' = viewTitle,
    viewNode' = viewNode,
    moved' = moved,
    status' = status,
    verdict' = verdict,
    made' = made,
    aimed' = aimed,
    leaked' = leaked,
    times' = times,
    early' = early,
    fault' = fault,
  }
  /// The newest message to the view is a frame, and it is lost.
  action loseFrame = all {
    (toView.length() > 0),
    toView.nth((toView.length() - 1)).tag.in(Set(Tree, Ops)),
    lost' = toView.nth((toView.length() - 1)).commit,
    toView' = allButLast(toView),
    answers' = [],
    runId' = runId,
    commit' = commit,
    title' = title,
    node' = node,
    births' = births,
    titleAt' = titleAt,
    nodeAt' = nodeAt,
    secrets' = secrets,
    known' = known,
    link' = link,
    acked' = acked,
    ackedCommit' = ackedCommit,
    judgedTo' = judgedTo,
    handed' = handed,
    memory' = memory,
    toRun' = toRun,
    viewLink' = viewLink,
    viewRun' = viewRun,
    viewCommit' = viewCommit,
    viewTitle' = viewTitle,
    viewNode' = viewNode,
    synced' = synced,
    asked' = asked,
    moved' = moved,
    status' = status,
    verdict' = verdict,
    made' = made,
    aimed' = aimed,
    leaked' = leaked,
    times' = times,
    firstHere' = firstHere,
    early' = early,
    fault' = fault,
  }
  /// The run end handles all that waits for it.
  action pumpRun = all {
    (toRun.length() > 0),
    {
      val r = toRun.foldl({ known: known, link: link, acked: acked, ackedCommit: ackedCommit, handed: handed, judgedTo: judgedTo, memory: memory, times: times, out: toView, answers: [] }, ((acc, m) => take(acc, m)))
      all {
        known' = r.known,
        link' = r.link,
        acked' = r.acked,
        ackedCommit' = r.ackedCommit,
        handed' = r.handed,
        judgedTo' = r.judgedTo,
        memory' = r.memory,
        times' = r.times,
        toRun' = [],
        toView' = r.out,
        answers' = r.answers,
      }
    },
    runId' = runId,
    commit' = commit,
    title' = title,
    node' = node,
    births' = births,
    titleAt' = titleAt,
    nodeAt' = nodeAt,
    secrets' = secrets,
    viewLink' = viewLink,
    viewRun' = viewRun,
    viewCommit' = viewCommit,
    viewTitle' = viewTitle,
    viewNode' = viewNode,
    synced' = synced,
    asked' = asked,
    moved' = moved,
    status' = status,
    verdict' = verdict,
    made' = made,
    aimed' = aimed,
    leaked' = leaked,
    firstHere' = firstHere,
    early' = early,
    lost' = lost,
    fault' = fault,
  }
  /// The view handles all that waits for it, and acknowledges once.
  action pumpView = all {
    (toView.length() > 0),
    {
      val w = acknowledge(toView.foldl({ link: viewLink, ofRun: viewRun, commit: viewCommit, title: viewTitle, node: viewNode, synced: synced, asked: asked, moved: moved, news: false, early: early, status: status, verdict: verdict, made: made, aimed: aimed, out: toRun }, ((acc, m) => hear(acc, m))))
      all {
        viewLink' = w.link,
        viewRun' = w.ofRun,
        viewCommit' = w.commit,
        viewTitle' = w.title,
        viewNode' = w.node,
        synced' = w.synced,
        asked' = w.asked,
        moved' = w.moved,
        early' = w.early,
        status' = w.status,
        verdict' = w.verdict,
        made' = w.made,
        aimed' = w.aimed,
        toRun' = w.out,
        toView' = [],
        answers' = [],
      }
    },
    runId' = runId,
    commit' = commit,
    title' = title,
    node' = node,
    births' = births,
    titleAt' = titleAt,
    nodeAt' = nodeAt,
    secrets' = secrets,
    known' = known,
    link' = link,
    acked' = acked,
    ackedCommit' = ackedCommit,
    judgedTo' = judgedTo,
    handed' = handed,
    memory' = memory,
    leaked' = leaked,
    times' = times,
    firstHere' = firstHere,
    lost' = lost,
    fault' = fault,
  }
  /// Rule 3: a click gets the next id. Connected it is sent at once, away it waits. It waits too
  /// between the welcome and the frame, for rule 6 sends the outbox after that frame and in order.
  action fire(i: int): bool = all {
    i.in(ids),
    (status.get(i) == Unused),
    ((i == 1) or (status.get((i - 1)) != Unused)),
    (viewNode != 0),
    (viewLink != Connecting),
    {
      val e = { id: i, made: viewCommit, aimed: viewNode }
      all {
        status' = status.put(i, (if (synced) Sent else Waiting)),
        made' = made.put(i, viewCommit),
        aimed' = aimed.put(i, viewNode),
        firstHere' = (if (synced) firstHere.union(Set(i)) else firstHere),
        toRun' = (if (synced) toRun.append(blank.with("tag", Events).with("events", [e])) else toRun),
        answers' = [],
      }
    },
    runId' = runId,
    commit' = commit,
    title' = title,
    node' = node,
    births' = births,
    titleAt' = titleAt,
    nodeAt' = nodeAt,
    secrets' = secrets,
    known' = known,
    link' = link,
    acked' = acked,
    ackedCommit' = ackedCommit,
    judgedTo' = judgedTo,
    handed' = handed,
    memory' = memory,
    toView' = toView,
    viewLink' = viewLink,
    viewRun' = viewRun,
    viewCommit' = viewCommit,
    viewTitle' = viewTitle,
    viewNode' = viewNode,
    synced' = synced,
    asked' = asked,
    moved' = moved,
    verdict' = verdict,
    leaked' = leaked,
    times' = times,
    early' = early,
    lost' = lost,
    fault' = fault,
  }
  /// The view sends an event again under its id: also one it holds the result of.
  action resend(i: int): bool = all {
    i.in(ids),
    synced,
    (viewRun == runId),
    status.get(i).in(Set(Sent, Answered)),
    (verdict.get(i) != LocalGone),
    toRun' = toRun.append(blank.with("tag", Events).with("events", [{ id: i, made: made.get(i), aimed: aimed.get(i) }])),
    answers' = [],
    runId' = runId,
    commit' = commit,
    title' = title,
    node' = node,
    births' = births,
    titleAt' = titleAt,
    nodeAt' = nodeAt,
    secrets' = secrets,
    known' = known,
    link' = link,
    acked' = acked,
    ackedCommit' = ackedCommit,
    judgedTo' = judgedTo,
    handed' = handed,
    memory' = memory,
    toView' = toView,
    viewLink' = viewLink,
    viewRun' = viewRun,
    viewCommit' = viewCommit,
    viewTitle' = viewTitle,
    viewNode' = viewNode,
    synced' = synced,
    asked' = asked,
    moved' = moved,
    status' = status,
    verdict' = verdict,
    made' = made,
    aimed' = aimed,
    leaked' = leaked,
    times' = times,
    firstHere' = firstHere,
    early' = early,
    lost' = lost,
    fault' = fault,
  }
  def handedAfter(c: int): int = (if ((link == Connected)) c else handed)
  action commitTitle = all {
    (commit < maxCommit),
    commit' = (commit + 1),
    title' = (commit + 1),
    titleAt' = (commit + 1),
    handed' = handedAfter((commit + 1)),
    toView' = commitFrame((commit + 1), -1),
    answers' = [],
    runId' = runId,
    node' = node,
    births' = births,
    nodeAt' = nodeAt,
    secrets' = secrets,
    known' = known,
    link' = link,
    acked' = acked,
    ackedCommit' = ackedCommit,
    judgedTo' = judgedTo,
    memory' = memory,
    toRun' = toRun,
    viewLink' = viewLink,
    viewRun' = viewRun,
    viewCommit' = viewCommit,
    viewTitle' = viewTitle,
    viewNode' = viewNode,
    synced' = synced,
    asked' = asked,
    moved' = moved,
    status' = status,
    verdict' = verdict,
    made' = made,
    aimed' = aimed,
    leaked' = leaked,
    times' = times,
    firstHere' = firstHere,
    early' = early,
    lost' = lost,
    fault' = fault,
  }
  /// The button goes, or comes back as another node at the same key path.
  action toggleNode = all {
    (commit < maxCommit),
    {
      val new = (if ((node == 0)) (births + 1) else 0)
      all {
        commit' = (commit + 1),
        node' = new,
        nodeAt' = (commit + 1),
        births' = (if ((node == 0)) (births + 1) else births),
        handed' = handedAfter((commit + 1)),
        toView' = commitFrame(0, new),
        answers' = [],
      }
    },
    runId' = runId,
    title' = title,
    titleAt' = titleAt,
    secrets' = secrets,
    known' = known,
    link' = link,
    acked' = acked,
    ackedCommit' = ackedCommit,
    judgedTo' = judgedTo,
    memory' = memory,
    toRun' = toRun,
    viewLink' = viewLink,
    viewRun' = viewRun,
    viewCommit' = viewCommit,
    viewTitle' = viewTitle,
    viewNode' = viewNode,
    synced' = synced,
    asked' = asked,
    moved' = moved,
    status' = status,
    verdict' = verdict,
    made' = made,
    aimed' = aimed,
    leaked' = leaked,
    times' = times,
    firstHere' = firstHere,
    early' = early,
    lost' = lost,
    fault' = fault,
  }
  /// The value of the secret field changes: a commit like any other, whose frame says nothing of it.
  action commitSecret = all {
    (commit < maxCommit),
    commit' = (commit + 1),
    secrets' = (secrets + 1),
    leaked' = (leaked or ((fault == SecretTold) and (link == Connected))),
    handed' = handedAfter((commit + 1)),
    toView' = commitFrame(0, -1),
    answers' = [],
    runId' = runId,
    title' = title,
    node' = node,
    births' = births,
    titleAt' = titleAt,
    nodeAt' = nodeAt,
    known' = known,
    link' = link,
    acked' = acked,
    ackedCommit' = ackedCommit,
    judgedTo' = judgedTo,
    memory' = memory,
    toRun' = toRun,
    viewLink' = viewLink,
    viewRun' = viewRun,
    viewCommit' = viewCommit,
    viewTitle' = viewTitle,
    viewNode' = viewNode,
    synced' = synced,
    asked' = asked,
    moved' = moved,
    status' = status,
    verdict' = verdict,
    made' = made,
    aimed' = aimed,
    times' = times,
    firstHere' = firstHere,
    early' = early,
    lost' = lost,
    fault' = fault,
  }
  /// The run forgets results; it may forget those the view acknowledged (UD decision 9).
  action forget = all {
    ids.exists((i => (memory.get(i) != NoVerdict))),
    memory' = ids.mapBy((i => (if (((i <= acked) or (fault == ForgetsUnacked))) NoVerdict else memory.get(i)))),
    answers' = [],
    runId' = runId,
    commit' = commit,
    title' = title,
    node' = node,
    births' = births,
    titleAt' = titleAt,
    nodeAt' = nodeAt,
    secrets' = secrets,
    known' = known,
    link' = link,
    acked' = acked,
    ackedCommit' = ackedCommit,
    judgedTo' = judgedTo,
    handed' = handed,
    toRun' = toRun,
    toView' = toView,
    viewLink' = viewLink,
    viewRun' = viewRun,
    viewCommit' = viewCommit,
    viewTitle' = viewTitle,
    viewNode' = viewNode,
    synced' = synced,
    asked' = asked,
    moved' = moved,
    status' = status,
    verdict' = verdict,
    made' = made,
    aimed' = aimed,
    leaked' = leaked,
    times' = times,
    firstHere' = firstHere,
    early' = early,
    lost' = lost,
    fault' = fault,
  }
  /// The host starts another run of the program. The channel to the old one is gone.
  action restartRun = all {
    (runId < maxRun),
    runId' = (runId + 1),
    commit' = 1,
    title' = 1,
    node' = 1,
    births' = 1,
    titleAt' = 1,
    nodeAt' = 1,
    secrets' = 0,
    known' = false,
    link' = Detached,
    acked' = 0,
    ackedCommit' = 0,
    handed' = 0,
    judgedTo' = 0,
    memory' = ids.mapBy((i => NoVerdict)),
    toRun' = [],
    toView' = [],
    viewLink' = Away,
    synced' = false,
    asked' = false,
    lost' = 0,
    firstHere' = Set(),
    answers' = [],
    viewRun' = viewRun,
    viewCommit' = viewCommit,
    viewTitle' = viewTitle,
    viewNode' = viewNode,
    moved' = moved,
    status' = status,
    verdict' = verdict,
    made' = made,
    aimed' = aimed,
    leaked' = leaked,
    times' = times,
    early' = early,
    fault' = fault,
  }
  /// UD events, UW acks: no event is applied twice, also not when the run forgot its result or another run took its place.
  val atMostOnce = ids.forall((i => (times.get(i) <= 1)))
  /// UW events: the result of an event is there no later than the first frame that has seen it.
  val noEarlySeen = not(early)
  /// Connected, with nothing in flight and no frame lost.
  val quiet = ((viewLink == Connected) and (link == Connected) and (lost == 0) and (toRun.length() == 0) and (toView.length() == 0))
  /// Rules 1, 6 and 7: once nothing is in flight the view has the run's commit and a result for every event.
  val quietIsSettled = (not(quiet) or ((viewCommit == commit) and (viewRun == runId) and ids.forall((i => status.get(i).in(Set(Unused, Answered))))))
  /// Rule 1: a view on the run's commit shows the run's tree, whatever was lost on the way.
  val sameCommitSameTree = ((viewRun != runId) or (viewCommit != commit) or ((viewTitle == title) and (viewNode == node)))
  /// UW attach, step 3: a returning view that says no commit and acknowledged none gets the tree. Ops
  /// from another commit do not fit it.
  val countsFromWhatItHas = ((viewCommit != 0) or (lost != 0) or (toView.length() < 2) or (toView.nth(0).tag != Welcome) or (toView.nth(1).tag == Tree))
  /// Rule 1: one resync until a frame applies.
  val asksOnce = (toRun.select((m => (m.tag == Resync))).length() <= 1)
  /// Secrets: no frame has the value of a secret field.
  val noSecretOnTheWire = not(leaked)
  def answeredWith(v: Verdict): bool = (answers.select((a => (a.verdict == v))).length() > 0)
  val sawAcked = answeredWith(RefusedAcked)
  /// An event that was applied before is answered again, and not by the watermark.
  val sawRepeated = ids.exists((i => ((status.get(i) == Sent) and not(i.in(firstHere)) and (times.get(i) > 0) and (answers.select((a => (a.id == i))).length() > 0))))
  val sawGap = (asked and (toRun.length() > 0))
  /// The answer to a resync is on its way: ops from where the view is.
  val sawResynced = (asked and (toView.length() > 0) and (viewLink == Connected) and (toView.nth((toView.length() - 1)).tag == Ops) and (toView.nth((toView.length() - 1)).from == viewCommit))
  /// An event made in the old run was applied in the new one.
  val sawReaddressed = ((runId == 2) and ids.exists((i => ((verdict.get(i) == Applied) and (made.get(i) == 0)))))
  val sawGoneWithRun = ids.exists((i => ((verdict.get(i) == LocalGone) and (times.get(i) == 1))))
  val sawGoneInNewTree = ((viewNode == 0) and ids.exists((i => (verdict.get(i) == LocalGone))))
  val sawCutBeforeWelcome = (known and (viewRun == 0) and (viewLink == Away))
  /// The run no longer keeps what the view missed.
  val sawTreeAgain = ((viewLink == Connecting) and (toView.length() > 1) and (viewRun == runId) and (toView.nth(1).tag == Tree) and (viewCommit > 0))
  val sawStale = answeredWith(RefusedStale)
  action startWith(f: Fault): bool = all {
    runId' = 1,
    commit' = 1,
    title' = 1,
    node' = 1,
    births' = 1,
    titleAt' = 1,
    nodeAt' = 1,
    secrets' = 0,
    known' = false,
    link' = Detached,
    acked' = 0,
    ackedCommit' = 0,
    handed' = 0,
    judgedTo' = 0,
    memory' = 1.to(maxEvents).mapBy((i => NoVerdict)),
    toRun' = [],
    toView' = [],
    viewLink' = Away,
    viewRun' = 0,
    viewCommit' = 0,
    viewTitle' = 0,
    viewNode' = 0,
    synced' = false,
    asked' = false,
    moved' = false,
    status' = 1.to(maxEvents).mapBy((i => Unused)),
    verdict' = 1.to(maxEvents).mapBy((i => NoVerdict)),
    made' = 1.to(maxEvents).mapBy((i => 0)),
    aimed' = 1.to(maxEvents).mapBy((i => 0)),
    answers' = [],
    leaked' = false,
    times' = 1.to(maxEvents).mapBy((i => 0)),
    firstHere' = Set(),
    early' = false,
    lost' = 0,
    fault' = f,
  }
  action faultyInit = {
    nondet f = Set(WatermarkIgnored, ForgetsUnacked, ReplaysToNewRun, SeenEarly, OutboxDropped, GapApplied, AsksAgain, SecretTold).oneOf()
    startWith(f)
  }
  /// ui-wire 0.9.0: for a view that says no commit and acknowledged none, the run counts from the
  /// last frame it sent. The view may never have got it, and has to ask.
  action asBuiltInit = startWith(CountsFromHanded)
  action step = {
    nondet i = 1.to(maxEvents).oneOf()
    any {
      connect,
      cut,
      loseFrame,
      pumpRun,
      pumpView,
      fire(i),
      resend(i),
      forget,
      commitTitle,
      toggleNode,
      commitSecret,
      restartRun,
    }
  }
  /// The same model with fewer kinds of commit and no lost frame, so that a random run has more events on their way.
  action awayStep = {
    nondet i = 1.to(maxEvents).oneOf()
    any {
      connect,
      cut,
      pumpRun,
      pumpView,
      fire(i),
      resend(i),
      forget,
      commitTitle,
      restartRun,
    }
  }
}

module UiWireTest {
  import UiWire(maxEvents = 3, inOrder = [1, 2, 3], maxCommit = 6, maxRun = 2, history = 2).*
  run anAckedEventIsRefusedTest = init.then(connect).then(pumpRun).then(pumpView).then(fire(1)).then(pumpRun).then(pumpView).then(pumpRun).then(forget).then(resend(1)).then(pumpRun).expect(((acked == 1) and (times.get(1) == 1) and (verdict.get(1) == Applied) and (answers == [{ id: 1, verdict: RefusedAcked }])))
  run aLostFrameIsAskedForTest = init.then(connect).then(pumpRun).then(pumpView).then(commitTitle).then(loseFrame).then(commitSecret).then(pumpView).then(pumpRun).then(pumpView).expect(((viewCommit == 3) and (viewTitle == 2) and not(asked)))
  run anOutboxMovesToTheNewRunTest = init.then(connect).then(pumpRun).then(pumpView).then(cut).then(fire(1)).then(restartRun).then(connect).then(pumpRun).then(pumpView).expect(((viewRun == 2) and (status.get(1) == Sent) and (made.get(1) == 0)))
}
