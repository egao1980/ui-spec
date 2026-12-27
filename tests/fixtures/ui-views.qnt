module UiViews {
  const views: Set[int]
  const readers: Set[int]
  const maxCommit: int
  const maxReports: int
  const history: int
  type Link = Connected | Away | Detached
  type Shape = Whole | Panel | Compact
  type Place = InPanel | InWindow
  type Kind = Tree | Ops | End
  type Status = Queued | Applied | RefusedGone | RefusedDenied | RefusedStale | RefusedDetached
  type Fault = None | FrameSkipped | IdleFrame | EchoLost | EchoToReporter | EndKeepsAway | OutsideApplied | DeniedApplied | MirrorKept
  type Frame = { kind: Kind, atCommit: int, touched: bool, told: List[int] }
  type Share = { touched: bool, told: List[int], fresh: bool }
  type Change = { atCommit: int, authors: Set[int] }
  type Entry = { made: int, text: int }
  type World = { vcommit: (int -> int), sees: (int -> bool), shown: (int -> int), conflict: Set[int], owed: (int -> Share), frames: (int -> List[Frame]) }
  type Batch = { out: List[Status], text: int, authors: Set[int], fullBy: int, fullText: int, fullChange: Change, miniBy: int, miniText: int, miniChange: Change, strays: int }
  var commit: int
  var ended: bool
  var value: int
  var panelOn: bool
  var place: Place
  var fieldAt: int
  var fullChange: Change
  var miniChange: Change
  var mirrors: Set[Shape]
  var used: Set[int]
  var link: (int -> Link)
  var shape: (int -> Shape)
  var viewCommit: (int -> int)
  var sees: (int -> bool)
  var shown: (int -> int)
  var conflict: Set[int]
  var owed: (int -> Share)
  var outbox: (int -> List[Entry])
  var reports: (int -> int)
  var frames: (int -> List[Frame])
  var lastResults: List[Status]
  var asked: int
  var reported: (int -> int)
  var madeCommit: bool
  var writers: Set[int]
  var strays: int
  var fault: Fault
  val nothing = { touched: false, told: [], fresh: false }
  val unchanged = { atCommit: 0, authors: Set() }
  val noFrames = views.mapBy((k => []))
  val noneReported = views.mapBy((k => 0))
  /// The run has not given the view up.
  def live(k: int): bool = (link.get(k) != Detached)
  def compactP(k: int): bool = (shape.get(k) == Compact)
  /// A view of shape S has a field in its tree when the panel is ON and the field of the run's mirror at SPOT.
  def holds(s: Shape, on: bool, spot: Place): bool = (if ((s == Compact)) true else (if ((s == Panel)) (on and (spot == InPanel)) else (on or (spot == InWindow))))
  def inTree(k: int): bool = holds(shape.get(k), panelOn, place)
  /// The field of the run's mirror is mounted.
  val mounted = (panelOn or (place == InWindow))
  def lastOf(l: List[int], other: int): int = (if ((l.length() == 0)) other else l.nth((l.length() - 1)))
  /// The views as they are, with no frame yet in this action.
  val here = { vcommit: viewCommit, sees: sees, shown: shown, conflict: conflict, owed: owed, frames: noFrames }
  /// What the field of a view says after a frame with S; TEXT is the run's value then.
  def fieldAfter(s: Share, shows: bool, text: int, old: int): int = (if (not(shows)) 0 else (if (s.fresh) text else lastOf(s.told, old)))
  /// The frame gave the view the run's value, or the view has no field left.
  def settled(s: Share, shows: bool): bool = (not(shows) or s.fresh or (s.told.length() > 0))
  def bothShares(a: Share, b: Share): Share = { touched: (a.touched or b.touched), told: b.told.foldl(a.told, ((l, x) => l.append(x))), fresh: (a.fresh or b.fresh) }
  /// UV frames, V6: one commit. Every connected view is sent its share as a frame, also with no op; an away view is owed it. NOW: whose tree has the field after it.
  def commitTo(w: World, links: (int -> Link), shares: (int -> Share), now: (int -> bool), text: int): World = {
    val n = (commit + 1)
    val got = views.filter((k => ((links.get(k) == Connected) and ((fault != FrameSkipped) or shares.get(k).touched))))
    { vcommit: views.mapBy((k => (if (k.in(got)) n else w.vcommit.get(k)))), sees: views.mapBy((k => (if (k.in(got)) now.get(k) else w.sees.get(k)))), shown: views.mapBy((k => (if (k.in(got)) fieldAfter(shares.get(k), now.get(k), text, w.shown.get(k)) else w.shown.get(k)))), conflict: w.conflict.filter((k => not((k.in(got) and settled(shares.get(k), now.get(k)))))), owed: views.mapBy((k => (if ((links.get(k) == Away)) bothShares(w.owed.get(k), shares.get(k)) else w.owed.get(k)))), frames: views.mapBy((k => (if (k.in(got)) w.frames.get(k).append({ kind: Ops, atCommit: n, touched: shares.get(k).touched, told: shares.get(k).told }) else w.frames.get(k)))) }
  }
  /// UI-RESYNC :VIEW for a view that comes back with the commit it has: the ops it is owed while the run keeps every commit after it, else the whole of what it shows.
  def resyncOne(w: World, v: int): World = {
    val s = w.owed.get(v)
    val kept = (w.vcommit.get(v) >= (commit - history))
    { vcommit: w.vcommit.put(v, commit), sees: w.sees.put(v, inTree(v)), shown: w.shown.put(v, (if (kept) fieldAfter(s, inTree(v), value, w.shown.get(v)) else (if (inTree(v)) value else 0))), conflict: (if ((kept and not(settled(s, inTree(v))))) w.conflict else w.conflict.exclude(Set(v))), owed: w.owed.put(v, nothing), frames: w.frames.put(v, [(if (kept) { kind: Ops, atCommit: commit, touched: s.touched, told: s.told } else { kind: Tree, atCommit: commit, touched: ((shape.get(v) != Panel) or panelOn), told: [] })]) }
  }
  val noReports = { out: [], text: value, authors: Set(), fullBy: 0, fullText: value, fullChange: fullChange, miniBy: 0, miniText: value, miniChange: miniChange, strays: strays }
  /// The event rules, lowest rank first: 10 :gone (the handle is not mounted, or is not in the sender's tree, V9), 15 :denied (V26), 20 :stale (older than the kept commits), 25 :stale (a queued value, and someone else changed it since: R3, R5, R9).
  def judge(acc: Batch, v: int, r: Entry, queued: bool): Status = {
    val c = (if (compactP(v)) acc.miniChange else acc.fullChange)
    (if (((not(compactP(v)) and (not(mounted) or (r.made < fieldAt))) or (not(inTree(v)) and (fault != OutsideApplied)))) RefusedGone else (if ((v.in(readers) and (fault != DeniedApplied))) RefusedDenied else (if (((r.made < (commit - history)) or (queued and (c.atCommit > r.made) and c.authors.exists((a => (a != v)))))) RefusedStale else Applied)))
  }
  /// UI-DELIVER: a reported value is recorded in the reporter's mirror, as a change numbered as the commit being made (R3).
  def deliverOne(acc: Batch, v: int, r: Entry, queued: bool): Batch = {
    val s = judge(acc, v, r, queued)
    val c = { atCommit: (commit + 1), authors: Set(v) }
    (if ((s != Applied)) acc.with("out", acc.out.append(s)) else { out: acc.out.append(s), text: r.text, authors: acc.authors.union(Set(v)), fullBy: (if (compactP(v)) acc.fullBy else v), fullText: (if (compactP(v)) acc.fullText else r.text), fullChange: (if (compactP(v)) acc.fullChange else c), miniBy: (if (compactP(v)) v else acc.miniBy), miniText: (if (compactP(v)) r.text else acc.miniText), miniChange: (if (compactP(v)) c else acc.miniChange), strays: (acc.strays + (if (inTree(v)) 0 else 1)) })
  }
  /// The reconcile sets the value in the run's mirror.
  def fullDiffers(b: Batch): bool = (mounted and (b.fullText != b.text))
  def miniDiffers(b: Batch): bool = (Compact.in(mirrors) and (b.miniText != b.text))
  /// V12, V13: a batch is a commit when a mirror has ops or a reported value is owed to someone. The display shows the run's mirror, so it is owed every value that a view reports there.
  def commitsP(b: Batch): bool = ((b.fullBy != 0) or fullDiffers(b) or miniDiffers(b) or ((b.miniBy != 0) and views.exists((k => (live(k) and compactP(k) and (k != b.miniBy))))))
  /// The reported value for a view in its audience (it shows the node and did not report it last, V14), then the :set of the reconcile.
  def toldTo(b: Batch, k: int): List[int] = {
    val by = (if (compactP(k)) b.miniBy else b.fullBy)
    val echo = (if (compactP(k)) b.miniText else b.fullText)
    val differs = (if (compactP(k)) miniDiffers(b) else fullDiffers(b))
    val shows = (live(k) and inTree(k))
    {
      val echoes = (if ((shows and (by != 0) and (fault != EchoLost) and ((by != k) or (fault == EchoToReporter)))) [echo] else [])
      (if ((shows and differs)) echoes.append(b.text) else echoes)
    }
  }
  def afterBatch(w: World, links: (int -> Link), b: Batch): World = (if (commitsP(b)) commitTo(w, links, views.mapBy((k => { touched: (toldTo(b, k).length() > 0), told: toldTo(b, k), fresh: false })), views.mapBy((k => inTree(k))), b.text) else w)
  def fullChangeAfter(b: Batch): Change = (if (fullDiffers(b)) { atCommit: (commit + 1), authors: b.authors } else b.fullChange)
  def miniChangeAfter(b: Batch): Change = (if (miniDiffers(b)) { atCommit: (commit + 1), authors: b.authors } else b.miniChange)
  def reportedIn(b: Batch): (int -> int) = views.mapBy((k => (if ((k == b.fullBy)) b.fullText else (if ((k == b.miniBy)) b.miniText else 0))))
  /// The view's own field takes what the person typed.
  def typed(w: World, v: int, text: int): World = w.with("shown", w.shown.put(v, text))
  /// A refused report leaves the typed value in the view's own tree (R19): the view differs from the run until a frame gives it the value again.
  def answered(w: World, v: int, s: Status): World = w.with("conflict", (if (((s != Applied) and w.sees.get(v) and (w.shown.get(v) != value))) w.conflict.union(Set(v)) else w.conflict.exclude(Set(v))))
  def programCommit(shares: (int -> Share), on: bool, spot: Place, text: int): World = commitTo(here, link, shares, views.mapBy((k => holds(shape.get(k), on, spot))), text)
  /// The shares of a commit in the run's mirror that sets no value.
  def touch(opWhole: bool, opPanel: bool, newWhole: bool, newPanel: bool): (int -> Share) = views.mapBy((k => (if ((shape.get(k) == Whole)) { touched: opWhole, told: [], fresh: newWhole } else (if ((shape.get(k) == Panel)) { touched: opPanel, told: [], fresh: newPanel } else nothing))))
  /// No commit, no frame (V6).
  val quietFrames = views.mapBy((k => (if (((fault == IdleFrame) and (link.get(k) == Connected))) [{ kind: Ops, atCommit: commit, touched: false, told: [] }] else [])))
  action init = all {
    commit' = 1,
    ended' = false,
    value' = 0,
    panelOn' = true,
    place' = InPanel,
    fieldAt' = 1,
    fullChange' = { atCommit: 0, authors: Set() },
    miniChange' = { atCommit: 0, authors: Set() },
    mirrors' = Set(Whole),
    used' = Set(),
    link' = views.mapBy((k => Detached)),
    shape' = views.mapBy((k => Whole)),
    viewCommit' = views.mapBy((k => 0)),
    sees' = views.mapBy((k => false)),
    shown' = views.mapBy((k => 0)),
    conflict' = Set(),
    owed' = views.mapBy((k => { touched: false, told: [], fresh: false })),
    outbox' = views.mapBy((k => [])),
    reports' = views.mapBy((k => 0)),
    frames' = views.mapBy((k => [])),
    lastResults' = [],
    asked' = 0,
    reported' = views.mapBy((k => 0)),
    madeCommit' = false,
    writers' = Set(),
    strays' = 0,
    fault' = None,
  }
  /// UV mirrors, V2, V7, V8: a new view takes the whole of what it shows. The first :COMPACT view makes that mirror, which is no commit.
  action attachView(v: int, how: Shape): bool = all {
    v.in(views),
    not(ended),
    not(v.in(used)),
    used' = used.union(Set(v)),
    link' = link.put(v, Connected),
    shape' = shape.put(v, how),
    mirrors' = (if ((how == Compact)) mirrors.union(Set(Compact)) else mirrors),
    miniChange' = (if (((how == Compact) and not(Compact.in(mirrors)))) unchanged else miniChange),
    viewCommit' = viewCommit.put(v, commit),
    sees' = sees.put(v, holds(how, panelOn, place)),
    shown' = shown.put(v, (if (holds(how, panelOn, place)) value else 0)),
    frames' = noFrames.put(v, [{ kind: Tree, atCommit: commit, touched: ((how != Panel) or panelOn), told: [] }]),
    lastResults' = [],
    asked' = v,
    reported' = noneReported,
    madeCommit' = false,
    commit' = commit,
    ended' = ended,
    value' = value,
    panelOn' = panelOn,
    place' = place,
    fieldAt' = fieldAt,
    fullChange' = fullChange,
    conflict' = conflict,
    owed' = owed,
    outbox' = outbox,
    reports' = reports,
    writers' = writers,
    strays' = strays,
    fault' = fault,
  }
  /// The link drops; from here on the view is owed what it is not sent.
  action dropView(v: int): bool = all {
    v.in(views),
    (link.get(v) == Connected),
    link' = link.put(v, Away),
    owed' = owed.put(v, nothing),
    frames' = quietFrames,
    lastResults' = [],
    asked' = 0,
    reported' = noneReported,
    madeCommit' = false,
    commit' = commit,
    ended' = ended,
    value' = value,
    panelOn' = panelOn,
    place' = place,
    fieldAt' = fieldAt,
    fullChange' = fullChange,
    miniChange' = miniChange,
    mirrors' = mirrors,
    used' = used,
    shape' = shape,
    viewCommit' = viewCommit,
    sees' = sees,
    shown' = shown,
    conflict' = conflict,
    outbox' = outbox,
    reports' = reports,
    writers' = writers,
    strays' = strays,
    fault' = fault,
  }
  /// The view is given up. The mirror of a class goes with the last view of it; that is no commit.
  action closeView(v: int): bool = all {
    v.in(views),
    live(v),
    link' = link.put(v, Detached),
    mirrors' = (if (((fault == MirrorKept) or views.exists((k => ((k != v) and live(k) and compactP(k)))))) mirrors else mirrors.exclude(Set(Compact))),
    frames' = quietFrames,
    lastResults' = [],
    asked' = 0,
    reported' = noneReported,
    madeCommit' = false,
    commit' = commit,
    ended' = ended,
    value' = value,
    panelOn' = panelOn,
    place' = place,
    fieldAt' = fieldAt,
    fullChange' = fullChange,
    miniChange' = miniChange,
    used' = used,
    shape' = shape,
    viewCommit' = viewCommit,
    sees' = sees,
    shown' = shown,
    conflict' = conflict,
    owed' = owed,
    outbox' = outbox,
    reports' = reports,
    writers' = writers,
    strays' = strays,
    fault' = fault,
  }
  /// A person types X into the field of a view. Connected: the run judges it at once and the batch follows. Away: it waits (offline rule :queue).
  action report(v: int, x: int): bool = all {
    v.in(views),
    live(v),
    sees.get(v),
    (reports.get(v) < maxReports),
    ((link.get(v) == Away) or (commit < maxCommit)),
    all {
      reports' = reports.put(v, (reports.get(v) + 1)),
      asked' = 0,
    },
    if ((link.get(v) == Away)) all {
      shown' = shown.put(v, x),
      outbox' = outbox.put(v, outbox.get(v).append({ made: viewCommit.get(v), text: x })),
      frames' = quietFrames,
      lastResults' = [Queued],
      reported' = noneReported,
      madeCommit' = false,
      owed' = owed,
      viewCommit' = viewCommit,
      writers' = writers,
      fullChange' = fullChange,
      commit' = commit,
      value' = value,
      miniChange' = miniChange,
      strays' = strays,
      sees' = sees,
      conflict' = conflict,
    } else all {
      {
        val b = deliverOne(noReports, v, { made: viewCommit.get(v), text: x }, false)
        {
          val w = afterBatch(answered(typed(here, v, x), v, b.out.nth(0)), link, b)
          all {
            commit' = (if (commitsP(b)) (commit + 1) else commit),
            madeCommit' = commitsP(b),
            value' = b.text,
            fullChange' = fullChangeAfter(b),
            miniChange' = miniChangeAfter(b),
            lastResults' = b.out,
            reported' = reportedIn(b),
            writers' = writers.union(b.authors),
            strays' = b.strays,
            viewCommit' = w.vcommit,
            sees' = w.sees,
            shown' = w.shown,
            conflict' = w.conflict,
            owed' = w.owed,
            frames' = w.frames,
          }
        }
      },
      outbox' = outbox,
    },
    ended' = ended,
    panelOn' = panelOn,
    place' = place,
    fieldAt' = fieldAt,
    mirrors' = mirrors,
    used' = used,
    link' = link,
    shape' = shape,
    fault' = fault,
  }
  /// Two connected views report in one batch, V first (V14).
  action race(v: int, u: int, x: int, y: int): bool = all {
    v.in(views),
    u.in(views),
    (v != u),
    (commit < maxCommit),
    (link.get(v) == Connected),
    (link.get(u) == Connected),
    sees.get(v),
    sees.get(u),
    (reports.get(v) < maxReports),
    (reports.get(u) < maxReports),
    {
      val b = deliverOne(deliverOne(noReports, v, { made: viewCommit.get(v), text: x }, false), u, { made: viewCommit.get(u), text: y }, false)
      {
        val w = afterBatch(answered(answered(typed(typed(here, v, x), u, y), v, b.out.nth(0)), u, b.out.nth(1)), link, b)
        all {
          reports' = reports.put(v, (reports.get(v) + 1)).put(u, (reports.get(u) + 1)),
          asked' = 0,
          commit' = (if (commitsP(b)) (commit + 1) else commit),
          madeCommit' = commitsP(b),
          value' = b.text,
          fullChange' = fullChangeAfter(b),
          miniChange' = miniChangeAfter(b),
          lastResults' = b.out,
          reported' = reportedIn(b),
          writers' = writers.union(b.authors),
          strays' = b.strays,
          viewCommit' = w.vcommit,
          sees' = w.sees,
          shown' = w.shown,
          conflict' = w.conflict,
          owed' = w.owed,
          frames' = w.frames,
        }
      }
    },
    ended' = ended,
    panelOn' = panelOn,
    place' = place,
    fieldAt' = fieldAt,
    mirrors' = mirrors,
    used' = used,
    link' = link,
    shape' = shape,
    outbox' = outbox,
    fault' = fault,
  }
  /// The view is back: it takes what it is owed, then sends its outbox in order, marked as queued; the batch follows. The outbox of a view that was given up comes back refused.
  action returnView(v: int): bool = all {
    v.in(views),
    (((link.get(v) == Away) and ((commit < maxCommit) or (outbox.get(v).length() == 0))) or (v.in(used) and (link.get(v) == Detached) and (outbox.get(v).length() > 0))),
    if ((link.get(v) == Detached)) all {
      lastResults' = outbox.get(v).foldl([], ((l, r) => l.append(RefusedDetached))),
      outbox' = outbox.put(v, []),
      frames' = quietFrames,
      asked' = 0,
      reported' = noneReported,
      madeCommit' = false,
      conflict' = conflict,
      sees' = sees,
      strays' = strays,
      miniChange' = miniChange,
      value' = value,
      commit' = commit,
      link' = link,
      fullChange' = fullChange,
      writers' = writers,
      viewCommit' = viewCommit,
      shown' = shown,
      owed' = owed,
    } else {
      val b = outbox.get(v).foldl(noReports, ((acc, r) => deliverOne(acc, v, r, true)))
      val links = link.put(v, Connected)
      {
        val r = resyncOne(here, v)
        val n = outbox.get(v).length()
        {
          val w = afterBatch((if ((n == 0)) r else answered(r, v, b.out.nth((n - 1)))), links, b)
          all {
            link' = links,
            outbox' = outbox.put(v, []),
            asked' = v,
            commit' = (if (commitsP(b)) (commit + 1) else commit),
            madeCommit' = commitsP(b),
            value' = b.text,
            fullChange' = fullChangeAfter(b),
            miniChange' = miniChangeAfter(b),
            lastResults' = b.out,
            reported' = reportedIn(b),
            writers' = writers.union(b.authors),
            strays' = b.strays,
            viewCommit' = w.vcommit,
            sees' = w.sees,
            shown' = w.shown,
            conflict' = w.conflict,
            owed' = w.owed,
            frames' = w.frames,
          }
        }
      }
    },
    ended' = ended,
    panelOn' = panelOn,
    place' = place,
    fieldAt' = fieldAt,
    mirrors' = mirrors,
    used' = used,
    shape' = shape,
    reports' = reports,
    fault' = fault,
  }
  /// The window's title: an op for whole views, an empty frame for the others.
  action commitTitle = all {
    not(ended),
    (commit < maxCommit),
    {
      val w = programCommit(touch(true, false, false, false), panelOn, place, value)
      all {
        commit' = (commit + 1),
        madeCommit' = true,
        lastResults' = [],
        asked' = 0,
        reported' = noneReported,
        viewCommit' = w.vcommit,
        sees' = w.sees,
        shown' = w.shown,
        conflict' = w.conflict,
        owed' = w.owed,
        frames' = w.frames,
      }
    },
    ended' = ended,
    value' = value,
    panelOn' = panelOn,
    place' = place,
    fieldAt' = fieldAt,
    fullChange' = fullChange,
    miniChange' = miniChange,
    mirrors' = mirrors,
    used' = used,
    link' = link,
    shape' = shape,
    outbox' = outbox,
    reports' = reports,
    writers' = writers,
    strays' = strays,
    fault' = fault,
  }
  /// The label of the :COMPACT tree: a commit only while that mirror is there (V5).
  action commitMini = all {
    not(ended),
    (commit < maxCommit),
    if (Compact.in(mirrors)) {
      val w = programCommit(views.mapBy((k => (if (compactP(k)) { touched: true, told: [], fresh: false } else nothing))), panelOn, place, value)
      all {
        commit' = (commit + 1),
        madeCommit' = true,
        lastResults' = [],
        asked' = 0,
        reported' = noneReported,
        viewCommit' = w.vcommit,
        sees' = w.sees,
        shown' = w.shown,
        conflict' = w.conflict,
        owed' = w.owed,
        frames' = w.frames,
      }
    } else all {
      frames' = quietFrames,
      lastResults' = [],
      asked' = 0,
      reported' = noneReported,
      madeCommit' = false,
      conflict' = conflict,
      sees' = sees,
      commit' = commit,
      viewCommit' = viewCommit,
      shown' = shown,
      owed' = owed,
    },
    ended' = ended,
    value' = value,
    panelOn' = panelOn,
    place' = place,
    fieldAt' = fieldAt,
    fullChange' = fullChange,
    miniChange' = miniChange,
    mirrors' = mirrors,
    used' = used,
    link' = link,
    shape' = shape,
    outbox' = outbox,
    reports' = reports,
    writers' = writers,
    strays' = strays,
    fault' = fault,
  }
  /// The panel goes, or comes back as a new node, with the field when it stands there.
  action togglePanel = all {
    not(ended),
    (commit < maxCommit),
    {
      val born = (not(panelOn) and (place == InPanel))
      {
        val w = programCommit(touch(true, true, born, born), not(panelOn), place, value)
        all {
          panelOn' = not(panelOn),
          fieldAt' = (if (born) (commit + 1) else fieldAt),
          fullChange' = (if (born) unchanged else fullChange),
          commit' = (commit + 1),
          madeCommit' = true,
          lastResults' = [],
          asked' = 0,
          reported' = noneReported,
          viewCommit' = w.vcommit,
          sees' = w.sees,
          shown' = w.shown,
          conflict' = w.conflict,
          owed' = w.owed,
          frames' = w.frames,
        }
      }
    },
    ended' = ended,
    value' = value,
    place' = place,
    miniChange' = miniChange,
    mirrors' = mirrors,
    used' = used,
    link' = link,
    shape' = shape,
    outbox' = outbox,
    reports' = reports,
    writers' = writers,
    strays' = strays,
    fault' = fault,
  }
  /// The field moves between the panel and the window. It has a run key, so it keeps its handle; for a panel view it is removed, or created.
  action moveField = all {
    not(ended),
    (commit < maxCommit),
    panelOn,
    {
      val spot = (if ((place == InPanel)) InWindow else InPanel)
      {
        val w = programCommit(touch(true, true, false, (spot == InPanel)), panelOn, spot, value)
        all {
          place' = spot,
          commit' = (commit + 1),
          madeCommit' = true,
          lastResults' = [],
          asked' = 0,
          reported' = noneReported,
          viewCommit' = w.vcommit,
          sees' = w.sees,
          shown' = w.shown,
          conflict' = w.conflict,
          owed' = w.owed,
          frames' = w.frames,
        }
      }
    },
    ended' = ended,
    value' = value,
    panelOn' = panelOn,
    fieldAt' = fieldAt,
    fullChange' = fullChange,
    miniChange' = miniChange,
    mirrors' = mirrors,
    used' = used,
    link' = link,
    shape' = shape,
    outbox' = outbox,
    reports' = reports,
    writers' = writers,
    strays' = strays,
    fault' = fault,
  }
  /// The program changes the value itself: every mirror with a field has the op.
  action commitValue(x: int): bool = all {
    not(ended),
    (commit < maxCommit),
    (x != value),
    if ((mounted or Compact.in(mirrors))) {
      val w = programCommit(views.mapBy((k => (if (inTree(k)) { touched: true, told: [x], fresh: false } else nothing))), panelOn, place, x)
      val c = { atCommit: (commit + 1), authors: Set(0) }
      all {
        value' = x,
        fullChange' = (if (mounted) c else fullChange),
        miniChange' = (if (Compact.in(mirrors)) c else miniChange),
        commit' = (commit + 1),
        madeCommit' = true,
        lastResults' = [],
        asked' = 0,
        reported' = noneReported,
        viewCommit' = w.vcommit,
        sees' = w.sees,
        shown' = w.shown,
        conflict' = w.conflict,
        owed' = w.owed,
        frames' = w.frames,
      }
    } else all {
      value' = x,
      frames' = quietFrames,
      lastResults' = [],
      asked' = 0,
      reported' = noneReported,
      madeCommit' = false,
      conflict' = conflict,
      sees' = sees,
      commit' = commit,
      fullChange' = fullChange,
      miniChange' = miniChange,
      viewCommit' = viewCommit,
      shown' = shown,
      owed' = owed,
    },
    ended' = ended,
    panelOn' = panelOn,
    place' = place,
    fieldAt' = fieldAt,
    mirrors' = mirrors,
    used' = used,
    link' = link,
    shape' = shape,
    outbox' = outbox,
    reports' = reports,
    writers' = writers,
    strays' = strays,
    fault' = fault,
  }
  /// UV the end of a run, V16, V17: one last frame that empties the tree of each connected view, with no commit of its own; then every view is given up, the away ones too.
  action quit = all {
    not(ended),
    views.exists((k => live(k))),
    ended' = true,
    link' = views.mapBy((k => (if (((fault == EndKeepsAway) and (link.get(k) == Away))) Away else Detached))),
    mirrors' = (if ((fault == MirrorKept)) mirrors else mirrors.exclude(Set(Compact))),
    sees' = views.mapBy((k => (sees.get(k) and (link.get(k) != Connected)))),
    shown' = views.mapBy((k => (if ((link.get(k) == Connected)) 0 else shown.get(k)))),
    conflict' = conflict.filter((k => (link.get(k) != Connected))),
    frames' = views.mapBy((k => (if ((link.get(k) == Connected)) [{ kind: End, atCommit: commit, touched: ((shape.get(k) != Panel) or panelOn), told: [] }] else []))),
    lastResults' = [],
    asked' = 0,
    reported' = noneReported,
    madeCommit' = false,
    commit' = commit,
    value' = value,
    panelOn' = panelOn,
    place' = place,
    fieldAt' = fieldAt,
    fullChange' = fullChange,
    miniChange' = miniChange,
    used' = used,
    shape' = shape,
    viewCommit' = viewCommit,
    owed' = owed,
    outbox' = outbox,
    reports' = reports,
    writers' = writers,
    strays' = strays,
    fault' = fault,
  }
  /// UV frames: a connected view is on the run's commit after every commit.
  val connectedIsCurrent = views.forall((k => (link.get(k) == Connected).implies((viewCommit.get(k) == commit))))
  /// V6: one frame for an attach or a return, one for a commit, and no other.
  val aFramePerCommit = (ended or views.forall((k => (frames.get(k).length() == ((if ((k == asked)) 1 else 0) + (if ((madeCommit and (link.get(k) == Connected))) 1 else 0))))))
  /// The tree of a connected view is the run's: the field is there when its mirror has it in what the view shows, with the program's value, unless a refused report left another one.
  val viewsAgree = views.forall((k => ((link.get(k) != Connected) or (sees.get(k).iff(inTree(k)) and (not(sees.get(k)) or k.in(conflict) or (shown.get(k) == value))))))
  /// UV reported values: no view is sent an op for a value it reported.
  val noEchoToReporter = views.forall((k => ((reported.get(k) == 0) or not(madeCommit) or (link.get(k) != Connected) or (frames.get(k).length() == 0) or (frames.get(k).nth((frames.get(k).length() - 1)).told.select((x => (x == reported.get(k)))).length() == 0))))
  /// UV the end of a run, 2: after the end no link is other than :detached.
  val endDetachesAll = (not(ended) or views.forall((k => (link.get(k) == Detached))))
  /// V9: no event is applied to a node that is not in the sender's tree.
  val onlyOwnNodes = (strays == 0)
  /// V25, V26: a view that may only read never changes the value.
  val readersChangeNothing = readers.forall((k => not(k.in(writers))))
  /// UV mirrors: the mirror of a class is there exactly while a view of it is.
  val mirrorPerClassInUse = Compact.in(mirrors).iff(views.exists((k => ((link.get(k) != Detached) and compactP(k)))))
  def answeredWith(s: Status): bool = (lastResults.select((r => (r == s))).length() > 0)
  /// The last action brought a view back, with an outbox.
  val back = ((asked != 0) and (lastResults.length() > 0))
  val sawOutside = (back and answeredWith(RefusedGone) and mounted and (fieldAt == 1))
  val sawDenied = answeredWith(RefusedDenied)
  val sawStaleValue = (back and answeredWith(RefusedStale) and (frames.get(asked).nth(0).kind == Ops))
  val sawTwoValues = views.exists((k => 0.to((frames.get(k).length() - 1)).exists((i => (frames.get(k).nth(i).told.length() > 1)))))
  val sawFreshField = ((asked != 0) and sees.get(asked) and (shape.get(asked) == Panel) and (value > 0) and (frames.get(asked).nth(0).kind == Ops) and (frames.get(asked).nth(0).told.length() == 0) and frames.get(asked).nth(0).touched)
  val sawOwedWhileAway = ((asked != 0) and (frames.get(asked).nth(0).told.length() > 0))
  val sawTreeFrame = (back and (frames.get(asked).nth(0).kind == Tree))
  val sawEndWithAway = (ended and used.exists((k => ((frames.get(k).length() == 0) and (viewCommit.get(k) < commit) and sees.get(k)))))
  val sawMirrorDropped = (not(ended) and not(Compact.in(mirrors)) and used.exists((k => compactP(k))))
  val sawSilentReport = ((lastResults == [Applied]) and not(madeCommit))
  /// A value reported in the :COMPACT mirror is a commit for its other view alone.
  val sawMirrorEcho = (madeCommit and not(mounted) and views.exists((k => ((reported.get(k) != 0) and compactP(k)))))
  action faultyInit = {
    nondet f = Set(FrameSkipped, IdleFrame, EchoLost, EchoToReporter, EndKeepsAway, OutsideApplied, DeniedApplied, MirrorKept).oneOf()
    all {
      commit' = 1,
      ended' = false,
      value' = 0,
      panelOn' = true,
      place' = InPanel,
      fieldAt' = 1,
      fullChange' = { atCommit: 0, authors: Set() },
      miniChange' = { atCommit: 0, authors: Set() },
      mirrors' = Set(Whole),
      used' = Set(),
      link' = views.mapBy((k => Detached)),
      shape' = views.mapBy((k => Whole)),
      viewCommit' = views.mapBy((k => 0)),
      sees' = views.mapBy((k => false)),
      shown' = views.mapBy((k => 0)),
      conflict' = Set(),
      owed' = views.mapBy((k => { touched: false, told: [], fresh: false })),
      outbox' = views.mapBy((k => [])),
      reports' = views.mapBy((k => 0)),
      frames' = views.mapBy((k => [])),
      lastResults' = [],
      asked' = 0,
      reported' = views.mapBy((k => 0)),
      madeCommit' = false,
      writers' = Set(),
      strays' = 0,
      fault' = f,
    }
  }
  action step = {
    nondet v = views.oneOf()
    nondet u = views.oneOf()
    nondet x = 1.to(2).oneOf()
    nondet y = 1.to(2).oneOf()
    nondet how = Set(Whole, Panel, Compact).oneOf()
    any {
      attachView(v, how),
      dropView(v),
      returnView(v),
      closeView(v),
      report(v, x),
      race(v, u, x, y),
      commitTitle,
      commitMini,
      togglePanel,
      moveField,
      commitValue(x),
      quit,
    }
  }
  /// The same model with only the actions a trip away needs, so that a random run makes more of them.
  action awayStep = {
    nondet v = views.oneOf()
    nondet x = 1.to(2).oneOf()
    nondet how = Set(Whole, Panel, Compact).oneOf()
    any {
      attachView(v, how),
      dropView(v),
      returnView(v),
      report(v, x),
      moveField,
      commitTitle,
      commitValue(x),
    }
  }
}

module UiViewsTest {
  import UiViews(views = Set(1, 2, 3), readers = Set(3), maxCommit = 6, maxReports = 2, history = 2).*
  run theReporterGetsNoEchoTest = init.then(attachView(1, Whole)).then(attachView(2, Panel)).then(report(1, 2)).expect(((commit == 2) and (frames.get(1) == [{ kind: Ops, atCommit: 2, touched: false, told: [] }]) and (frames.get(2) == [{ kind: Ops, atCommit: 2, touched: true, told: [2] }])))
  run theLastReportOfABatchWinsTest = init.then(attachView(1, Whole)).then(attachView(2, Whole)).then(race(1, 2, 1, 2)).expect(((commit == 2) and (value == 2) and (shown.get(1) == 2) and (frames.get(1).nth(0).told == [2]) and (frames.get(2).nth(0).told == [])))
  run anotherMirrorLearnsThroughTheModelTest = init.then(attachView(1, Compact)).then(attachView(2, Panel)).then(report(1, 2)).expect(((commit == 2) and (shown.get(2) == 2) and (frames.get(2).nth(0).told == [2])))
  run aNodeOutsideTheSubtreeIsGoneTest = init.then(attachView(1, Panel)).then(dropView(1)).then(report(1, 1)).then(moveField).then(returnView(1)).expect(((lastResults == [RefusedGone]) and (strays == 0) and not(sees.get(1))))
  run aReaderIsDeniedTest = init.then(attachView(3, Whole)).then(report(3, 1)).expect(((lastResults == [RefusedDenied]) and (value == 0) and (commit == 1) and 3.in(conflict)))
  run aQuietMirrorMakesNoCommitTest = init.then(attachView(1, Whole)).then(commitMini).expect(((commit == 1) and (frames.get(1) == [])))
  run theEndEmptiesAndDetachesTest = init.then(attachView(1, Whole)).then(attachView(2, Compact)).then(dropView(2)).then(quit).expect((ended and (link.get(1) == Detached) and (link.get(2) == Detached) and (frames.get(1).nth(0).kind == End) and (frames.get(2).length() == 0) and sees.get(2)))
}
