module UiDrops {
  const views: Set[int]
  const maxCommit: int
  const maxDrops: int
  const history: int
  type Link = Connected | Away
  type Spot = Desk | Vault
  type Status = Queued | Applied | Ignored | RefusedGone | RefusedDenied | RefusedStale | RefusedItself | RefusedLocked | RefusedNoSource | RefusedNotDraggable
  type Fault = None | UnnamedPasses | OtherSourcePasses | RulesWhenMade | DroppedOnItself | FollowsARemount | ForeignSource | OutsideTarget | AccessWhenMade | OldDropApplied
  type Drop = { card: int, from: int, source: int, target: int, made: int, wasOff: bool, wasAllowed: bool }
  type Judgement = { by: int, drop: Drop, queued: bool, said: Status, there: bool, given: bool, off: bool, shown: bool, allowed: bool, late: bool }
  type Note = { by: int, card: int }
  var ruled: bool
  var commit: int
  var births: int
  var at: (int -> int)
  var lastAt: (int -> int)
  var off: Set[int]
  var spot: Spot
  var link: (int -> Link)
  var viewCommit: (int -> int)
  var shows: (int -> (int -> int))
  var given: (int -> Set[int])
  var outbox: (int -> List[Drop])
  var drops: int
  var taken: List[Note]
  var lastResults: List[Status]
  var judged: List[Judgement]
  var fault: Fault
  val nodes = 1.to(3)
  /// The tree WHO is shown has the place of node N: view 2 has the desk alone.
  def inPart(who: int, n: int, place: Spot): bool = ((who != 2) or (n == 2) or ((n == 3) and (place == Desk)))
  /// Access per view: view 1 may drop on the desk only. The display and agents are no views.
  def may(who: int, place: Spot): bool = ((who != 1) or (place == Desk))
  def treeFor(who: int, now: (int -> int), place: Spot): (int -> int) = nodes.mapBy((n => (if (inPart(who, n, place)) now.get(n) else 0)))
  def birthsIn(tree: (int -> int)): Set[int] = nodes.map((n => tree.get(n))).filter((b => (b != 0)))
  /// The source is mounted, or the drop names no node.
  def thereP(d: Drop): bool = (not(d.from.in(nodes)) or (at.get(d.from) == d.source))
  /// Row 2: a node that is named must be mounted, and in the tree of the view that names it.
  def sourceFound(who: int, d: Drop): bool = (not(d.from.in(nodes)) or ((thereP(d) or ((fault == FollowsARemount) and (at.get(d.from) != 0))) and (inPart(who, d.from, spot) or (fault == ForeignSource))))
  /// Row 3: the source is named and drags the payload, or it is outside.
  def sourceKnown(d: Drop): bool = ((d.from == 4) or (d.from == d.card) or ((fault == UnnamedPasses) and (d.from == 0)) or ((fault == OtherSourcePasses) and (d.from != 0)))
  /// A source that is no node first, before any rule. Then the event rules, lowest rank first: 10 :gone (the target), 15 :denied, 20 :stale, 45 :drop (on itself) and the program's :locked, 46 :drop-source.
  def verdict(who: int, d: Drop, queued: bool): Status = (if ((not(sourceFound(who, d)) or (at.get(3) != d.target) or not((inPart(who, 3, spot) or (fault == OutsideTarget))))) RefusedGone else (if (not((if ((queued and (fault == AccessWhenMade))) d.wasAllowed else may(who, spot)))) RefusedDenied else (if (((d.made < (commit - history)) and (fault != OldDropApplied))) RefusedStale else (if (((d.from == 3) and (fault != DroppedOnItself))) RefusedItself else (if ((ruled and (if ((queued and (fault == RulesWhenMade))) d.wasOff else d.from.in(off)))) RefusedLocked else (if ((ruled and not(sourceKnown(d)))) RefusedNoSource else Applied))))))
  /// One drop. A view that is back has its frame before its drops are judged, so what that frame shows it was sent: a handle it guessed while it was away, of a node that came meanwhile, is not told from one it knows.
  def judge(acc: List[Judgement], who: int, d: Drop, queued: bool): List[Judgement] = acc.append({ by: who, drop: d, queued: queued, said: verdict(who, d, queued), there: thereP(d), given: (not(who.in(views)) or not(d.from.in(nodes)) or d.source.in(given.get(who).union(birthsIn(treeFor(who, at, spot))))), off: d.from.in(off), shown: ((at.get(3) == d.target) and inPart(who, 3, spot)), allowed: may(who, spot), late: (d.made < (commit - history)) })
  def saidIn(l: List[Judgement]): List[Status] = l.foldl([], ((acc, j) => acc.append(j.said)))
  /// The program hears the drops that are applied.
  def heardIn(l: List[Judgement]): List[Note] = l.foldl(taken, ((acc, j) => (if ((j.said == Applied)) acc.append({ by: j.by, card: j.drop.card }) else acc)))
  def dropOf(card: int, from: int, source: int, target: int, made: int, who: int): Drop = { card: card, from: from, source: source, target: target, made: made, wasOff: from.in(off), wasAllowed: may(who, spot) }
  /// The handle a sender with TREE names for node N: the one it shows, else the last one there was.
  def handleFor(n: int, tree: (int -> int)): int = (if (n.in(nodes)) (if ((tree.get(n) != 0)) tree.get(n) else lastAt.get(n)) else 0)
  action init = all {
    ruled' = false,
    commit' = 1,
    births' = 3,
    at' = 1.to(3).mapBy((n => n)),
    lastAt' = 1.to(3).mapBy((n => n)),
    off' = Set(),
    spot' = Desk,
    link' = views.mapBy((v => Connected)),
    viewCommit' = views.mapBy((v => 1)),
    shows' = views.mapBy((v => 1.to(3).mapBy((n => (if (((v == 2) and (n == 1))) 0 else n))))),
    given' = views.mapBy((v => (if ((v == 2)) Set(2, 3) else Set(1, 2, 3)))),
    outbox' = views.mapBy((v => [])),
    drops' = 0,
    taken' = [],
    lastResults' = [],
    judged' = [],
    fault' = None,
  }
  /// A view drops the payload of N on the bin it shows, and names M as the source. Connected: judged at once. Away: it waits (offline rule :queue).
  action dropOnBin(v: int, n: int, m: int): bool = all {
    v.in(views),
    n.in(nodes),
    m.in(0.to(3)),
    (drops < maxDrops),
    (shows.get(v).get(3) != 0),
    {
      val d = dropOf(n, m, handleFor(m, shows.get(v)), shows.get(v).get(3), viewCommit.get(v), v)
      if ((link.get(v) == Away)) all {
        outbox' = outbox.put(v, outbox.get(v).append(d)),
        drops' = (drops + 1),
        lastResults' = [Queued],
        judged' = [],
        taken' = taken,
      } else all {
        {
          val l = judge([], v, d, false)
          all {
            drops' = (drops + 1),
            judged' = l,
            lastResults' = saidIn(l),
            taken' = heardIn(l),
          }
        },
        outbox' = outbox,
      }
    },
    ruled' = ruled,
    commit' = commit,
    births' = births,
    at' = at,
    lastAt' = lastAt,
    off' = off,
    spot' = spot,
    link' = link,
    viewCommit' = viewCommit,
    shows' = shows,
    given' = given,
    fault' = fault,
  }
  /// UI-ACT :DROP. The run reads the payload from the source, so the two cannot differ; a source that is not there is :not-draggable.
  action agentDrop(n: int): bool = all {
    n.in(nodes),
    (drops < maxDrops),
    if ((at.get(n) == 0)) all {
      drops' = (drops + 1),
      judged' = [],
      lastResults' = [RefusedNotDraggable],
      taken' = taken,
    } else {
      val l = judge([], 3, dropOf(n, n, at.get(n), at.get(3), commit, 3), false)
      all {
        drops' = (drops + 1),
        judged' = l,
        lastResults' = saidIn(l),
        taken' = heardIn(l),
      }
    },
    ruled' = ruled,
    commit' = commit,
    births' = births,
    at' = at,
    lastAt' = lastAt,
    off' = off,
    spot' = spot,
    link' = link,
    viewCommit' = viewCommit,
    shows' = shows,
    given' = given,
    outbox' = outbox,
    fault' = fault,
  }
  /// The display is told no reason.
  def forDisplay(s: Status): Status = (if ((s == Applied)) Applied else Ignored)
  /// The run's own display, which names its source in *UI-DROP-SOURCE*.
  action displayDrop(n: int, m: int): bool = all {
    n.in(nodes),
    m.in(0.to(3)),
    (drops < maxDrops),
    {
      val l = judge([], 0, dropOf(n, m, handleFor(m, at), at.get(3), commit, 0), false)
      all {
        drops' = (drops + 1),
        judged' = l,
        taken' = heardIn(l),
        lastResults' = [forDisplay(saidIn(l).nth(0))],
      }
    },
    ruled' = ruled,
    commit' = commit,
    births' = births,
    at' = at,
    lastAt' = lastAt,
    off' = off,
    spot' = spot,
    link' = link,
    viewCommit' = viewCommit,
    shows' = shows,
    given' = given,
    outbox' = outbox,
    fault' = fault,
  }
  /// Something from outside the program, dropped on the bin of the display: a payload of no node, CARD 0.
  action outsideDrop = all {
    (drops < maxDrops),
    {
      val l = judge([], 0, dropOf(0, 4, 0, at.get(3), commit, 0), false)
      all {
        drops' = (drops + 1),
        judged' = l,
        taken' = heardIn(l),
        lastResults' = [forDisplay(saidIn(l).nth(0))],
      }
    },
    ruled' = ruled,
    commit' = commit,
    births' = births,
    at' = at,
    lastAt' = lastAt,
    off' = off,
    spot' = spot,
    link' = link,
    viewCommit' = viewCommit,
    shows' = shows,
    given' = given,
    outbox' = outbox,
    fault' = fault,
  }
  action leave(v: int): bool = all {
    v.in(views),
    (link.get(v) == Connected),
    link' = link.put(v, Away),
    lastResults' = [],
    judged' = [],
    ruled' = ruled,
    commit' = commit,
    births' = births,
    at' = at,
    lastAt' = lastAt,
    off' = off,
    spot' = spot,
    viewCommit' = viewCommit,
    shows' = shows,
    given' = given,
    outbox' = outbox,
    drops' = drops,
    taken' = taken,
    fault' = fault,
  }
  /// The view is back: its frame first, then the drops that waited, in order.
  action comeBack(v: int): bool = all {
    v.in(views),
    (link.get(v) == Away),
    {
      val l = outbox.get(v).foldl([], ((acc, d) => judge(acc, v, d, true)))
      val tree = treeFor(v, at, spot)
      all {
        link' = link.put(v, Connected),
        viewCommit' = viewCommit.put(v, commit),
        shows' = shows.put(v, tree),
        given' = given.put(v, given.get(v).union(birthsIn(tree))),
        outbox' = outbox.put(v, []),
        judged' = l,
        lastResults' = saidIn(l),
        taken' = heardIn(l),
      }
    },
    ruled' = ruled,
    commit' = commit,
    births' = births,
    at' = at,
    lastAt' = lastAt,
    off' = off,
    spot' = spot,
    drops' = drops,
    fault' = fault,
  }
  def treesAfter(now: (int -> int), place: Spot): (int -> (int -> int)) = views.mapBy((v => (if ((link.get(v) == Connected)) treeFor(v, now, place) else shows.get(v))))
  def givenAfter(now: (int -> int), place: Spot): (int -> Set[int]) = views.mapBy((v => (if ((link.get(v) == Connected)) given.get(v).union(birthsIn(treeFor(v, now, place))) else given.get(v))))
  val commitsAfter = views.mapBy((v => (if ((link.get(v) == Connected)) (commit + 1) else viewCommit.get(v))))
  /// Another node takes the place of N, as with a new key.
  action remount(n: int): bool = all {
    n.in(nodes),
    (commit < maxCommit),
    (at.get(n) != 0),
    {
      val now = at.put(n, (births + 1))
      all {
        commit' = (commit + 1),
        births' = (births + 1),
        at' = now,
        lastAt' = lastAt.put(n, (births + 1)),
        shows' = treesAfter(now, spot),
        given' = givenAfter(now, spot),
        viewCommit' = commitsAfter,
        lastResults' = [],
        judged' = [],
      }
    },
    ruled' = ruled,
    off' = off,
    spot' = spot,
    link' = link,
    outbox' = outbox,
    drops' = drops,
    taken' = taken,
    fault' = fault,
  }
  /// A card goes, or comes back as another node.
  action toggleCard(n: int): bool = all {
    n.in(1.to(2)),
    (commit < maxCommit),
    {
      val now = at.put(n, (if ((at.get(n) == 0)) (births + 1) else 0))
      all {
        commit' = (commit + 1),
        births' = (if ((at.get(n) == 0)) (births + 1) else births),
        at' = now,
        lastAt' = (if ((at.get(n) == 0)) lastAt.put(n, (births + 1)) else lastAt),
        shows' = treesAfter(now, spot),
        given' = givenAfter(now, spot),
        viewCommit' = commitsAfter,
        lastResults' = [],
        judged' = [],
      }
    },
    ruled' = ruled,
    off' = off,
    spot' = spot,
    link' = link,
    outbox' = outbox,
    drops' = drops,
    taken' = taken,
    fault' = fault,
  }
  /// A card is switched off, or on again; it stays the node it is.
  action switchCard(n: int): bool = all {
    n.in(1.to(2)),
    (commit < maxCommit),
    (at.get(n) != 0),
    commit' = (commit + 1),
    off' = (if (n.in(off)) off.exclude(Set(n)) else off.union(Set(n))),
    viewCommit' = commitsAfter,
    lastResults' = [],
    judged' = [],
    ruled' = ruled,
    births' = births,
    at' = at,
    lastAt' = lastAt,
    spot' = spot,
    link' = link,
    shows' = shows,
    given' = given,
    outbox' = outbox,
    drops' = drops,
    taken' = taken,
    fault' = fault,
  }
  /// The bin moves between the desk and the vault, and keeps its handle.
  action moveBin = all {
    (commit < maxCommit),
    {
      val place = (if ((spot == Desk)) Vault else Desk)
      all {
        commit' = (commit + 1),
        spot' = place,
        shows' = treesAfter(at, place),
        given' = givenAfter(at, place),
        viewCommit' = commitsAfter,
        lastResults' = [],
        judged' = [],
      }
    },
    ruled' = ruled,
    births' = births,
    at' = at,
    lastAt' = lastAt,
    off' = off,
    link' = link,
    outbox' = outbox,
    drops' = drops,
    taken' = taken,
    fault' = fault,
  }
  /// BAD: the places in JUDGED of what must not be; none of them was applied.
  def noneApplied(bad: Set[int]): bool = bad.forall((i => (judged.nth(i).said != Applied)))
  val places = 0.to((maxDrops - 1)).filter((i => (i < judged.length())))
  /// Row 3: where the program has a rule about drops, one that names no source is not applied.
  val rulesNeedASource = noneApplied(places.filter((i => (ruled and (judged.nth(i).drop.from == 0)))))
  /// Row 3: where the program has a rule about drops, a node that is named drags what is dropped.
  val sourceDragsThePayload = noneApplied(places.filter((i => {
    val d = judged.nth(i).drop
    (ruled and d.from.in(nodes) and (d.from != d.card))
  })))
  /// Row 1: no drop is applied that the program's rule refuses for its source, as the source is when the drop is judged.
  val lockedStays = noneApplied(places.filter((i => (ruled and judged.nth(i).off))))
  /// Row 1, the default rule: a node is not dropped on itself, in any program.
  val notOnItself = noneApplied(places.filter((i => (judged.nth(i).drop.from == 3))))
  /// Row 2: a drop does not come from a node that is gone, also not from the one in its place.
  val sourceIsMounted = noneApplied(places.filter((i => not(judged.nth(i).there))))
  /// Row 2: no view drops a node it was never sent.
  val sourceWasSent = noneApplied(places.filter((i => not(judged.nth(i).given))))
  /// V9: a view drops on a node of its own tree.
  val targetIsShown = noneApplied(places.filter((i => not(judged.nth(i).shown))))
  /// V26: access is asked when the drop is judged, wherever the bin was when it was made.
  val accessWhenItLands = noneApplied(places.filter((i => not(judged.nth(i).allowed))))
  /// UD :stale: a drop older than the commits the run keeps is not applied.
  val keptCommitsOnly = noneApplied(places.filter((i => judged.nth(i).late)))
  def saidOf(s: Status, queued: bool): Set[int] = places.filter((i => ((judged.nth(i).said == s) and (judged.nth(i).queued == queued))))
  def fromOf(i: int): int = judged.nth(i).drop.from
  def namedWell(i: int): bool = ((fromOf(i) != 0) and (fromOf(i) == judged.nth(i).drop.card))
  val sawQueuedApplied = saidOf(Applied, true).exists((i => (ruled and namedWell(i))))
  val sawSourceRemounted = saidOf(RefusedGone, true).exists((i => (namedWell(i) and not(judged.nth(i).there) and judged.nth(i).shown and (at.get(fromOf(i)) != 0))))
  val sawSourceRemoved = saidOf(RefusedGone, true).exists((i => (namedWell(i) and not(judged.nth(i).there) and judged.nth(i).shown and (at.get(fromOf(i)) == 0))))
  val sawBinRemounted = saidOf(RefusedGone, true).exists((i => (namedWell(i) and judged.nth(i).there and (judged.nth(i).drop.target != at.get(3)))))
  val sawBinOutOfSight = saidOf(RefusedGone, true).exists((i => (namedWell(i) and (fromOf(i) != 3) and judged.nth(i).there and (judged.nth(i).drop.target == at.get(3)))))
  val sawAccessLost = saidOf(RefusedDenied, true).exists((i => (namedWell(i) and judged.nth(i).drop.wasAllowed)))
  val sawLockedWhileAway = saidOf(RefusedLocked, true).exists((i => (namedWell(i) and not(judged.nth(i).drop.wasOff))))
  val sawTooOld = saidOf(RefusedStale, true).exists((i => namedWell(i)))
  /// A connected view names a node that is mounted and that it was never sent.
  val sawForeign = saidOf(RefusedGone, false).exists((i => (judged.nth(i).there and not(judged.nth(i).given))))
  val sawWithoutSource = saidOf(RefusedNoSource, false).exists((i => (fromOf(i) == 0)))
  val sawOtherSource = saidOf(RefusedNoSource, false).exists((i => fromOf(i).in(1.to(2))))
  /// No rule about drops: a view's drop without a source is applied (ui-protocol#112).
  val sawUnjudged = saidOf(Applied, false).exists((i => ((fromOf(i) == 0) and judged.nth(i).by.in(views))))
  /// No rule about drops: a card that is switched off can be dropped.
  val sawSwitchedOff = saidOf(Applied, false).exists((i => (not(ruled) and namedWell(i) and judged.nth(i).off)))
  val sawItself = saidOf(RefusedItself, false).exists((i => (not(ruled) and judged.nth(i).by.in(views))))
  val sawAgentRefused = (lastResults == [RefusedNotDraggable])
  val sawDisplayRefused = saidOf(RefusedLocked, false).exists((i => (judged.nth(i).by == 0)))
  val sawFromOutside = saidOf(Applied, false).exists((i => (ruled and (fromOf(i) == 4))))
  action startWith(f: Fault, r: bool): bool = all {
    ruled' = r,
    commit' = 1,
    births' = 3,
    at' = 1.to(3).mapBy((n => n)),
    lastAt' = 1.to(3).mapBy((n => n)),
    off' = Set(),
    spot' = Desk,
    link' = views.mapBy((v => Connected)),
    viewCommit' = views.mapBy((v => 1)),
    shows' = views.mapBy((v => 1.to(3).mapBy((n => (if (((v == 2) and (n == 1))) 0 else n))))),
    given' = views.mapBy((v => (if ((v == 2)) Set(2, 3) else Set(1, 2, 3)))),
    outbox' = views.mapBy((v => [])),
    drops' = 0,
    taken' = [],
    lastResults' = [],
    judged' = [],
    fault' = f,
  }
  /// A program with a rule about drops, or one without.
  action anyInit = {
    nondet r = Set(true, false).oneOf()
    startWith(None, r)
  }
  action faultyInit = {
    nondet f = Set(UnnamedPasses, OtherSourcePasses, RulesWhenMade, DroppedOnItself, FollowsARemount, ForeignSource, OutsideTarget, AccessWhenMade, OldDropApplied).oneOf()
    nondet r = Set(true, false).oneOf()
    startWith(f, r)
  }
  action step = {
    nondet v = views.oneOf()
    nondet n = 1.to(3).oneOf()
    any {
      {
        nondet m = Set(n).oneOf()
        any {
          dropOnBin(v, n, m),
          displayDrop(n, m),
        }
      },
      {
        nondet m = 0.to(3).oneOf()
        any {
          dropOnBin(v, n, m),
          displayDrop(n, m),
        }
      },
      leave(v),
      comeBack(v),
      agentDrop(n),
      outsideDrop,
      remount(n),
      toggleCard(n),
      switchCard(n),
      moveBin,
    }
  }
  /// The same model with views alone, that drag what they show and name it: a random run has more drops that wait, and a wire can say them all.
  action awayStep = {
    nondet v = views.oneOf()
    nondet n = 1.to(3).oneOf()
    any {
      {
        nondet m = Set(n).filter((x => (shows.get(v).get(x) != 0))).oneOf()
        dropOnBin(v, n, m)
      },
      leave(v),
      comeBack(v),
      remount(n),
      toggleCard(n),
      switchCard(n),
      moveBin,
    }
  }
}

module UiDropsTest {
  import UiDrops(views = Set(1, 2), maxCommit = 6, maxDrops = 4, history = 2).*
  run aQueuedDropIsAppliedTest = init.then(leave(1)).then(dropOnBin(1, 1, 1)).then(comeBack(1)).expect(((lastResults == [Applied]) and (taken == [{ by: 1, card: 1 }])))
  run aDropDoesNotFollowARemountTest = init.then(leave(1)).then(dropOnBin(1, 1, 1)).then(remount(1)).then(comeBack(1)).expect(((lastResults == [RefusedGone]) and (taken == [])))
  run accessIsAskedWhenItLandsTest = init.then(leave(1)).then(dropOnBin(1, 1, 1)).then(moveBin).then(comeBack(1)).expect((lastResults == [RefusedDenied]))
  run aViewNamesNoNodeOfAnotherTest = init.then(dropOnBin(2, 1, 1)).expect((lastResults == [RefusedGone]))
  run withoutARuleNoSourceIsNeededTest = init.then(dropOnBin(1, 1, 0)).expect((lastResults == [Applied]))
  run aRuleNeedsTheSourceTest = startWith(None, true).then(dropOnBin(1, 1, 0)).then(switchCard(1)).then(dropOnBin(1, 1, 1)).expect(((lastResults == [RefusedLocked]) and (taken == [])))
}
