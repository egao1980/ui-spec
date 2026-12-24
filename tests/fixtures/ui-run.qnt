module UiRun {
  const views: Set[int]
  const maxCommit: int
  const maxEvents: int
  const history: int
  type Link = Connected | Away | Detached
  type Status = NoResult | Queued | Applied | RefusedGone | RefusedStale | RefusedDetached
  type Frame = NoFrame | OpsFrame | TreeFrame
  type Delivery = { remembered: (int -> Status), applied: List[int], out: List[Status] }
  var commit: int
  var remountAt: int
  var handlerAt: int
  var pending: bool
  var awaited: bool
  var cancels: int
  var used: Set[int]
  var givenUp: Set[int]
  var reattached: Set[int]
  var lagging: Set[int]
  var link: (int -> Link)
  var viewCommit: (int -> int)
  var nextId: (int -> int)
  var madeAt: (int -> (int -> int))
  var outbox: (int -> List[int])
  var results: (int -> (int -> Status))
  var remembered: (int -> (int -> Status))
  var applied: (int -> List[int])
  var late: int
  var lastResults: List[Status]
  var lastFrame: Frame
  val eventIds = 1.to(maxEvents)
  /// UD events 4-5, D7, D8: :gone before :stale; an event older than the kept commits is :stale.
  def judge(made: int): Status = (if ((made < remountAt)) RefusedGone else (if (((made < handlerAt) or (made < (commit - history)))) RefusedStale else Applied))
  /// UD events 2, D9: an id the run remembers gets that result and is not applied again.
  def deliverOne(acc: Delivery, made: (int -> int), id: int): Delivery = (if ((acc.remembered.get(id) != NoResult)) acc.with("out", acc.out.append(acc.remembered.get(id))) else {
    val s = judge(made.get(id))
    { remembered: acc.remembered.set(id, s), applied: (if ((s == Applied)) acc.applied.append(id) else acc.applied), out: acc.out.append(s) }
  })
  def deliveryOf(v: int): Delivery = { remembered: remembered.get(v), applied: applied.get(v), out: [] }
  /// The run has not given the view up.
  def live(k: int): bool = (link.get(k) != Detached)
  def noLiveAfter(gone: Set[int]): bool = views.forall((k => (k.in(gone) or not(live(k)))))
  def queuedIds(v: int): Set[int] = outbox.get(v).foldl(Set(), ((s, id) => s.union(Set(id))))
  /// UD headless script: each connected view takes each commit as a frame.
  val commitsSeen = views.mapBy((k => (if (((link.get(k) == Connected) and not(k.in(reattached)))) (commit + 1) else viewCommit.get(k))))
  action init = all {
    commit' = 1,
    remountAt' = 1,
    handlerAt' = 1,
    pending' = false,
    awaited' = false,
    cancels' = 0,
    used' = Set(),
    givenUp' = Set(),
    reattached' = Set(),
    lagging' = Set(),
    link' = views.mapBy((k => Detached)),
    viewCommit' = views.mapBy((k => 0)),
    nextId' = views.mapBy((k => 0)),
    madeAt' = views.mapBy((k => eventIds.mapBy((i => 0)))),
    outbox' = views.mapBy((k => [])),
    results' = views.mapBy((k => eventIds.mapBy((i => NoResult)))),
    remembered' = views.mapBy((k => eventIds.mapBy((i => NoResult)))),
    applied' = views.mapBy((k => [])),
    late' = 0,
    lastResults' = [],
    lastFrame' = NoFrame,
  }
  /// UD views: a new :connected view; it takes the whole tree as its first frame. D2: an id is used once.
  action attachView(v: int): bool = all {
    v.in(views),
    not(v.in(used)),
    used' = used.union(Set(v)),
    link' = link.set(v, Connected),
    viewCommit' = viewCommit.set(v, commit),
    awaited' = (awaited or pending),
    lastResults' = [],
    lastFrame' = TreeFrame,
    commit' = commit,
    remountAt' = remountAt,
    handlerAt' = handlerAt,
    pending' = pending,
    cancels' = cancels,
    givenUp' = givenUp,
    reattached' = reattached,
    lagging' = lagging,
    nextId' = nextId,
    madeAt' = madeAt,
    outbox' = outbox,
    results' = results,
    remembered' = remembered,
    applied' = applied,
    late' = late,
  }
  /// D2: an id is never used again in a run. A given-up id that attaches again changes nothing.
  action reattachView(v: int): bool = all {
    v.in(givenUp),
    not(v.in(reattached)),
    lastResults' = [],
    lastFrame' = NoFrame,
    commit' = commit,
    remountAt' = remountAt,
    handlerAt' = handlerAt,
    pending' = pending,
    awaited' = awaited,
    cancels' = cancels,
    used' = used,
    givenUp' = givenUp,
    reattached' = reattached,
    lagging' = lagging,
    link' = link,
    viewCommit' = viewCommit,
    nextId' = nextId,
    madeAt' = madeAt,
    outbox' = outbox,
    results' = results,
    remembered' = remembered,
    applied' = applied,
    late' = late,
  }
  /// Not the contract: ui-protocol 0.4.0 as built (ui-protocol#18, 1). The given-up id becomes a new view with nothing remembered.
  action reattachFresh(v: int): bool = all {
    v.in(givenUp),
    not(v.in(reattached)),
    reattached' = reattached.union(Set(v)),
    link' = link.set(v, Connected),
    remembered' = remembered.set(v, eventIds.mapBy((i => NoResult))),
    lastResults' = [],
    lastFrame' = NoFrame,
    commit' = commit,
    remountAt' = remountAt,
    handlerAt' = handlerAt,
    pending' = pending,
    awaited' = awaited,
    cancels' = cancels,
    used' = used,
    givenUp' = givenUp,
    lagging' = lagging,
    viewCommit' = viewCommit,
    nextId' = nextId,
    madeAt' = madeAt,
    outbox' = outbox,
    results' = results,
    applied' = applied,
    late' = late,
  }
  /// UD views: the link dropped.
  action dropView(v: int): bool = all {
    v.in(used),
    (link.get(v) == Connected),
    not(v.in(reattached)),
    link' = link.set(v, Away),
    lagging' = lagging.exclude(Set(v)),
    lastResults' = [],
    lastFrame' = NoFrame,
    commit' = commit,
    remountAt' = remountAt,
    handlerAt' = handlerAt,
    pending' = pending,
    awaited' = awaited,
    cancels' = cancels,
    used' = used,
    givenUp' = givenUp,
    reattached' = reattached,
    viewCommit' = viewCommit,
    nextId' = nextId,
    madeAt' = madeAt,
    outbox' = outbox,
    results' = results,
    remembered' = remembered,
    applied' = applied,
    late' = late,
  }
  /// Offline and reconnect, 1-3: the view says which commit it has and takes the ops or the tree, then sends its outbox in order. A view given up meanwhile stays :detached and its outbox comes back refused.
  action returnView(v: int): bool = all {
    v.in(used),
    not(v.in(reattached)),
    if ((link.get(v) == Detached)) all {
      outbox' = outbox.set(v, []),
      results' = results.set(v, outbox.get(v).foldl(results.get(v), ((m, id) => m.set(id, RefusedDetached)))),
      lastResults' = outbox.get(v).foldl([], ((out, id) => out.append(RefusedDetached))),
      lastFrame' = NoFrame,
      remembered' = remembered,
      lagging' = lagging,
      viewCommit' = viewCommit,
      link' = link,
      applied' = applied,
    } else {
      val d = outbox.get(v).foldl(deliveryOf(v), ((acc, id) => deliverOne(acc, madeAt.get(v), id)))
      all {
        link' = link.set(v, Connected),
        viewCommit' = viewCommit.set(v, commit),
        lagging' = lagging.exclude(Set(v)),
        outbox' = outbox.set(v, []),
        remembered' = remembered.set(v, d.remembered),
        applied' = applied.set(v, d.applied),
        results' = results.set(v, outbox.get(v).foldl(results.get(v), ((m, id) => m.set(id, d.remembered.get(id))))),
        lastResults' = d.out,
        lastFrame' = (if ((viewCommit.get(v) >= (commit - history))) OpsFrame else TreeFrame),
      }
    },
    commit' = commit,
    remountAt' = remountAt,
    handlerAt' = handlerAt,
    pending' = pending,
    awaited' = awaited,
    cancels' = cancels,
    used' = used,
    givenUp' = givenUp,
    reattached' = reattached,
    nextId' = nextId,
    madeAt' = madeAt,
    late' = late,
  }
  /// UD headless script: connected, the event is delivered at once with the next id and the view's commit; away, it waits in the outbox (offline rule :queue).
  action fireEvent(v: int): bool = all {
    v.in(used),
    live(v),
    not(v.in(reattached)),
    (nextId.get(v) < maxEvents),
    {
      val id = (nextId.get(v) + 1)
      val made = madeAt.get(v).set((nextId.get(v) + 1), viewCommit.get(v))
      all {
        all {
          nextId' = nextId.set(v, id),
          madeAt' = madeAt.set(v, made),
          lastFrame' = NoFrame,
        },
        if ((link.get(v) == Connected)) all {
          {
            val d = deliverOne(deliveryOf(v), made, id)
            all {
              remembered' = remembered.set(v, d.remembered),
              applied' = applied.set(v, d.applied),
              results' = results.set(v, results.get(v).set(id, d.remembered.get(id))),
              lastResults' = d.out,
            }
          },
          outbox' = outbox,
        } else all {
          outbox' = outbox.set(v, outbox.get(v).append(id)),
          lastResults' = [Queued],
          results' = results,
          applied' = applied,
          remembered' = remembered,
        },
      }
    },
    commit' = commit,
    remountAt' = remountAt,
    handlerAt' = handlerAt,
    pending' = pending,
    awaited' = awaited,
    cancels' = cancels,
    used' = used,
    givenUp' = givenUp,
    reattached' = reattached,
    lagging' = lagging,
    link' = link,
    viewCommit' = viewCommit,
    late' = late,
  }
  /// UD events 2 and 6, D10: an event sent before is sent again, as it was sent. A view the run does not have gets :detached; an away view that sends is back, with the tree it had.
  action resendEvent(v: int, id: int): bool = all {
    v.in(used),
    id.in(eventIds),
    (results.get(v).get(id) != NoResult),
    if ((link.get(v) == Detached)) all {
      lastResults' = [RefusedDetached],
      lastFrame' = NoFrame,
      late' = late,
      remembered' = remembered,
      lagging' = lagging,
      link' = link,
      applied' = applied,
    } else {
      val d = deliverOne(deliveryOf(v), madeAt.get(v), id)
      all {
        link' = link.set(v, Connected),
        lagging' = (if (((link.get(v) == Away) and (viewCommit.get(v) < commit))) lagging.union(Set(v)) else lagging),
        remembered' = remembered.set(v, d.remembered),
        applied' = applied.set(v, d.applied),
        late' = (if ((v.in(givenUp) and (d.applied.length() > applied.get(v).length()))) (late + 1) else late),
        lastResults' = d.out,
        lastFrame' = NoFrame,
      }
    },
    commit' = commit,
    remountAt' = remountAt,
    handlerAt' = handlerAt,
    pending' = pending,
    awaited' = awaited,
    cancels' = cancels,
    used' = used,
    givenUp' = givenUp,
    reattached' = reattached,
    viewCommit' = viewCommit,
    nextId' = nextId,
    madeAt' = madeAt,
    outbox' = outbox,
    results' = results,
  }
  /// UD giving a view up: closed on purpose. When no view is left, the pending request gets its cancel form, and the program takes the request down (one commit).
  action closeView(v: int): bool = all {
    v.in(used),
    live(v),
    not(v.in(reattached)),
    all {
      link' = link.set(v, Detached),
      givenUp' = givenUp.union(Set(v)),
      lagging' = lagging.exclude(Set(v)),
      lastResults' = [],
      lastFrame' = NoFrame,
    },
    if ((pending and noLiveAfter(Set(v)))) all {
      pending' = false,
      awaited' = false,
      cancels' = (cancels + 1),
      commit' = (commit + 1),
    } else all {
      cancels' = cancels,
      awaited' = awaited,
      pending' = pending,
      commit' = commit,
    },
    remountAt' = remountAt,
    handlerAt' = handlerAt,
    used' = used,
    reattached' = reattached,
    viewCommit' = viewCommit,
    nextId' = nextId,
    madeAt' = madeAt,
    outbox' = outbox,
    results' = results,
    remembered' = remembered,
    applied' = applied,
    late' = late,
  }
  /// D23: the clock passes the away timeout; every view that is away is given up.
  action expireAway = all {
    views.exists((k => (link.get(k) == Away))),
    {
      val gone = views.filter((k => (link.get(k) == Away)))
      all {
        all {
          link' = views.mapBy((k => (if (k.in(gone)) Detached else link.get(k)))),
          givenUp' = givenUp.union(gone),
          lastResults' = [],
          lastFrame' = NoFrame,
        },
        if ((pending and noLiveAfter(gone))) all {
          pending' = false,
          awaited' = false,
          cancels' = (cancels + 1),
          commit' = (commit + 1),
        } else all {
          commit' = commit,
          pending' = pending,
          awaited' = awaited,
          cancels' = cancels,
        },
      }
    },
    remountAt' = remountAt,
    handlerAt' = handlerAt,
    used' = used,
    reattached' = reattached,
    lagging' = lagging,
    viewCommit' = viewCommit,
    nextId' = nextId,
    madeAt' = madeAt,
    outbox' = outbox,
    results' = results,
    remembered' = remembered,
    applied' = applied,
    late' = late,
  }
  /// A commit that leaves the node and its handler alone (D7: another prop).
  action commitPlain = all {
    (commit < maxCommit),
    commit' = (commit + 1),
    viewCommit' = commitsSeen,
    lagging' = Set(),
    lastResults' = [],
    lastFrame' = NoFrame,
    remountAt' = remountAt,
    handlerAt' = handlerAt,
    pending' = pending,
    awaited' = awaited,
    cancels' = cancels,
    used' = used,
    givenUp' = givenUp,
    reattached' = reattached,
    link' = link,
    nextId' = nextId,
    madeAt' = madeAt,
    outbox' = outbox,
    results' = results,
    remembered' = remembered,
    applied' = applied,
    late' = late,
  }
  /// A commit that sets the prop holding the handler (D7).
  action commitHandler = all {
    (commit < maxCommit),
    commit' = (commit + 1),
    handlerAt' = (commit + 1),
    viewCommit' = commitsSeen,
    lagging' = Set(),
    lastResults' = [],
    lastFrame' = NoFrame,
    remountAt' = remountAt,
    pending' = pending,
    awaited' = awaited,
    cancels' = cancels,
    used' = used,
    givenUp' = givenUp,
    reattached' = reattached,
    link' = link,
    nextId' = nextId,
    madeAt' = madeAt,
    outbox' = outbox,
    results' = results,
    remembered' = remembered,
    applied' = applied,
    late' = late,
  }
  /// A commit that mounts the node again: the old handle is gone (D5).
  action commitRemount = all {
    (commit < maxCommit),
    commit' = (commit + 1),
    remountAt' = (commit + 1),
    viewCommit' = commitsSeen,
    lagging' = Set(),
    lastResults' = [],
    lastFrame' = NoFrame,
    handlerAt' = handlerAt,
    pending' = pending,
    awaited' = awaited,
    cancels' = cancels,
    used' = used,
    givenUp' = givenUp,
    reattached' = reattached,
    link' = link,
    nextId' = nextId,
    madeAt' = madeAt,
    outbox' = outbox,
    results' = results,
    remembered' = remembered,
    applied' = applied,
    late' = late,
  }
  /// A commit that mounts a request (D21): pending on every view not given up.
  action commitAsk = all {
    (commit < maxCommit),
    not(pending),
    commit' = (commit + 1),
    pending' = true,
    awaited' = views.exists((k => live(k))),
    viewCommit' = commitsSeen,
    lagging' = Set(),
    lastResults' = [],
    lastFrame' = NoFrame,
    remountAt' = remountAt,
    handlerAt' = handlerAt,
    cancels' = cancels,
    used' = used,
    givenUp' = givenUp,
    reattached' = reattached,
    link' = link,
    nextId' = nextId,
    madeAt' = madeAt,
    outbox' = outbox,
    results' = results,
    remembered' = remembered,
    applied' = applied,
    late' = late,
  }
  /// UD events 2: no event id goes through dispatch twice, whatever the order of drops, returns and resends.
  val atMostOnce = views.forall((v => (applied.get(v).foldl(Set(), ((s, id) => s.union(Set(id)))).size() == applied.get(v).length())))
  /// Offline and reconnect, 3: an event is in the outbox or has a result, never both and never neither.
  val everyEventHasOneResult = views.forall((v => eventIds.forall((id => ((id <= nextId.get(v)).iff((id.in(queuedIds(v)) or (results.get(v).get(id) != NoResult))) and not((id.in(queuedIds(v)) and (results.get(v).get(id) != NoResult))))))))
  /// D9: a result the run remembers is the result the view got.
  val resultsAgree = views.forall((v => (v.in(reattached) or eventIds.forall((id => ((remembered.get(v).get(id) == NoResult) or (remembered.get(v).get(id) == results.get(v).get(id))))))))
  /// Offline and reconnect, 1: a connected view is on the run's commit, unless a send brought it back (D10) and no commit followed.
  val returnedViewIsCurrent = views.forall((v => ((link.get(v) != Connected) or v.in(lagging) or v.in(reattached) or (viewCommit.get(v) == commit))))
  /// UD views, D2: a view never moves out of :detached.
  val detachedIsFinal = givenUp.forall((v => (link.get(v) == Detached)))
  /// UD events 6: no event of a given-up view goes through dispatch.
  val noApplyAfterDetach = (late == 0)
  /// D21, D22: a request that a view was asked is not pending once no view is left.
  val noRequestOutlivesViews = (not((pending and awaited)) or views.exists((k => live(k))))
  val sawStale = views.exists((v => eventIds.exists((id => (results.get(v).get(id) == RefusedStale)))))
  val sawGone = views.exists((v => eventIds.exists((id => (results.get(v).get(id) == RefusedGone)))))
  val sawDetachedRefusal = views.exists((v => eventIds.exists((id => (results.get(v).get(id) == RefusedDetached)))))
  val sawTreeFrame = ((lastFrame == TreeFrame) and (commit > 1) and views.exists((v => (nextId.get(v) > 0))))
  val sawCancel = (cancels > 0)
  val sawLagging = (lagging.size() > 0)
  /// A return that got the ops and one applied event made against an older commit.
  val sawQueuedApplied = ((lastFrame == OpsFrame) and (lastResults == [Applied]) and views.exists((v => ((nextId.get(v) > 0) and (results.get(v).get(nextId.get(v)) == Applied) and (madeAt.get(v).get(nextId.get(v)) < commit) and (link.get(v) == Connected) and (viewCommit.get(v) == commit) and not(v.in(lagging))))))
  action step = {
    nondet v = views.oneOf()
    nondet id = eventIds.oneOf()
    any {
      attachView(v),
      dropView(v),
      returnView(v),
      fireEvent(v),
      resendEvent(v, id),
      closeView(v),
      expireAway,
      commitPlain,
      commitHandler,
      commitRemount,
      commitAsk,
    }
  }
  action reattachStep = {
    nondet v = views.oneOf()
    nondet id = eventIds.oneOf()
    any {
      attachView(v),
      dropView(v),
      returnView(v),
      fireEvent(v),
      resendEvent(v, id),
      closeView(v),
      expireAway,
      reattachView(v),
      commitPlain,
      commitHandler,
      commitRemount,
      commitAsk,
    }
  }
  action asBuiltStep = {
    nondet v = views.oneOf()
    nondet id = eventIds.oneOf()
    any {
      attachView(v),
      dropView(v),
      returnView(v),
      fireEvent(v),
      resendEvent(v, id),
      closeView(v),
      expireAway,
      reattachFresh(v),
      commitPlain,
      commitHandler,
      commitRemount,
      commitAsk,
    }
  }
}

module UiRunTest {
  import UiRun(views = Set(1, 2), maxCommit = 4, maxEvents = 2, history = 1).*
  run resendAppliesOnceTest = init.then(attachView(1)).then(fireEvent(1)).then(resendEvent(1, 1)).expect(((applied.get(1) == [1]) and (lastResults == [Applied])))
  run staleAfterHandlerChangeTest = init.then(attachView(1)).then(dropView(1)).then(fireEvent(1)).then(commitHandler).then(returnView(1)).expect(((lastResults == [RefusedStale]) and (lastFrame == OpsFrame) and (applied.get(1) == []) and (viewCommit.get(1) == commit)))
  run goneAfterRemountTest = init.then(attachView(1)).then(dropView(1)).then(fireEvent(1)).then(commitRemount).then(returnView(1)).expect((lastResults == [RefusedGone]))
  run treeAfterHistoryTest = init.then(attachView(1)).then(dropView(1)).then(fireEvent(1)).then(commitPlain).then(commitPlain).then(returnView(1)).expect(((lastFrame == TreeFrame) and (lastResults == [RefusedStale]) and (viewCommit.get(1) == 3)))
  run queuedEventAppliesTest = init.then(attachView(1)).then(dropView(1)).then(fireEvent(1)).then(commitPlain).then(returnView(1)).expect(((lastFrame == OpsFrame) and (lastResults == [Applied]) and (applied.get(1) == [1])))
  run cancelAtLastDetachTest = init.then(attachView(1)).then(attachView(2)).then(commitAsk).then(closeView(1)).expect((pending and (cancels == 0)))
  run cancelWhenNoneLeftTest = init.then(attachView(1)).then(attachView(2)).then(commitAsk).then(closeView(1)).then(dropView(2)).then(expireAway).expect((not(pending) and (cancels == 1) and (commit == 3) and (link.get(2) == Detached)))
  run reattachRefusedTest = init.then(attachView(1)).then(closeView(1)).then(reattachView(1)).expect((link.get(1) == Detached))
  run sendBringsBackTest = init.then(attachView(1)).then(fireEvent(1)).then(dropView(1)).then(commitPlain).then(resendEvent(1, 1)).expect(((link.get(1) == Connected) and (viewCommit.get(1) == 1) and 1.in(lagging) and (lastResults == [Applied]) and (applied.get(1) == [1])))
}
