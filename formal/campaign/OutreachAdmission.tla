---- MODULE OutreachAdmission ----
(* CAMP-TEC-OUTREACH-001: the ledger every operator consults before sending   *)
(* a Tu Escena Conectada invitation. A profile is invited at most once, a     *)
(* refused or opted-out profile is never invited again, an attempt whose      *)
(* outcome is unknown is reconciled against the thread before anything else,  *)
(* at most Limit profiles are reached in one local day across all operators,  *)
(* and invitations start only inside the sending hours.                       *)
(* Instagram is the environment: a reserved invitation lands, is refused, or  *)
(* is lost with an outcome the operator cannot see yet.                       *)
EXTENDS Integers, FiniteSets
CONSTANTS Profiles, Operators, NoOne, MaxDay, Limit,
          CheckHours, CheckOnce, CheckUncertain, CheckExcluded, CheckQuota,
          SharedLedger, Atomic
VARIABLES day, open, status, dayOf, by, limbo, delivered, landedOn, excluded,
          excludedHit, offHours, pending
vars == <<day, open, status, dayOf, by, limbo, delivered, landedOn, excluded,
          excludedHit, offHours, pending>>

Init == /\ day = 0 /\ open = TRUE
        /\ status = [p \in Profiles |-> "new"]
        /\ dayOf = [p \in Profiles |-> -1]
        /\ by = [p \in Profiles |-> NoOne]
        /\ limbo = [p \in Profiles |-> "none"]
        /\ delivered = [p \in Profiles |-> 0]
        /\ landedOn = [p \in Profiles |-> -1]
        /\ excluded = [p \in Profiles |-> FALSE]
        /\ excludedHit = FALSE /\ offHours = FALSE
        /\ pending = [o \in Operators |-> NoOne]

(* The sending window closes and the next local day opens. A reservation is   *)
(* resolved, or declared uncertain, before its day ends: the ledger reads a   *)
(* reservation from an earlier day as uncertain.                              *)
Close == /\ open /\ \A p \in Profiles : status[p] # "reserved"
         /\ open' = FALSE
         /\ UNCHANGED <<day, status, dayOf, by, limbo, delivered, landedOn,
                        excluded, excludedHit, offHours, pending>>
Open == /\ ~open /\ day < MaxDay /\ \A p \in Profiles : status[p] # "reserved"
        /\ open' = TRUE /\ day' = day + 1
        /\ UNCHANGED <<status, dayOf, by, limbo, delivered, landedOn, excluded,
                       excludedHit, offHours, pending>>

UsedToday(o) ==
  Cardinality({q \in Profiles : dayOf[q] = day /\ (SharedLedger \/ by[q] = o)})

Admit(o, p) ==
  /\ (CheckHours => open)
  /\ (CheckOnce => status[p] \notin {"reserved", "sent"})
  /\ (CheckUncertain => status[p] # "uncertain")
  /\ (CheckExcluded => status[p] \notin {"refused", "optout"})
  /\ (CheckQuota => UsedToday(o) < Limit)

Write(o, p) ==
  /\ status' = [status EXCEPT ![p] = "reserved"]
  /\ dayOf' = [dayOf EXCEPT ![p] = day]
  /\ by' = [by EXCEPT ![p] = o]
  /\ offHours' = (offHours \/ ~open)

(* The decision and the write are one transaction.                            *)
Reserve(o, p) ==
  /\ Atomic /\ Admit(o, p) /\ Write(o, p)
  /\ UNCHANGED <<day, open, limbo, delivered, landedOn, excluded, excludedHit, pending>>

(* Control only: decide first, write later without deciding again.            *)
Check(o, p) ==
  /\ ~Atomic /\ pending[o] = NoOne /\ Admit(o, p)
  /\ pending' = [pending EXCEPT ![o] = p]
  /\ UNCHANGED <<day, open, status, dayOf, by, limbo, delivered, landedOn,
                 excluded, excludedHit, offHours>>
Commit(o) ==
  /\ ~Atomic /\ pending[o] # NoOne /\ status[pending[o]] # "reserved"
  /\ Write(o, pending[o])
  /\ pending' = [pending EXCEPT ![o] = NoOne]
  /\ UNCHANGED <<day, open, limbo, delivered, landedOn, excluded, excludedHit>>

Land(p) ==
  /\ delivered' = [delivered EXCEPT ![p] = IF @ < 2 THEN @ + 1 ELSE @]
  /\ landedOn' = [landedOn EXCEPT ![p] = IF @ = -1 THEN day ELSE @]
  /\ excludedHit' = (excludedHit \/ excluded[p])

(* The invitation is visible in the thread and the operator confirms it.      *)
Deliver(p) ==
  /\ status[p] = "reserved" /\ Land(p)
  /\ status' = [status EXCEPT ![p] = "sent"]
  /\ UNCHANGED <<day, open, dayOf, by, limbo, excluded, offHours, pending>>

(* Instagram shows at once that the account does not accept the message. The *)
(* profile was not reached and gives its place in the day back.              *)
Refuse(p) ==
  /\ status[p] = "reserved"
  /\ status' = [status EXCEPT ![p] = "refused"]
  /\ dayOf' = [dayOf EXCEPT ![p] = -1]
  /\ excluded' = [excluded EXCEPT ![p] = TRUE]
  /\ UNCHANGED <<day, open, by, limbo, delivered, landedOn, excludedHit,
                 offHours, pending>>

(* The outcome is unknown: the message may or may not have landed.            *)
Lose(p) ==
  /\ status[p] = "reserved"
  /\ status' = [status EXCEPT ![p] = "uncertain"]
  /\ \/ /\ Land(p) /\ limbo' = [limbo EXCEPT ![p] = "landed"]
     \/ /\ limbo' = [limbo EXCEPT ![p] = "lost"]
        /\ UNCHANGED <<delivered, landedOn, excludedHit>>
  /\ UNCHANGED <<day, open, dayOf, by, excluded, offHours, pending>>

(* The operator reads the thread and records what it shows.                   *)
Reconcile(p) ==
  /\ status[p] = "uncertain"
  /\ \/ /\ limbo[p] = "landed"
        /\ status' = [status EXCEPT ![p] = "sent"]
        /\ UNCHANGED <<dayOf, by, excluded>>
     \/ /\ limbo[p] = "lost"
        /\ status' = [status EXCEPT ![p] = "refused"]
        /\ dayOf' = [dayOf EXCEPT ![p] = -1]
        /\ excluded' = [excluded EXCEPT ![p] = TRUE]
        /\ UNCHANGED by
     \/ /\ limbo[p] = "lost"
        /\ status' = [status EXCEPT ![p] = "new"]
        /\ dayOf' = [dayOf EXCEPT ![p] = -1]
        /\ by' = [by EXCEPT ![p] = NoOne]
        /\ UNCHANGED excluded
  /\ limbo' = [limbo EXCEPT ![p] = "none"]
  /\ UNCHANGED <<day, open, delivered, landedOn, excludedHit, offHours, pending>>

(* The person declines, or Instagram reports the refusal later. Either way   *)
(* the profile keeps its place in the count of the day it was reached.       *)
Exclude(p, how) ==
  /\ status[p] = "sent"
  /\ status' = [status EXCEPT ![p] = how]
  /\ excluded' = [excluded EXCEPT ![p] = TRUE]
  /\ UNCHANGED <<day, open, dayOf, by, limbo, delivered, landedOn, excludedHit,
                 offHours, pending>>

Next == \/ Close \/ Open
        \/ \E o \in Operators, p \in Profiles : Reserve(o, p) \/ Check(o, p)
        \/ \E o \in Operators : Commit(o)
        \/ \E p \in Profiles : \/ Deliver(p) \/ Refuse(p) \/ Lose(p) \/ Reconcile(p)
                               \/ Exclude(p, "optout") \/ Exclude(p, "refused")
Spec == Init /\ [][Next]_vars

TypeOK ==
  /\ day \in 0..MaxDay /\ open \in BOOLEAN
  /\ status \in [Profiles -> {"new", "reserved", "sent", "uncertain", "refused", "optout"}]
  /\ dayOf \in [Profiles -> -1..MaxDay]
  /\ by \in [Profiles -> Operators \cup {NoOne}]
  /\ limbo \in [Profiles -> {"none", "landed", "lost"}]
  /\ delivered \in [Profiles -> 0..2]
  /\ landedOn \in [Profiles -> -1..MaxDay]
  /\ excluded \in [Profiles -> BOOLEAN]
  /\ excludedHit \in BOOLEAN /\ offHours \in BOOLEAN
  /\ pending \in [Operators -> Profiles \cup {NoOne}]

(* No profile receives the invitation twice.                                  *)
InvitedOnce == \A p \in Profiles : delivered[p] <= 1
(* At most Limit profiles are reached on one day, whoever sends.              *)
QuotaRespected ==
  \A d \in 0..MaxDay : Cardinality({p \in Profiles : landedOn[p] = d}) <= Limit
(* A refused or opted-out profile receives nothing more.                      *)
ExcludedNeverContacted == ~excludedHit
(* Invitations start only inside the sending hours.                           *)
OnlyInHours == ~offHours
====
