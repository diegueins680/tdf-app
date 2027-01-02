------------------------------ MODULE OpenCall ------------------------------
(* Applications, registration fee and shortlist of an open-call edition.     *)
(* A call may open free and start charging once; earlier applicants stay free. *)
(* Commands read in one step and write in another; a lock decides whether    *)
(* something else may happen between the two. Boolean constants remove one   *)
(* rule at a time so each counterexample shows why that rule is needed.      *)
EXTENDS Naturals, FiniteSets
CONSTANTS Artists, Limit, LockReview, LockClose, ClearOnEdit, DirectorOpens, CheckSeen, CheckPaid, ExemptEarlier
VARIABLES phase, openedBy, status, version, seen, reviewed, listed, pending, paid, charging, exempt

vars == <<phase, openedBy, status, version, seen, reviewed, listed, pending, paid, charging, exempt>>
Phases == {"draft", "registration", "review", "competition"}

Init == /\ phase = "draft" /\ openedBy = "nobody"
        /\ status = [a \in Artists |-> "none"]
        /\ version = [a \in Artists |-> 0]
        /\ seen = [a \in Artists |-> 0]
        /\ reviewed = [a \in Artists |-> 0]
        /\ listed = {}
        /\ pending = {}
        /\ paid = {}
        /\ charging \in BOOLEAN
        /\ exempt = {}

Open(who) == /\ phase = "draft" /\ (DirectorOpens => who = "director")
             /\ phase' = "registration" /\ openedBy' = who
             /\ UNCHANGED <<paid, charging, exempt, status, version, seen, reviewed, listed, pending>>

(* Time passes. A command counts at the clock it reads after taking the      *)
(* edition lock, so the phase cannot move between that reading and the write. *)
Advance == /\ phase \in {"registration", "review"}
           /\ LockClose => pending = {}
           /\ phase' = IF phase = "registration" THEN "review" ELSE "competition"
           /\ UNCHANGED <<paid, charging, exempt, openedBy, status, version, seen, reviewed, listed, pending>>

BeginApply(a) == /\ phase = "registration" /\ version[a] < 2
                 /\ ~\E p \in pending : p.artist = a
                 /\ LockReview => ~\E p \in pending : p.op = "review"
                 /\ pending' = pending \cup {[op |-> "apply", artist |-> a, at |-> phase]}
                 /\ UNCHANGED <<paid, charging, exempt, phase, openedBy, status, version, seen, reviewed, listed>>
EndApply(a) == \E p \in pending :
                 /\ p.op = "apply" /\ p.artist = a
                 /\ pending' = pending \ {p}
                 /\ status' = [status EXCEPT ![a] = IF phase = "registration" THEN "submitted" ELSE "late"]
                 /\ version' = [version EXCEPT ![a] = @ + 1]
                 /\ listed' = IF ClearOnEdit THEN listed \ {a} ELSE listed
                 /\ UNCHANGED <<paid, charging, exempt, phase, openedBy, seen, reviewed>>

Withdraw(a) == /\ phase = "registration" /\ status[a] = "submitted"
               /\ ~\E p \in pending : p.artist = a \/ (LockReview /\ p.op = "review")
               /\ status' = [status EXCEPT ![a] = "withdrawn"]
               /\ listed' = listed \ {a}
               /\ UNCHANGED <<paid, charging, exempt, phase, openedBy, version, seen, reviewed, pending>>

(* The storefront binds one registration to a live application while         *)
(* applications are open. It is never released: withdrawing keeps it.         *)
Pay(a) == /\ charging /\ phase = "registration" /\ status[a] = "submitted" /\ a \notin paid
          /\ paid' = paid \cup {a}
          /\ UNCHANGED <<charging, exempt, phase, openedBy, status, version, seen, reviewed, listed, pending>>

(* Direction starts charging once, with new terms, while applications are    *)
(* open. The edition lock waits for running applications and reviews; every   *)
(* application received so far keeps the free terms it accepted.              *)
Reprice == /\ phase = "registration" /\ ~charging /\ pending = {}
           /\ charging' = TRUE
           /\ exempt' = IF ExemptEarlier THEN {a \in Artists : status[a] # "none"} ELSE {}
           /\ UNCHANGED <<paid, phase, openedBy, status, version, seen, reviewed, listed, pending>>

(* Staff listen to a version before deciding; the applicant may edit meanwhile. *)
See(a) == /\ status[a] = "submitted" /\ seen[a] # version[a]
          /\ seen' = [seen EXCEPT ![a] = version[a]]
          /\ UNCHANGED <<paid, charging, exempt, phase, openedBy, status, version, reviewed, listed, pending>>

BeginReview(a) == /\ phase \in {"registration", "review"} /\ status[a] = "submitted" /\ a \notin listed
                  /\ Cardinality(listed) < Limit /\ seen[a] > 0
                  /\ CheckSeen => seen[a] = version[a]
                  /\ CheckPaid => (~charging \/ a \in paid \cup exempt)
                  /\ ~\E p \in pending : p.artist = a
                  /\ LockReview => pending = {}
                  /\ pending' = pending \cup {[op |-> "review", artist |-> a, at |-> phase]}
                  /\ UNCHANGED <<paid, charging, exempt, phase, openedBy, status, version, seen, reviewed, listed>>
EndReview(a) == \E p \in pending :
                  /\ p.op = "review" /\ p.artist = a
                  /\ pending' = pending \ {p}
                  /\ listed' = listed \cup {a}
                  /\ reviewed' = [reviewed EXCEPT ![a] = seen[a]]
                  /\ UNCHANGED <<paid, charging, exempt, phase, openedBy, status, version, seen>>

Next == \/ \E who \in {"staff", "director"} : Open(who)
        \/ Advance
        \/ Reprice
        \/ \E a \in Artists : BeginApply(a) \/ EndApply(a) \/ Pay(a) \/ Withdraw(a) \/ See(a) \/ BeginReview(a) \/ EndReview(a)
Spec == Init /\ [][Next]_vars

TypeOK == phase \in Phases /\ listed \subseteq Artists
OpenedByDirector == phase # "draft" => openedBy = "director"
NoLateApplication == \A a \in Artists : status[a] # "late"
WithinLimit == Cardinality(listed) <= Limit
ListedIsActive == \A a \in listed : status[a] = "submitted"
ListedWasReviewed == \A a \in listed : reviewed[a] = version[a]
ListedWasPaid == charging => listed \subseteq paid \cup exempt
=============================================================================
