---- MODULE PlanGrant ----
(* CAMP-PLAN-001: a paid plan of the campaign service. A person asks for a    *)
(* plan and submits the reference of a bank transfer; an administrator other  *)
(* than that person approves or declines; an approval creates one grant that  *)
(* runs for the periods paid and then ends. Space beyond the free allowance   *)
(* can be taken only while a grant runs. Whether the transfer really arrived  *)
(* is the administrator's judgement and outside this model.                   *)
EXTENDS Naturals
CONSTANTS Users, Admins, NoUser, MaxRequests, MaxClock, Period, FreeSpace, PaidSpace,
          CheckAdmin, CheckOther, CheckPaid, CheckOpen, CheckExpiry
VARIABLES clock, last, owner, state, from, to, grants, stored, broke
vars == <<clock, last, owner, state, from, to, grants, stored, broke>>
Ids == 1..MaxRequests
Open == {"requested", "payment_claimed"}

Init == /\ clock = 0 /\ last = 0
        /\ owner = [i \in Ids |-> NoUser] /\ state = [i \in Ids |-> "none"]
        /\ from = [i \in Ids |-> 0] /\ to = [i \in Ids |-> 0]
        /\ grants = [i \in Ids |-> 0]
        /\ stored = [u \in Users |-> 0] /\ broke = {}

Tick == /\ clock < MaxClock /\ clock' = clock + 1
        /\ UNCHANGED <<last, owner, state, from, to, grants, stored, broke>>

Request(u) ==
  /\ last < MaxRequests
  /\ \A i \in Ids : owner[i] = u => state[i] \notin Open
  /\ last' = last + 1
  /\ owner' = [owner EXCEPT ![last + 1] = u]
  /\ state' = [state EXCEPT ![last + 1] = "requested"]
  /\ UNCHANGED <<clock, from, to, grants, stored, broke>>
Claim(i) ==
  /\ state[i] = "requested" /\ state' = [state EXCEPT ![i] = "payment_claimed"]
  /\ UNCHANGED <<clock, last, owner, from, to, grants, stored, broke>>
Cancel(i) ==
  /\ state[i] = "requested" /\ state' = [state EXCEPT ![i] = "cancelled"]
  /\ UNCHANGED <<clock, last, owner, from, to, grants, stored, broke>>

Max(a, b) == IF a > b THEN a ELSE b
(* The end of what the owner already paid for.                                *)
PaidUntil(u) ==
  LET ends == {to[i] : i \in {j \in Ids : owner[j] = u /\ grants[j] > 0}} \cup {0}
  IN CHOOSE e \in ends : \A x \in ends : x <= e

Decide(actor, i, approve) ==
  /\ state[i] # "none"
  /\ (CheckAdmin => actor \in Admins)
  /\ (CheckOther => actor # owner[i])
  /\ (CheckOpen => state[i] \in Open)
  /\ (CheckPaid /\ approve => state[i] = "payment_claimed")
  /\ state' = [state EXCEPT ![i] = IF approve THEN "approved" ELSE "declined"]
  /\ IF approve
       THEN /\ grants' = [grants EXCEPT ![i] = IF @ < 2 THEN @ + 1 ELSE @]
            /\ from' = [from EXCEPT ![i] = Max(clock, PaidUntil(owner[i]))]
            /\ to' = [to EXCEPT ![i] = Max(clock, PaidUntil(owner[i])) + Period]
       ELSE UNCHANGED <<grants, from, to>>
  /\ broke' = broke \cup
       {r \in {"admin", "self", "unpaid", "final"} :
          \/ r = "admin" /\ actor \notin Admins
          \/ r = "self" /\ actor = owner[i]
          \/ r = "unpaid" /\ approve /\ state[i] # "payment_claimed"
          \/ r = "final" /\ state[i] \notin Open}
  /\ UNCHANGED <<clock, last, owner, stored>>

Running(u) == \E i \in Ids : owner[i] = u /\ grants[i] > 0 /\ from[i] <= clock /\ clock < to[i]
Granted(u) == \E i \in Ids : owner[i] = u /\ grants[i] > 0 /\ from[i] <= clock
Space(u) == IF (IF CheckExpiry THEN Running(u) ELSE Granted(u)) THEN PaidSpace ELSE FreeSpace

(* The person stores one more unit if the plan in force has room.             *)
Store(u) ==
  /\ stored[u] < Space(u)
  /\ stored' = [stored EXCEPT ![u] = @ + 1]
  /\ broke' = IF stored[u] >= FreeSpace /\ ~Running(u) THEN broke \cup {"expired"} ELSE broke
  /\ UNCHANGED <<clock, last, owner, state, from, to, grants>>

Next == \/ Tick
        \/ \E u \in Users : Request(u) \/ Store(u)
        \/ \E i \in Ids : Claim(i) \/ Cancel(i)
        \/ \E actor \in Users, i \in Ids, approve \in BOOLEAN : Decide(actor, i, approve)
Spec == Init /\ [][Next]_vars

TypeOK ==
  /\ clock \in 0..MaxClock /\ last \in 0..MaxRequests
  /\ owner \in [Ids -> Users \cup {NoUser}]
  /\ state \in [Ids -> {"none", "requested", "payment_claimed", "approved", "declined", "cancelled"}]
  /\ grants \in [Ids -> 0..2] /\ stored \in [Users -> 0..PaidSpace]
  /\ broke \subseteq {"admin", "self", "unpaid", "final", "expired"}

(* Only an administrator decides a request.                                   *)
AdminDecides == "admin" \notin broke
(* Nobody decides their own request.                                          *)
NoSelfApproval == "self" \notin broke
(* A plan is approved only after a payment reference was submitted.           *)
PaymentBeforeApproval == "unpaid" \notin broke
(* A decision is taken once and a request yields at most one grant.           *)
DecisionIsFinal == "final" \notin broke /\ \A i \in Ids : grants[i] <= 1
(* A grant exists only for an approved request.                               *)
GrantNeedsApproval == \A i \in Ids : grants[i] > 0 => state[i] = "approved"
(* Space beyond the free allowance is taken only while a paid grant runs.     *)
PaidSpaceNeedsRunningPlan == "expired" \notin broke
(* Stored material never exceeds the paid allowance and is never removed by   *)
(* a plan ending: no action lowers what is stored.                            *)
====
