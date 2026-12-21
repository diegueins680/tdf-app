---- MODULE FollowUp ----
(* CAMP-TEC-FOLLOWUP-001: the automatic answer to one person invited through  *)
(* Tu Escena Conectada. After the invitation TDF writes only in reply. The    *)
(* service answers an explicit registration or app question, once, inside     *)
(* the reply window and the sending hours, in a thread that holds the         *)
(* invitation, unless the person asked to stop, the team already answered,    *)
(* or an earlier answer has an unknown outcome. Everything else is noted for  *)
(* the team. The person, the team, the clock and a crash of the service are   *)
(* the environment; the provider may show the service's own answer late.      *)
EXTENDS Naturals
CONSTANTS MaxMessages, MaxClock, Window, Kinds, Questions,
          CheckWindow, CheckInvitation, CheckStop, CheckTeam, CheckOnce,
          CheckUncertain, CheckHours, CheckKind
VARIABLES clock, open, invited, latest, kind, at, answered, stopped, ledger,
          posted, sends, broke
vars == <<clock, open, invited, latest, kind, at, answered, stopped, ledger,
          posted, sends, broke>>
Ids == 1..MaxMessages
Rules == {"stop", "late", "invitation", "hours", "team", "uncertain", "kind"}

Init == /\ clock = 0 /\ open = TRUE /\ invited = FALSE /\ latest = 0
        /\ kind = [i \in Ids |-> "thanks"] /\ at = [i \in Ids |-> 0]
        /\ answered = FALSE /\ stopped = FALSE
        /\ ledger = [i \in Ids |-> "none"] /\ posted = [i \in Ids |-> FALSE]
        /\ sends = [i \in Ids |-> 0] /\ broke = {}

Tick == /\ clock < MaxClock /\ clock' = clock + 1
        /\ UNCHANGED <<open, invited, latest, kind, at, answered, stopped, ledger, posted, sends, broke>>
Hours == /\ open' = ~open
         /\ UNCHANGED <<clock, invited, latest, kind, at, answered, stopped, ledger, posted, sends, broke>>
(* An operator's invitation, admitted by OutreachAdmission.                   *)
Invite == /\ ~invited /\ invited' = TRUE
          /\ UNCHANGED <<clock, open, latest, kind, at, answered, stopped, ledger, posted, sends, broke>>
(* What the person's messages since TDF last wrote amount to, read together: *)
(* a request to stop wins, then any other subject, then a question.          *)
Merge(a, b) ==
  IF "stop" \in {a, b} THEN "stop"
  ELSE IF "commercial" \in {a, b} THEN "commercial"
  ELSE IF "question" \in {a, b} THEN "question" ELSE "thanks"
(* The person writes. A message is read with the earlier ones TDF has not    *)
(* answered in the thread.                                                   *)
Inbound(k) ==
  /\ latest < MaxMessages /\ latest' = latest + 1
  /\ kind' = [kind EXCEPT ![latest + 1] =
                IF latest > 0 /\ ~answered THEN Merge(kind[latest], k) ELSE k]
  /\ at' = [at EXCEPT ![latest + 1] = clock]
  /\ answered' = FALSE
  /\ stopped' = (stopped \/ k = "stop")
  /\ UNCHANGED <<clock, open, invited, ledger, posted, sends, broke>>
(* A person of the team answers in the thread.                                *)
Team == /\ latest > 0 /\ answered' = TRUE
        /\ UNCHANGED <<clock, open, invited, latest, kind, at, stopped, ledger, posted, sends, broke>>
(* The provider now lists the service's own answer in the thread.             *)
Sync == /\ latest > 0 /\ posted[latest] /\ answered' = TRUE
        /\ UNCHANGED <<clock, open, invited, latest, kind, at, stopped, ledger, posted, sends, broke>>

Closed == \E i \in Ids : ledger[i] = "closed"
Uncertain == \E i \in Ids : ledger[i] \in {"sending", "uncertain"}
Fresh == clock - at[latest] < Window

(* One run reads the thread and the notes and records its decision. To send   *)
(* it reserves the message first; the post may or may not reach the provider  *)
(* before the run ends or crashes.                                            *)
Pending ==
  /\ latest > 0
  /\ (CheckHours => open)
  /\ (CheckTeam => ~answered)
  /\ (CheckWindow => Fresh)
  /\ (CheckOnce => ledger[latest] = "none")
  /\ (CheckStop => ~Closed)
  /\ (CheckUncertain => ~Uncertain)

Note(outcome) ==
  /\ ledger[latest] = "none"
  /\ ledger' = [ledger EXCEPT ![latest] = outcome]
  /\ UNCHANGED <<clock, open, invited, latest, kind, at, answered, stopped, posted, sends, broke>>

Decide ==
  /\ Pending
  /\ IF CheckStop /\ stopped THEN Note("closed")
     ELSE IF CheckInvitation /\ ~invited THEN Note("verify")
     ELSE IF CheckKind /\ kind[latest] \notin Questions
       THEN Note(IF kind[latest] = "thanks" THEN "ack" ELSE "review")
     ELSE \E reaches \in BOOLEAN :
       /\ ledger' = [ledger EXCEPT ![latest] = "sending"]
       /\ posted' = [posted EXCEPT ![latest] = (@ \/ reaches)]
       /\ sends' = [sends EXCEPT ![latest] = IF reaches /\ @ < 2 THEN @ + 1 ELSE @]
       /\ broke' = IF ~reaches THEN broke ELSE broke \cup
            {r \in Rules :
               \/ r = "stop" /\ stopped
               \/ r = "late" /\ ~Fresh
               \/ r = "invitation" /\ ~invited
               \/ r = "hours" /\ ~open
               \/ r = "team" /\ answered
               \/ r = "uncertain" /\ Uncertain
               \/ r = "kind" /\ kind[latest] \notin Questions}
       /\ UNCHANGED <<clock, open, invited, latest, kind, at, answered, stopped>>

(* The provider's receipt is recorded.                                        *)
Record == \E i \in Ids :
  /\ ledger[i] = "sending" /\ posted[i]
  /\ ledger' = [ledger EXCEPT ![i] = "sent"]
  /\ UNCHANGED <<clock, open, invited, latest, kind, at, answered, stopped, posted, sends, broke>>
(* The run ended without a receipt: the next run finds the reservation.       *)
Recover == \E i \in Ids :
  /\ ledger[i] = "sending"
  /\ ledger' = [ledger EXCEPT ![i] = "uncertain"]
  /\ UNCHANGED <<clock, open, invited, latest, kind, at, answered, stopped, posted, sends, broke>>

Next == Tick \/ Hours \/ Invite \/ Team \/ Sync \/ Decide \/ Record \/ Recover
        \/ \E k \in Kinds : Inbound(k)
Spec == Init /\ [][Next]_vars

TypeOK ==
  /\ clock \in 0..MaxClock /\ open \in BOOLEAN /\ invited \in BOOLEAN
  /\ latest \in 0..MaxMessages /\ kind \in [Ids -> Kinds] /\ at \in [Ids -> 0..MaxClock]
  /\ answered \in BOOLEAN /\ stopped \in BOOLEAN
  /\ ledger \in [Ids -> {"none", "sending", "sent", "uncertain", "closed", "verify", "review", "ack"}]
  /\ posted \in [Ids -> BOOLEAN] /\ sends \in [Ids -> 0..2] /\ broke \subseteq Rules

(* A message from the person gets at most one automatic answer.               *)
OneAnswerPerMessage == \A i \in Ids : sends[i] <= 1
(* Nothing is sent once the person asked to stop.                             *)
NoAnswerAfterStop == "stop" \notin broke
(* An answer goes out only inside the reply window of the message it answers. *)
AnswerInsideWindow == "late" \notin broke
(* Only a thread that holds the invitation is answered.                       *)
AnswerNeedsInvitation == "invitation" \notin broke
(* Answers go out only inside the sending hours.                              *)
AnswerInHours == "hours" \notin broke
(* The service never answers over the team.                                   *)
NoAnswerOverTeam == "team" \notin broke
(* An answer with an unknown outcome stops the service for this person.       *)
UncertainStops == "uncertain" \notin broke
(* Only explicit registration or app questions are answered.                  *)
OnlyQuestions == "kind" \notin broke
====
