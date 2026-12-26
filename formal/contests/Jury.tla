------------------------------- MODULE Jury -------------------------------
(* The open-call jury, as music_contest_open_jury_* implement it.                 *)
(* Seats go to invited people in the order they become ready (accepted with a      *)
(* photo); a seat freed before the first mark goes to the first substitute. Seats  *)
(* are fixed once anyone marks. A juror never scores a band they belong to. Marks  *)
(* lock when the jury is complete, and the announced winner is first on the table. *)
(* Boolean constants remove one rule at a time for the negative controls.          *)
EXTENDS Naturals, Sequences, FiniteSets
CONSTANTS Cands, Seats, Entries, Scores, Conflicted, SeatInOrder, FixSeats, CheckConflict, LockComplete, CheckTop
VARIABLES phase, accepted, order, left, seated, fixed, marks, sealed, winner

vars == <<phase, accepted, order, left, seated, fixed, marks, sealed, winner>>
(* Marks are numbers: None and Abstain sit outside the scores. *)
None == 0
Abstain == 99
Marks == Scores \cup {None, Abstain}
Conflict == {<<Conflicted, 1>>}
Fan(e) == e   \* entry 2 leads the fan table
Range(s) == {s[i] : i \in 1..Len(s)}
Take(s, n) == IF Len(s) <= n THEN s ELSE SubSeq(s, 1, n)
Reverse(s) == [i \in 1..Len(s) |-> s[Len(s) + 1 - i]]
Avail(ord, lft) == SelectSeq(ord, LAMBDA c : c \notin lft)

(* Keep who is seated, then fill free seats from the substitutes. *)
Fill(ord, lft) ==
  LET kept == seated \ lft
      subs == SelectSeq(Avail(ord, lft), LAMBDA c : c \notin kept)
      pick == IF SeatInOrder THEN subs ELSE Reverse(subs)
  IN kept \cup Range(Take(pick, Seats - Cardinality(kept)))

Sum(mk, e) == LET RECURSIVE S(_) S(js) == IF js = {} THEN 0 ELSE
                LET j == CHOOSE x \in js : TRUE IN (IF mk[<<j, e>>] \in Scores THEN mk[<<j, e>>] ELSE 0) + S(js \ {j})
              IN S(seated)
N(mk, e) == Cardinality({j \in seated : mk[<<j, e>>] \in Scores})
(* final = 0.7 fan + 0.3 (sum / n), compared without division. *)
AtLeast(mk, a, b) == (7 * Fan(a) * N(mk, a) + 3 * Sum(mk, a)) * N(mk, b) >= (7 * Fan(b) * N(mk, b) + 3 * Sum(mk, b)) * N(mk, a)
Top(mk) == {e \in Entries : \A b \in Entries : AtLeast(mk, e, b)}
Complete(mk) == /\ \A j \in seated, e \in Entries : mk[<<j, e>>] # None
                /\ \A e \in Entries : N(mk, e) > 0

Init == /\ phase = "forming" /\ accepted = {} /\ order = << >> /\ left = {} /\ seated = {} /\ fixed = {}
        /\ marks = [x \in Cands \X Entries |-> None] /\ sealed = marks /\ winner = 0

Accept(c) == /\ phase = "forming" /\ c \notin accepted /\ accepted' = accepted \cup {c}
             /\ UNCHANGED <<phase, order, left, seated, fixed, marks, sealed, winner>>
Ready(c) == /\ phase = "forming" /\ c \in accepted /\ c \notin Range(order) /\ c \notin left
            /\ order' = Append(order, c) /\ seated' = Fill(order', left)
            /\ UNCHANGED <<phase, accepted, left, fixed, marks, sealed, winner>>
Leave(c) == /\ (phase = "forming" \/ (~FixSeats /\ phase = "marking"))
            /\ c \in accepted /\ c \notin left
            /\ left' = left \cup {c} /\ seated' = Fill(order, left')
            /\ UNCHANGED <<phase, accepted, order, fixed, marks, sealed, winner>>
StartMarking == /\ phase = "forming" /\ seated # {} /\ phase' = "marking" /\ fixed' = seated
                /\ UNCHANGED <<accepted, order, left, seated, marks, sealed, winner>>
Mark(j, e, m) ==
  /\ (phase = "marking" \/ (~LockComplete /\ phase = "complete"))
  /\ j \in seated /\ m \in Scores \cup {Abstain}
  /\ (CheckConflict /\ <<j, e>> \in Conflict) => m = Abstain
  /\ marks' = [marks EXCEPT ![<<j, e>>] = m]
  /\ IF phase = "marking" /\ Complete(marks') THEN phase' = "complete" /\ sealed' = marks'
     ELSE UNCHANGED <<phase, sealed>>
  /\ UNCHANGED <<accepted, order, left, seated, fixed, winner>>
Announce(e) == /\ phase = "complete" /\ (CheckTop => e \in Top(marks))
               /\ phase' = "announced" /\ winner' = e
               /\ UNCHANGED <<accepted, order, left, seated, fixed, marks, sealed>>

Next == \/ StartMarking
        \/ \E c \in Cands : Accept(c) \/ Ready(c) \/ Leave(c)
        \/ \E j \in Cands, e \in Entries, m \in Scores \cup {Abstain} : Mark(j, e, m)
        \/ \E e \in Entries : Announce(e)
Spec == Init /\ [][Next]_vars

SeatsFollowReadiness == phase = "forming" => seated = Range(Take(Avail(order, left), Seats))
SeatsFixed == phase # "forming" => seated = fixed
NoConflictScore == \A x \in Conflict : marks[x] \notin Scores
Sealed == phase \in {"complete", "announced"} => marks = sealed
WinnerIsTop == phase = "announced" => winner \in Top(sealed)
=============================================================================
