---- MODULE TicketDoorRollback ----
EXTENDS Naturals
CONSTANT UndoRotation
Original == [holder |-> "buyer", qr |-> "old", invitation |-> "pending"]
Replacement == [holder |-> "recipient", qr |-> "new", invitation |-> "completed"]
VARIABLES phase, durable, scan, audits
vars == <<phase, durable, scan, audits>>
Init == /\ phase = "idle" /\ durable = Original /\ scan = "idle" /\ audits = 0
\* "staged" means the transfer has written Replacement inside its open transaction.
Stage == /\ phase = "idle" /\ audits = 0 /\ phase' = "staged"
         /\ UNCHANGED <<durable, scan, audits>>
Arrive == /\ scan = "idle" /\ scan' = "pending" /\ UNCHANGED <<phase,durable,audits>>
WaitForLock == /\ scan = "pending" /\ phase = "staged" /\ scan' = "waiting"
               /\ UNCHANGED <<phase,durable,audits>>
Commit == /\ phase = "staged" /\ phase' = "committed" /\ durable' = Replacement
          /\ UNCHANGED <<scan,audits>>
Abort == /\ phase = "staged" /\ phase' = "aborted"
         /\ durable' = IF UndoRotation THEN durable ELSE [durable EXCEPT !.qr = "new"]
         /\ UNCHANGED <<scan,audits>>
Decide == /\ scan \in {"waiting","pending"} /\ phase # "staged"
          /\ LET ok == durable.qr = "old" /\ audits = 0
             IN /\ scan' = IF ok THEN (IF scan = "waiting" THEN "admittedAfterWait" ELSE "admitted")
                           ELSE "denied"
                /\ audits' = IF ok THEN audits+1 ELSE audits
          /\ UNCHANGED <<phase,durable>>
Next == Stage \/ Arrive \/ WaitForLock \/ Commit \/ Abort \/ Decide
RollbackAtomic == phase = "aborted" => durable = Original
DecisionCorrect == /\ (scan \in {"admittedAfterWait","admitted"} => durable = Original /\ audits = 1)
                   /\ (scan = "denied" => durable = Replacement /\ audits = 0)
NoRecoveredWaiter == ~(phase = "aborted" /\ scan = "admittedAfterWait")
Spec == Init /\ [][Next]_vars
====
