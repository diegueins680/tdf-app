---- MODULE TicketDoorRace ----
EXTENDS Naturals, Sequences
CONSTANT Recheck
VARIABLES holder, audit, phase, eligible
vars == <<holder,audit,phase,eligible>>
Operations == {"transfer","oldScan","newScan","newRetry"}
Init == /\ holder="buyer" /\ audit = <<>>
        /\ phase=[op \in Operations |-> "idle"] /\ eligible={}
Allowed(op) == /\ Len(audit)=0
               /\ holder=(IF op \in {"transfer","oldScan"} THEN "buyer" ELSE "recipient")
Begin(op) == /\ phase[op]="idle"
             /\ phase'=[phase EXCEPT ![op]="pending"]
             /\ eligible'=IF Allowed(op) THEN eligible \cup {op} ELSE eligible
             /\ UNCHANGED <<holder,audit>>
Finish(op) == /\ phase[op]="pending"
              /\ LET ok == IF Recheck THEN Allowed(op) ELSE op \in eligible
                 IN /\ phase'=[phase EXCEPT ![op]=IF ok THEN "ok" ELSE "denied"]
                    /\ holder'=IF ok /\ op="transfer" THEN "recipient" ELSE holder
                    /\ audit'=IF ok /\ op#"transfer" THEN Append(audit,op) ELSE audit
              /\ UNCHANGED eligible
Next == \E op \in Operations: Begin(op) \/ Finish(op)
DoorSafe == /\ Len(audit)<=1
            /\ (phase["oldScan"]="ok" => holder="buyer")
            /\ (phase["newScan"]="ok" \/ phase["newRetry"]="ok" => holder="recipient")
            /\ (phase["transfer"]="ok") = (holder="recipient")
RecipientCanEnter == \A op \in {"newScan","newRetry"}:
                     (op \in eligible /\ phase[op]="denied") => Len(audit)=1
Resolved == (phase["transfer"] \in {"ok","denied"} /\ phase["oldScan"] \in {"ok","denied"})
            => (phase["transfer"]="ok") # (phase["oldScan"]="ok")
Spec == Init /\ [][Next]_vars
====
