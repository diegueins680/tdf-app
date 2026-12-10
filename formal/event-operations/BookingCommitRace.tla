---- MODULE BookingCommitRace ----
EXTENDS Naturals
CONSTANT EnforceExclusion
VARIABLES old, target, phase, occupied
vars == <<old, target, phase, occupied>>
Clients == {1, 2}
Empty == <<0,0>>
Targets == {<<1,3>>, <<2,4>>, <<3,4>>}
Overlap(a,b) == a # Empty /\ b # Empty /\ a[1] < b[2] /\ b[1] < a[2]
Init == /\ old \in [Clients -> {Empty, <<5,6>>, <<6,7>>}]
        /\ ~Overlap(old[1],old[2])
        /\ target \in [Clients -> Targets]
        /\ occupied = old /\ phase = [i \in Clients |-> "start"]
Free(i) == ~Overlap(target[i], occupied[3-i])
Observe(i) == /\ phase[i] = "start"
              /\ phase' = [phase EXCEPT ![i] = IF old[i] # Empty \/ Free(i) THEN "ready" ELSE "conflict"]
              /\ UNCHANGED occupied
Commit(i) == /\ phase[i] = "ready"
             /\ LET ok == ~EnforceExclusion \/ Free(i)
                IN /\ phase' = [phase EXCEPT ![i] = IF ok THEN "accepted" ELSE "conflict"]
                   /\ occupied' = IF ok THEN [occupied EXCEPT ![i] = target[i]] ELSE occupied
Next == /\ UNCHANGED <<old,target>>
        /\ \E i \in Clients: Observe(i) \/ Commit(i)
Exclusive == ~Overlap(occupied[1],occupied[2])
AtomicResult == \A i \in Clients: occupied[i] = IF phase[i]="accepted" THEN target[i] ELSE old[i]
WinnerCount == (\A i \in Clients: phase[i] \in {"accepted","conflict"}) =>
               IF Overlap(target[1],target[2]) THEN (phase[1]="accepted") # (phase[2]="accepted")
               ELSE phase[1]="accepted" /\ phase[2]="accepted"
Spec == Init /\ [][Next]_vars
====
