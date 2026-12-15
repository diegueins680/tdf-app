-------------------------- MODULE NotificationLease --------------------------
EXTENDS Naturals
CONSTANTS StaleClock, IgnoreLease, StaleClaimClock
Workers == {1,2}
VARIABLES state, clock, lease, attempts, requestClock, waiting,
          acceptedAt, acceptedLease, claimAt, expires
vars == <<state,clock,lease,attempts,requestClock,waiting,
          acceptedAt,acceptedLease,claimAt,expires>>
Init == /\ state="pending" /\ clock=0 /\ lease=0 /\ attempts=0
        /\ requestClock=[w \in Workers |-> 0] /\ waiting={}
        /\ acceptedAt=0 /\ acceptedLease=0 /\ claimAt=0 /\ expires=0
Claim == /\ (state="pending" \/ (state="processing" /\ clock>=expires))
         /\ attempts<2
         /\ lease'=attempts+1 /\ attempts'=attempts+1 /\ state'="processing"
         /\ claimAt'=clock /\ expires'=IF StaleClaimClock THEN 2 ELSE clock+2
         /\ UNCHANGED <<clock,requestClock,waiting,acceptedAt,acceptedLease>>
BeginFinish(w) ==
  /\ state="processing" /\ w=lease /\ w \notin waiting
  /\ requestClock'=[requestClock EXCEPT ![w]=clock] /\ waiting'=waiting \cup {w}
  /\ UNCHANGED <<state,clock,lease,attempts,acceptedAt,acceptedLease,claimAt,expires>>
Tick == /\ clock<3 /\ clock'=clock+1
        /\ UNCHANGED <<state,lease,attempts,requestClock,waiting,acceptedAt,acceptedLease,claimAt,expires>>
Finish(w) ==
  /\ w \in waiting /\ waiting'=waiting \ {w}
  /\ LET ok == /\ state="processing" /\ (IgnoreLease \/ w=lease)
               /\ (IF StaleClock THEN requestClock[w] ELSE clock)<expires
     IN /\ state'=IF ok THEN "accepted" ELSE state
        /\ acceptedAt'=IF ok THEN clock ELSE acceptedAt
        /\ acceptedLease'=IF ok THEN w ELSE acceptedLease
  /\ UNCHANGED <<clock,lease,attempts,requestClock,claimAt,expires>>
Next == Claim \/ Tick \/ (\E w \in Workers: BeginFinish(w) \/ Finish(w))
FreshClaim == attempts>0 => expires>=claimAt+2
CurrentLease == state="accepted" => acceptedLease=lease
UnexpiredCompletion == state="accepted" => acceptedAt<expires
NoWaitingAcrossHandoff == ~(acceptedLease=2 /\ 1 \in waiting)
Spec == Init /\ [][Next]_vars
=============================================================================
