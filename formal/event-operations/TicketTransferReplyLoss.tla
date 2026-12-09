---- MODULE TicketTransferReplyLoss ----
EXTENDS Naturals
CONSTANTS ReplayRotates, ReadCurrent
VARIABLES phase, version, recovered, retryStatus
vars == <<phase, version, recovered, retryStatus>>
Init == /\ phase = "send" /\ version = 0 /\ recovered = 0 /\ retryStatus = 0
\* One invitation, recipient, and outstanding request. Zero denotes the buyer's QR.
\* At timeout the recipient has obtained no QR, regardless of the commit outcome.
Timeout == /\ phase = "send" /\ phase' = "unknown" /\ version' \in {0,1}
           /\ UNCHANGED <<recovered,retryStatus>>
Retry == /\ phase = "unknown"
         /\ LET accepted == version = 0 \/ ReplayRotates
            IN /\ version' = IF accepted THEN version+1 ELSE version
               /\ retryStatus' = IF accepted THEN 200 ELSE 409
               /\ recovered' = IF accepted THEN version' ELSE recovered
               /\ phase' = IF accepted THEN "ready" ELSE "list"
ReadTickets == /\ phase = "list" /\ phase' = "ready" /\ recovered' = IF ReadCurrent THEN version ELSE 0
               /\ UNCHANGED <<version,retryStatus>>
Present == /\ phase = "ready" /\ recovered = version /\ recovered > 0
           /\ phase' = "admitted" /\ UNCHANGED <<version,recovered,retryStatus>>
Next == Timeout \/ Retry \/ ReadTickets \/ Present
SingleRotation == version <= 1
CorrectCredential == phase \in {"ready","admitted"} => recovered = 1 /\ recovered = version
NoRecoveryAfterConflict == ~(phase = "admitted" /\ retryStatus = 409)
\* A retry, a successful holder read when needed, and a scan eventually run.
Spec == Init /\ [][Next]_vars /\ WF_vars(Next)
EventuallyAdmitted == <>(phase = "admitted")
====
