---------------------------- MODULE FanIdentity ----------------------------
(* Binding a phone to an account from an incoming WhatsApp message.          *)
(* A binding reads in one step and writes in another, so two messages can   *)
(* race. Boolean constants remove one rule at a time; a second phone for   *)
(* one account needs both the spent code and the account key removed.     *)
EXTENDS Naturals, FiniteSets
CONSTANTS Accounts, Phones, UniquePhone, OnePhonePerAccount, CheckExpiry, OnlyIncoming, ConsumeCode
VARIABLES live, expired, bound, sent, pending

vars == <<live, expired, bound, sent, pending>>
Init == /\ live = {} /\ expired = {} /\ bound = {} /\ sent = {} /\ pending = {}

Start(a) == /\ a \notin live /\ ~\E b \in bound : b[1] = a
            /\ live' = live \cup {a} /\ expired' = expired \ {a}
            /\ UNCHANGED <<bound, sent, pending>>
Expire(a) == /\ a \in live /\ live' = live \ {a} /\ expired' = expired \cup {a}
             /\ UNCHANGED <<bound, sent, pending>>

(* A message from phone p carrying account a's code; incoming or our own reply. *)
Message(p, a, dir) == /\ a \in live \cup expired /\ <<p, a, dir>> \notin sent
                      /\ sent' = sent \cup {<<p, a, dir>>}
                      /\ pending' = pending \cup {<<p, a, dir>>}
                      /\ UNCHANGED <<live, expired, bound>>

(* The trigger: checks, then writes. Unique keys make the check and the      *)
(* write one step; without them a concurrent binding can slip in between.   *)
Bind(m) == /\ m \in pending
           /\ pending' = pending \ {m}
           /\ LET p == m[1] a == m[2] ok == /\ (OnlyIncoming => m[3] = "in")
                                            /\ (CheckExpiry => a \in live)
                                            /\ (UniquePhone => ~\E b \in bound : b[2] = p)
                                            /\ (OnePhonePerAccount => ~\E b \in bound : b[1] = a)
              IN /\ bound' = IF ok THEN bound \cup {<<a, p>>} ELSE bound
                 /\ live' = IF ok /\ ConsumeCode THEN live \ {a} ELSE live
           /\ UNCHANGED <<expired, sent>>

Next == \/ \E a \in Accounts : Start(a) \/ Expire(a)
        \/ \E p \in Phones, a \in Accounts, d \in {"in", "out"} : Message(p, a, d)
        \/ \E m \in pending : Bind(m)
Spec == Init /\ [][Next]_vars

OnePersonPerPhone == \A x, y \in bound : x[2] = y[2] => x[1] = y[1]
OnePhonePerAccount_ == \A x, y \in bound : x[1] = y[1] => x[2] = y[2]
BoundBySender == \A b \in bound : <<b[2], b[1], "in">> \in sent
=============================================================================
