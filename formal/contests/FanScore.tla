----------------------------- MODULE FanScore -----------------------------
(* Weighted fan support for a finalist, as music_contest_open_support counts it. *)
(* Each change is stamped with the phase it happened in. At the close a ghost    *)
(* records what the rules give; afterwards the implementation's count, built    *)
(* from current rows plus the rows kept on deletion, must keep giving it.       *)
(* Boolean constants remove one rule at a time for the negative controls.       *)
(* Exclusions and moderation are deliberate post-close changes, outside this model. *)
EXTENDS Naturals, FiniteSets
CONSTANTS Fans, Posts, ReactCap, CommentCap, KeepAtClose, CheckWindow, Capped, VerifiedBeforeClose
VARIABLES phase, follow, reacts, comments, deletedLate, verified, keptMember, keptReact, frozen

vars == <<phase, follow, reacts, comments, deletedLate, verified, keptMember, keptReact, frozen>>
Phases == {"before", "open", "closed"}
Min(a, b) == IF a < b THEN a ELSE b
MaxPoints == 5 + ReactCap + 2 * CommentCap

(* The rules, on the rows as they stand while the competition is open.  *)
RuleMember(f) == \E s \in Phases : <<f, s>> \in follow
RuleReacted(f) == {p \in Posts : <<f, p, "open">> \in reacts}
RuleCommented(f) == {p \in Posts : <<f, p, "open">> \in comments}
RuleEligible(f) == \E s \in Phases : <<f, s>> \in verified
Rules(f) == IF RuleEligible(f)
            THEN (IF RuleMember(f) THEN 5 ELSE 0) + Min(Cardinality(RuleReacted(f)), ReactCap)
                 + 2 * Min(Cardinality(RuleCommented(f)), CommentCap)
            ELSE 0

(* The implementation: membership from before the close or kept, activity in the window. *)
InWindow(s) == IF CheckWindow THEN s = "open" ELSE TRUE
Cap(n, c) == IF Capped THEN Min(n, c) ELSE n
Member(f) == (\E s \in {"before", "open"} : <<f, s>> \in follow) \/ f \in keptMember
Reacted(f) == {p \in Posts : (\E s \in Phases : <<f, p, s>> \in reacts /\ InWindow(s)) \/ <<f, p>> \in keptReact}
Commented(f) == {p \in Posts : \E s \in Phases : InWindow(s) /\
                   (<<f, p, s>> \in comments \/ (KeepAtClose /\ <<f, p, s>> \in deletedLate))}
Eligible(f) == \E s \in Phases : <<f, s>> \in verified /\ (VerifiedBeforeClose => s # "closed")
Impl(f) == IF Eligible(f)
           THEN (IF Member(f) THEN 5 ELSE 0) + Cap(Cardinality(Reacted(f)), ReactCap)
                + 2 * Cap(Cardinality(Commented(f)), CommentCap)
           ELSE 0

Init == /\ phase = "before" /\ follow = {} /\ reacts = {} /\ comments = {} /\ deletedLate = {}
        /\ verified = {} /\ keptMember = {} /\ keptReact = {} /\ frozen = [f \in Fans |-> 0]

Open == /\ phase = "before" /\ phase' = "open"
        /\ UNCHANGED <<follow, reacts, comments, deletedLate, verified, keptMember, keptReact, frozen>>
Close == /\ phase = "open" /\ phase' = "closed" /\ frozen' = [f \in Fans |-> Rules(f)]
         /\ UNCHANGED <<follow, reacts, comments, deletedLate, verified, keptMember, keptReact>>

Verify(f) == /\ ~\E s \in Phases : <<f, s>> \in verified
             /\ verified' = verified \cup {<<f, phase>>}
             /\ UNCHANGED <<phase, follow, reacts, comments, deletedLate, keptMember, keptReact, frozen>>
Follow(f) == /\ ~\E s \in Phases : <<f, s>> \in follow
             /\ follow' = follow \cup {<<f, phase>>}
             /\ UNCHANGED <<phase, reacts, comments, deletedLate, verified, keptMember, keptReact, frozen>>
(* The delete trigger keeps a membership that existed at the close. *)
Unfollow(f) == \E s \in Phases :
  /\ <<f, s>> \in follow /\ follow' = follow \ {<<f, s>>}
  /\ keptMember' = IF KeepAtClose /\ phase = "closed" /\ s # "closed" THEN keptMember \cup {f} ELSE keptMember
  /\ UNCHANGED <<phase, reacts, comments, deletedLate, verified, keptReact, frozen>>
React(f, p) == /\ ~\E s \in Phases : <<f, p, s>> \in reacts
               /\ reacts' = reacts \cup {<<f, p, phase>>}
               /\ UNCHANGED <<phase, follow, comments, deletedLate, verified, keptMember, keptReact, frozen>>
Unreact(f, p) == \E s \in Phases :
  /\ <<f, p, s>> \in reacts /\ reacts' = reacts \ {<<f, p, s>>}
  /\ keptReact' = IF KeepAtClose /\ phase = "closed" /\ s = "open" THEN keptReact \cup {<<f, p>>} ELSE keptReact
  /\ UNCHANGED <<phase, follow, comments, deletedLate, verified, keptMember, frozen>>
Comment(f, p) == /\ ~\E s \in Phases : <<f, p, s>> \in comments
                 /\ comments' = comments \cup {<<f, p, phase>>}
                 /\ UNCHANGED <<phase, follow, reacts, deletedLate, verified, keptMember, keptReact, frozen>>
(* An author's deletion is a state change; after the close it stays countable. *)
Uncomment(f, p) == \E s \in Phases :
  /\ <<f, p, s>> \in comments /\ comments' = comments \ {<<f, p, s>>}
  /\ deletedLate' = IF phase = "closed" THEN deletedLate \cup {<<f, p, s>>} ELSE deletedLate
  /\ UNCHANGED <<phase, follow, reacts, verified, keptMember, keptReact, frozen>>

Next == \/ Open \/ Close
        \/ \E f \in Fans : Verify(f) \/ Follow(f) \/ Unfollow(f)
        \/ \E f \in Fans, p \in Posts : React(f, p) \/ Unreact(f, p) \/ Comment(f, p) \/ Uncomment(f, p)
Spec == Init /\ [][Next]_vars

(* While open, the public table is exactly the rules. *)
LiveMatchesRules == phase = "open" => \A f \in Fans : Impl(f) = Rules(f)
(* After the close, nothing a fan does moves the score. *)
FrozenAtClose == phase = "closed" => \A f \in Fans : Impl(f) = frozen[f]
Bounded == \A f \in Fans : Impl(f) <= MaxPoints
=============================================================================
