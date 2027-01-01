----------------------------- MODULE Workspace -----------------------------
EXTENDS Integers, FiniteSets
CONSTANT Scenario, Unsafe
VARIABLES tickets, lastRead, edges, version, history, completed, plan, proposal, date, audit, leak
vars == <<tickets,lastRead,edges,version,history,completed,plan,proposal,date,audit,leak>>
Actors == {"producer","engineer","staff","guest","artist","client","outside"}
Versions == {3,4}
Choices == {"approved","changes"}
Nodes == {1,2,3}
Arcs == {e \in Nodes \X Nodes : e[1] # e[2]}
Cyclic(g) == \/ \E a,b \in Nodes : <<a,b>> \in g /\ <<b,a>> \in g
             \/ \E a,b,c \in Nodes : <<a,b>> \in g /\ <<b,c>> \in g /\ <<c,a>> \in g
Writers == {"producer1","producer2"}
Init == /\ tickets=[a \in Writers |-> <<0,0>>] /\ lastRead="none" /\ edges={} /\ version=3 /\ history={} /\ completed=FALSE
        /\ plan=0 /\ proposal=-1 /\ date=0 /\ audit=TRUE /\ leak=FALSE
Submit(a,e) == /\ tickets[a]= <<0,0>> /\ ~Cyclic(edges \cup {e})
               /\ tickets'=[tickets EXCEPT ![a]=e]
               /\ UNCHANGED <<lastRead,edges,version,history,completed,plan,proposal,date,audit,leak>>
CommitEdge(a) == LET e == tickets[a] IN
                 /\ e # <<0,0>> /\ tickets'=[tickets EXCEPT ![a]= <<0,0>>]
                 /\ edges'= IF Unsafe \/ ~Cyclic(edges \cup {e}) THEN edges \cup {e} ELSE edges
                 /\ UNCHANGED <<lastRead,version,history,completed,plan,proposal,date,audit,leak>>
Publish == /\ version=3 /\ version'=4 /\ completed'=FALSE
           /\ UNCHANGED <<tickets,lastRead,edges,history,plan,proposal,date,audit,leak>>
Decide(actor,seen,choice) ==
    LET old == {h \in history : h[1]=seen}
        record == <<seen,actor,choice>>
    IN /\ (actor="artist" \/ (actor="client" /\ choice="changes"))
       /\ IF record \in old THEN UNCHANGED <<history,completed>>
             ELSE /\ ((Unsafe /\ Scenario="review") \/ seen=version) /\ ((Unsafe /\ Scenario="decision") \/ old={})
                  /\ history'=history \cup {record} /\ completed'=(choice="approved")
       /\ UNCHANGED <<tickets,lastRead,edges,version,plan,proposal,date,audit,leak>>
Propose == /\ proposal'=plan
           /\ UNCHANGED <<tickets,lastRead,edges,version,history,completed,plan,date,audit,leak>>
Edit == /\ plan<2 /\ plan'=plan+1
        /\ UNCHANGED <<tickets,lastRead,edges,version,history,completed,proposal,date,audit,leak>>
Confirm(actor) == /\ actor="producer" /\ proposal>=0 /\ plan<2
                  /\ (Unsafe \/ proposal=plan) /\ audit'=(proposal=plan)
                  /\ date'=date+1 /\ plan'=plan+1 /\ proposal'=-1
                  /\ UNCHANGED <<tickets,lastRead,edges,version,history,completed,leak>>
\* Client has been granted only P's v3, while staff belong to P. PM-PROJECT-001: the guest
\* belongs to P but is assigned only task A, so it reads A's versions and nothing of task B.
Tasks == {"A","B"}
Read(actor,p,t,v) ==
    LET allowed == p="P" /\ (actor \in {"producer","engineer","staff"} \/ (actor="artist" /\ v=3)
                                \/ (actor="guest" /\ t="A"))
    IN /\ (allowed \/ Unsafe) /\ leak'=~allowed /\ lastRead'= <<actor,p,t,v>>
       /\ UNCHANGED <<tickets,edges,version,history,completed,plan,proposal,date,audit>>
\* Updating a task: the producer on any task of P; engineer, staff and guest only on task A,
\* which is assigned to them. Artists, clients and outsiders never update tasks.
Act(actor,p,t) ==
    LET allowed == p="P" /\ (actor="producer" \/ (actor \in {"engineer","staff","guest"} /\ t="A"))
    IN /\ (allowed \/ Unsafe) /\ leak'=~allowed /\ lastRead'= <<actor,p,t,0>>
       /\ UNCHANGED <<tickets,edges,version,history,completed,plan,proposal,date,audit>>
Next == CASE Scenario="graph" -> (\E a \in Writers,e \in Arcs : Submit(a,e)) \/ (\E a \in Writers : CommitEdge(a))
          [] Scenario \in {"review","decision"} -> Publish \/ \E a \in Actors,v \in Versions,c \in Choices : Decide(a,v,c)
          [] Scenario="plan" -> Propose \/ Edit \/ \E a \in Actors : Confirm(a)
          [] OTHER -> \E a \in Actors,p \in {"P","Q"},t \in Tasks : Act(a,p,t) \/ \E v \in Versions : Read(a,p,t,v)
Spec == Init /\ [][Next]_vars
Acyclic == ~Cyclic(edges)
CurrentApproval == ~completed \/ <<version,"artist","approved">> \in history
UniqueDecision == \A v \in Versions : Cardinality({h \in history : h[1]=v})<=1
PlanSafe == audit /\ date<=plan
Private == ~leak
=============================================================================
