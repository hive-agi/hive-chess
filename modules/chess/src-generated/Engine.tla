---- MODULE Engine ----
EXTENDS Integers

VARIABLES bestmove_owed, phase, position_set

vars == <<bestmove_owed, phase, position_set>>

TypeOK ==
  [bestmove_owed |-> bestmove_owed, phase |-> phase, position_set |-> position_set] \in {[bestmove_owed |-> 0, phase |-> ":down", position_set |-> FALSE], [bestmove_owed |-> 0, phase |-> ":down", position_set |-> TRUE], [bestmove_owed |-> 0, phase |-> ":handshake", position_set |-> FALSE], [bestmove_owed |-> 0, phase |-> ":handshake", position_set |-> TRUE], [bestmove_owed |-> 0, phase |-> ":idle", position_set |-> FALSE], [bestmove_owed |-> 0, phase |-> ":idle", position_set |-> TRUE], [bestmove_owed |-> 0, phase |-> ":quit", position_set |-> FALSE], [bestmove_owed |-> 0, phase |-> ":quit", position_set |-> TRUE], [bestmove_owed |-> 0, phase |-> ":searching", position_set |-> FALSE], [bestmove_owed |-> 0, phase |-> ":searching", position_set |-> TRUE], [bestmove_owed |-> 0, phase |-> ":stopping", position_set |-> FALSE], [bestmove_owed |-> 0, phase |-> ":stopping", position_set |-> TRUE], [bestmove_owed |-> 1, phase |-> ":down", position_set |-> FALSE], [bestmove_owed |-> 1, phase |-> ":down", position_set |-> TRUE], [bestmove_owed |-> 1, phase |-> ":handshake", position_set |-> FALSE], [bestmove_owed |-> 1, phase |-> ":handshake", position_set |-> TRUE], [bestmove_owed |-> 1, phase |-> ":idle", position_set |-> FALSE], [bestmove_owed |-> 1, phase |-> ":idle", position_set |-> TRUE], [bestmove_owed |-> 1, phase |-> ":quit", position_set |-> FALSE], [bestmove_owed |-> 1, phase |-> ":quit", position_set |-> TRUE], [bestmove_owed |-> 1, phase |-> ":searching", position_set |-> FALSE], [bestmove_owed |-> 1, phase |-> ":searching", position_set |-> TRUE], [bestmove_owed |-> 1, phase |-> ":stopping", position_set |-> FALSE], [bestmove_owed |-> 1, phase |-> ":stopping", position_set |-> TRUE]}

Init ==
  /\ bestmove_owed = 0
  /\ phase = ":down"
  /\ position_set = FALSE

Domain_chess_best_move == [bestmove_owed |-> bestmove_owed, phase |-> phase, position_set |-> position_set] \in {[bestmove_owed |-> 0, phase |-> ":down", position_set |-> FALSE], [bestmove_owed |-> 0, phase |-> ":handshake", position_set |-> FALSE], [bestmove_owed |-> 0, phase |-> ":idle", position_set |-> FALSE], [bestmove_owed |-> 0, phase |-> ":idle", position_set |-> TRUE], [bestmove_owed |-> 0, phase |-> ":quit", position_set |-> FALSE], [bestmove_owed |-> 0, phase |-> ":quit", position_set |-> TRUE], [bestmove_owed |-> 1, phase |-> ":searching", position_set |-> TRUE], [bestmove_owed |-> 1, phase |-> ":stopping", position_set |-> TRUE]}

Domain_chess_crash == [bestmove_owed |-> bestmove_owed, phase |-> phase, position_set |-> position_set] \in {[bestmove_owed |-> 0, phase |-> ":down", position_set |-> FALSE], [bestmove_owed |-> 0, phase |-> ":handshake", position_set |-> FALSE], [bestmove_owed |-> 0, phase |-> ":idle", position_set |-> FALSE], [bestmove_owed |-> 0, phase |-> ":idle", position_set |-> TRUE], [bestmove_owed |-> 0, phase |-> ":quit", position_set |-> FALSE], [bestmove_owed |-> 0, phase |-> ":quit", position_set |-> TRUE], [bestmove_owed |-> 1, phase |-> ":searching", position_set |-> TRUE], [bestmove_owed |-> 1, phase |-> ":stopping", position_set |-> TRUE]}

Domain_chess_go == [bestmove_owed |-> bestmove_owed, phase |-> phase, position_set |-> position_set] \in {[bestmove_owed |-> 0, phase |-> ":down", position_set |-> FALSE], [bestmove_owed |-> 0, phase |-> ":handshake", position_set |-> FALSE], [bestmove_owed |-> 0, phase |-> ":idle", position_set |-> FALSE], [bestmove_owed |-> 0, phase |-> ":idle", position_set |-> TRUE], [bestmove_owed |-> 0, phase |-> ":quit", position_set |-> FALSE], [bestmove_owed |-> 0, phase |-> ":quit", position_set |-> TRUE], [bestmove_owed |-> 1, phase |-> ":searching", position_set |-> TRUE], [bestmove_owed |-> 1, phase |-> ":stopping", position_set |-> TRUE]}

Domain_chess_launch == [bestmove_owed |-> bestmove_owed, phase |-> phase, position_set |-> position_set] \in {[bestmove_owed |-> 0, phase |-> ":down", position_set |-> FALSE], [bestmove_owed |-> 0, phase |-> ":handshake", position_set |-> FALSE], [bestmove_owed |-> 0, phase |-> ":idle", position_set |-> FALSE], [bestmove_owed |-> 0, phase |-> ":idle", position_set |-> TRUE], [bestmove_owed |-> 0, phase |-> ":quit", position_set |-> FALSE], [bestmove_owed |-> 0, phase |-> ":quit", position_set |-> TRUE], [bestmove_owed |-> 1, phase |-> ":searching", position_set |-> TRUE], [bestmove_owed |-> 1, phase |-> ":stopping", position_set |-> TRUE]}

Domain_chess_quit == [bestmove_owed |-> bestmove_owed, phase |-> phase, position_set |-> position_set] \in {[bestmove_owed |-> 0, phase |-> ":down", position_set |-> FALSE], [bestmove_owed |-> 0, phase |-> ":handshake", position_set |-> FALSE], [bestmove_owed |-> 0, phase |-> ":idle", position_set |-> FALSE], [bestmove_owed |-> 0, phase |-> ":idle", position_set |-> TRUE], [bestmove_owed |-> 0, phase |-> ":quit", position_set |-> FALSE], [bestmove_owed |-> 0, phase |-> ":quit", position_set |-> TRUE], [bestmove_owed |-> 1, phase |-> ":searching", position_set |-> TRUE], [bestmove_owed |-> 1, phase |-> ":stopping", position_set |-> TRUE]}

Domain_chess_ready == [bestmove_owed |-> bestmove_owed, phase |-> phase, position_set |-> position_set] \in {[bestmove_owed |-> 0, phase |-> ":down", position_set |-> FALSE], [bestmove_owed |-> 0, phase |-> ":handshake", position_set |-> FALSE], [bestmove_owed |-> 0, phase |-> ":idle", position_set |-> FALSE], [bestmove_owed |-> 0, phase |-> ":idle", position_set |-> TRUE], [bestmove_owed |-> 0, phase |-> ":quit", position_set |-> FALSE], [bestmove_owed |-> 0, phase |-> ":quit", position_set |-> TRUE], [bestmove_owed |-> 1, phase |-> ":searching", position_set |-> TRUE], [bestmove_owed |-> 1, phase |-> ":stopping", position_set |-> TRUE]}

Domain_chess_set_position == [bestmove_owed |-> bestmove_owed, phase |-> phase, position_set |-> position_set] \in {[bestmove_owed |-> 0, phase |-> ":down", position_set |-> FALSE], [bestmove_owed |-> 0, phase |-> ":handshake", position_set |-> FALSE], [bestmove_owed |-> 0, phase |-> ":idle", position_set |-> FALSE], [bestmove_owed |-> 0, phase |-> ":idle", position_set |-> TRUE], [bestmove_owed |-> 0, phase |-> ":quit", position_set |-> FALSE], [bestmove_owed |-> 0, phase |-> ":quit", position_set |-> TRUE], [bestmove_owed |-> 1, phase |-> ":searching", position_set |-> TRUE], [bestmove_owed |-> 1, phase |-> ":stopping", position_set |-> TRUE]}

Domain_chess_stop == [bestmove_owed |-> bestmove_owed, phase |-> phase, position_set |-> position_set] \in {[bestmove_owed |-> 0, phase |-> ":down", position_set |-> FALSE], [bestmove_owed |-> 0, phase |-> ":handshake", position_set |-> FALSE], [bestmove_owed |-> 0, phase |-> ":idle", position_set |-> FALSE], [bestmove_owed |-> 0, phase |-> ":idle", position_set |-> TRUE], [bestmove_owed |-> 0, phase |-> ":quit", position_set |-> FALSE], [bestmove_owed |-> 0, phase |-> ":quit", position_set |-> TRUE], [bestmove_owed |-> 1, phase |-> ":searching", position_set |-> TRUE], [bestmove_owed |-> 1, phase |-> ":stopping", position_set |-> TRUE]}

Action_chess_best_move_1 ==
  /\ Domain_chess_best_move
  /\ (phase \in {":searching", ":stopping"})
  /\ bestmove_owed' = (0)
  /\ phase' = (":idle")
  /\ UNCHANGED <<position_set>>
  /\ Domain_chess_best_move'

Action_chess_crash_1 ==
  /\ Domain_chess_crash
  /\ (phase \in {":handshake", ":idle", ":searching", ":stopping"})
  /\ bestmove_owed' = (0)
  /\ phase' = (":down")
  /\ position_set' = (FALSE)
  /\ Domain_chess_crash'

Action_chess_go_1 ==
  /\ Domain_chess_go
  /\ (((phase = ":idle") /\ (position_set = TRUE)))
  /\ bestmove_owed' = (1)
  /\ phase' = (":searching")
  /\ UNCHANGED <<position_set>>
  /\ Domain_chess_go'

Action_chess_launch_1 ==
  /\ Domain_chess_launch
  /\ ((phase = ":down"))
  /\ phase' = (":handshake")
  /\ UNCHANGED <<bestmove_owed, position_set>>
  /\ Domain_chess_launch'

Action_chess_quit_1 ==
  /\ Domain_chess_quit
  /\ (phase \in {":handshake", ":idle"})
  /\ phase' = (":quit")
  /\ position_set' = (FALSE)
  /\ UNCHANGED <<bestmove_owed>>
  /\ Domain_chess_quit'

Action_chess_ready_1 ==
  /\ Domain_chess_ready
  /\ ((phase = ":handshake"))
  /\ phase' = (":idle")
  /\ UNCHANGED <<bestmove_owed, position_set>>
  /\ Domain_chess_ready'

Action_chess_set_position_1 ==
  /\ Domain_chess_set_position
  /\ ((phase = ":idle"))
  /\ position_set' = (TRUE)
  /\ UNCHANGED <<bestmove_owed, phase>>
  /\ Domain_chess_set_position'

Action_chess_stop_1 ==
  /\ Domain_chess_stop
  /\ ((phase = ":searching"))
  /\ phase' = (":stopping")
  /\ UNCHANGED <<bestmove_owed, position_set>>
  /\ Domain_chess_stop'

Next ==
  \/ Action_chess_best_move_1
  \/ Action_chess_crash_1
  \/ Action_chess_go_1
  \/ Action_chess_launch_1
  \/ Action_chess_quit_1
  \/ Action_chess_ready_1
  \/ Action_chess_set_position_1
  \/ Action_chess_stop_1

Spec == Init /\ [][Next]_vars /\ WF_vars(Action_chess_best_move_1)

StaysInDomain ==
  /\ (Domain_chess_best_move /\ (phase \in {":searching", ":stopping"})) => ENABLED Action_chess_best_move_1
  /\ (Domain_chess_crash /\ (phase \in {":handshake", ":idle", ":searching", ":stopping"})) => ENABLED Action_chess_crash_1
  /\ (Domain_chess_go /\ (((phase = ":idle") /\ (position_set = TRUE)))) => ENABLED Action_chess_go_1
  /\ (Domain_chess_launch /\ ((phase = ":down"))) => ENABLED Action_chess_launch_1
  /\ (Domain_chess_quit /\ (phase \in {":handshake", ":idle"})) => ENABLED Action_chess_quit_1
  /\ (Domain_chess_ready /\ ((phase = ":handshake"))) => ENABLED Action_chess_ready_1
  /\ (Domain_chess_set_position /\ ((phase = ":idle"))) => ENABLED Action_chess_set_position_1
  /\ (Domain_chess_stop /\ ((phase = ":searching"))) => ENABLED Action_chess_stop_1

Invariant_chess_bestmove_owed_only_while_searching ==
  (((bestmove_owed = 1)) => ((phase \in {":searching", ":stopping"})))

Invariant_chess_no_position_before_ready ==
  (((phase \in {":down", ":handshake"})) => ((position_set = FALSE)))

Invariant_chess_search_needs_position ==
  (((phase \in {":searching", ":stopping"})) => ((position_set = TRUE)))

Invariant_chess_searching_owes_bestmove ==
  (((phase \in {":searching", ":stopping"})) => ((bestmove_owed = 1)))

LeadsTo_chess_search_ends ==
  (phase \in {":searching", ":stopping"}) ~> (phase \in {":down", ":idle"})

====
