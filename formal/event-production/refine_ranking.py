"""Generate a bounded differential check for the production scoring and ranking views."""
from itertools import product

# One independently eligible supporter for each project. Prior membership,
# following, reaction, project membership, and an upheld exclusion are independent.
states = list(product((False, True), repeat=5))


def score(state):
    prior, follows, reacts, member, excluded = state
    eligible = not member and not excluded
    fans = int(eligible and follows and not prior)
    reactions = int(eligible and reacts)
    return 3 * fans + reactions, fans, reactions


def boolean(value):
    return str(value).lower()


print("""
-- Executed only inside the rolled-back synthetic music_contest.sql transaction.
CREATE FUNCTION pg_temp.ranking_facts(candidate bigint, flags boolean[]) RETURNS void LANGUAGE plpgsql AS $$
BEGIN
  DELETE FROM music_contest_fan WHERE entry=candidate;
  DELETE FROM music_contest_reaction WHERE entry=candidate;
  DELETE FROM music_contest_exclusion WHERE entry=candidate;
  UPDATE music_contest_entry SET members=CASE WHEN flags[4] THEN ARRAY[artist,3::bigint] ELSE ARRAY[artist] END WHERE id=candidate;
  INSERT INTO music_contest_fan(entry,fan,prior,following) VALUES(candidate,3,flags[1],flags[2]);
  IF flags[3] THEN INSERT INTO music_contest_reaction VALUES(candidate,3); END IF;
  IF flags[5] THEN INSERT INTO music_contest_exclusion VALUES(candidate,3); END IF;
END $$;
DO $$ DECLARE r record; result bigint[]; BEGIN
  FOR r IN SELECT * FROM (VALUES""")
cases = []
for a, b in product(states, repeat=2):
    left, right = score(a), score(b)
    a_position = 1 + int(left[:2] < right[:2])
    b_position = 1 + int(right[:2] < left[:2])
    expected = (*left, a_position, *right, b_position)
    values = ['ARRAY[' + ','.join(map(boolean, side)) + ']' for side in (a, b)]
    values.append('ARRAY[' + ','.join(map(str, expected)) + ']::bigint[]')
    cases.append('(' + ','.join(values) + ')')
print(',\n'.join(cases))
print(""") AS specification(a,b,expected) LOOP
    PERFORM pg_temp.ranking_facts(1,r.a); PERFORM pg_temp.ranking_facts(2,r.b);
    SELECT ARRAY[x.points,x.fans,x.reactions,x.position,y.points,y.fans,y.reactions,y.position]
      INTO STRICT result FROM music_contest_ranking x CROSS JOIN music_contest_ranking y WHERE x.id=1 AND y.id=2;
    IF result IS DISTINCT FROM r.expected THEN RAISE EXCEPTION 'Ranking mismatch for %, %: % vs %',r.a,r.b,result,r.expected; END IF;
  END LOOP;
END $$;
""")
