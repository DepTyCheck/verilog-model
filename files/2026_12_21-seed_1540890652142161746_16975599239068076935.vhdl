-- Seed: 1540890652142161746,16975599239068076935

entity kthwicvyr is
  port (sm : in time_vector(2 to 1); tolfhkbj : buffer integer; qkvpunpmc : buffer integer);
end kthwicvyr;

architecture lo of kthwicvyr is
  
begin
  -- Single-driven assignments
  qkvpunpmc <= tolfhkbj;
  tolfhkbj <= 8#5_6_2_2_4#;
end lo;

entity rtkvzqh is
  port (fhw : in time_vector(4 to 0); foolerote : out real);
end rtkvzqh;

architecture kfxebhmyv of rtkvzqh is
  signal hzcchv : integer;
  signal pfddgphw : integer;
  signal tguvccfabc : time_vector(2 to 1);
  signal en : integer;
  signal jhhqy : integer;
  signal bkigzvu : integer;
  signal oozh : integer;
  signal jmd : integer;
  signal ftbth : integer;
begin
  nqhdvchg : entity work.kthwicvyr
    port map (sm => fhw, tolfhkbj => ftbth, qkvpunpmc => jmd);
  h : entity work.kthwicvyr
    port map (sm => fhw, tolfhkbj => oozh, qkvpunpmc => bkigzvu);
  heyekvsm : entity work.kthwicvyr
    port map (sm => fhw, tolfhkbj => jhhqy, qkvpunpmc => en);
  qhw : entity work.kthwicvyr
    port map (sm => tguvccfabc, tolfhkbj => pfddgphw, qkvpunpmc => hzcchv);
  
  -- Single-driven assignments
  foolerote <= 16#AE09.9#;
  tguvccfabc <= fhw;
end kfxebhmyv;

library ieee;
use ieee.std_logic_1164.all;

entity qgupshldfh is
  port (mmjlfm : inout severity_level; gux : inout integer; mlhimo : in std_logic);
end qgupshldfh;

architecture yk of qgupshldfh is
  signal mckhuzszge : integer;
  signal aqfwlfnvwi : time_vector(2 to 1);
begin
  ex : entity work.kthwicvyr
    port map (sm => aqfwlfnvwi, tolfhkbj => gux, qkvpunpmc => mckhuzszge);
end yk;



-- Seed after: 3397717812447596136,16975599239068076935
