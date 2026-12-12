-- Seed: 11553476638956289431,17111002878717095789

entity stcvdae is
  port (nsbpddvk : buffer boolean_vector(2 to 4); tvslbg : inout time);
end stcvdae;

architecture zrsxkdlit of stcvdae is
  
begin
  -- Single-driven assignments
  tvslbg <= 0_3_1 ps;
  nsbpddvk <= nsbpddvk;
end zrsxkdlit;

library ieee;
use ieee.std_logic_1164.all;

entity l is
  port (iesyoafvjh : inout std_logic; efjyxa : buffer real; yghjyo : buffer real_vector(4 to 1); exvhanhbug : in integer);
end l;

architecture ewpqpaj of l is
  signal pjviaw : time;
  signal mqtug : boolean_vector(2 to 4);
  signal yyahseptjy : time;
  signal tdlxapupwv : boolean_vector(2 to 4);
  signal zzagdoi : time;
  signal kccct : boolean_vector(2 to 4);
  signal bghcfm : time;
  signal u : boolean_vector(2 to 4);
begin
  fy : entity work.stcvdae
    port map (nsbpddvk => u, tvslbg => bghcfm);
  vhrvrvnq : entity work.stcvdae
    port map (nsbpddvk => kccct, tvslbg => zzagdoi);
  dlvpvkhuxr : entity work.stcvdae
    port map (nsbpddvk => tdlxapupwv, tvslbg => yyahseptjy);
  kzthexj : entity work.stcvdae
    port map (nsbpddvk => mqtug, tvslbg => pjviaw);
  
  -- Single-driven assignments
  yghjyo <= (others => 0.0);
  efjyxa <= efjyxa;
  
  -- Multi-driven assignments
  iesyoafvjh <= iesyoafvjh;
  iesyoafvjh <= iesyoafvjh;
end ewpqpaj;



-- Seed after: 9216436164453989490,17111002878717095789
