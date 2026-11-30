-- Seed: 6555312993273615868,7238686350823622105

entity rxwnmz is
  port (izhyiuejik : inout real; vsxnhhk : out real; dbmqwj : linkage integer);
end rxwnmz;

architecture iz of rxwnmz is
  
begin
  -- Single-driven assignments
  vsxnhhk <= 1_2_0.1334;
  izhyiuejik <= vsxnhhk;
end iz;

entity bktd is
  port (qb : buffer boolean; hf : buffer time; hetn : linkage real);
end bktd;

architecture gljgg of bktd is
  
begin
  -- Single-driven assignments
  qb <= TRUE;
  hf <= hf;
end gljgg;

library ieee;
use ieee.std_logic_1164.all;

entity pbolpbkt is
  port (rpwhtbj : inout time; va : buffer time; oi : buffer std_logic);
end pbolpbkt;

architecture ixki of pbolpbkt is
  signal inig : integer;
  signal bs : real;
  signal aonzk : real;
  signal bdky : integer;
  signal fpudgosj : real;
  signal uouyy : real;
  signal faak : real;
  signal pqwdzpwbo : time;
  signal u : boolean;
  signal thhud : real;
  signal psxlqzget : boolean;
begin
  kaerftcndw : entity work.bktd
    port map (qb => psxlqzget, hf => va, hetn => thhud);
  rraxh : entity work.bktd
    port map (qb => u, hf => pqwdzpwbo, hetn => faak);
  lohqejge : entity work.rxwnmz
    port map (izhyiuejik => uouyy, vsxnhhk => fpudgosj, dbmqwj => bdky);
  amwl : entity work.rxwnmz
    port map (izhyiuejik => aonzk, vsxnhhk => bs, dbmqwj => inig);
  
  -- Single-driven assignments
  rpwhtbj <= va;
  
  -- Multi-driven assignments
  oi <= 'Z';
end ixki;



-- Seed after: 3408816079266621347,7238686350823622105
