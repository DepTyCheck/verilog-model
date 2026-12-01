-- Seed: 6139503463747243939,11309814752796497745

entity qfj is
  port (b : inout time);
end qfj;

architecture ppvt of qfj is
  
begin
  -- Single-driven assignments
  b <= b;
end ppvt;

library ieee;
use ieee.std_logic_1164.all;

entity dqcitrg is
  port (dm : in time; ml : inout std_logic; qkmbsdg : linkage integer);
end dqcitrg;

architecture t of dqcitrg is
  signal ro : time;
  signal chlhn : time;
begin
  bjczyn : entity work.qfj
    port map (b => chlhn);
  sookzbsdsc : entity work.qfj
    port map (b => ro);
  
  -- Multi-driven assignments
  ml <= '-';
  ml <= 'X';
end t;



-- Seed after: 16722743442525040073,11309814752796497745
