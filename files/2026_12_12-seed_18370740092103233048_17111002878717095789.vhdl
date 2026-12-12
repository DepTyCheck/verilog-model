-- Seed: 18370740092103233048,17111002878717095789

entity lvkg is
  port (chr : out real; eev : buffer time_vector(1 to 0));
end lvkg;

architecture vm of lvkg is
  
begin
  -- Single-driven assignments
  eev <= (others => 0 ns);
  chr <= 16#B_9_6_9_2.3E2D3#;
end vm;

library ieee;
use ieee.std_logic_1164.all;

entity wvcxarkh is
  port (yoqes : in bit; urhcnhgia : out std_logic; okumbroqr : out std_logic_vector(2 to 1));
end wvcxarkh;

architecture vfqjjz of wvcxarkh is
  signal d : time_vector(1 to 0);
  signal od : real;
  signal v : time_vector(1 to 0);
  signal wbsx : real;
  signal ykoqwltdda : time_vector(1 to 0);
  signal urvdj : real;
begin
  msg : entity work.lvkg
    port map (chr => urvdj, eev => ykoqwltdda);
  ztbtvhxkxr : entity work.lvkg
    port map (chr => wbsx, eev => v);
  bqsimvxw : entity work.lvkg
    port map (chr => od, eev => d);
end vfqjjz;

library ieee;
use ieee.std_logic_1164.all;

entity wfztpgodgb is
  port (znksfxoxl : buffer real; rgkei : inout std_logic; qzxtawm : buffer real);
end wfztpgodgb;

architecture ichb of wfztpgodgb is
  signal dqejr : time_vector(1 to 0);
  signal kdtwq : real;
begin
  yfw : entity work.lvkg
    port map (chr => kdtwq, eev => dqejr);
  
  -- Single-driven assignments
  znksfxoxl <= 2.310;
  qzxtawm <= 0_2_4_1.33100;
  
  -- Multi-driven assignments
  rgkei <= rgkei;
  rgkei <= 'X';
end ichb;



-- Seed after: 8948664244514088277,17111002878717095789
