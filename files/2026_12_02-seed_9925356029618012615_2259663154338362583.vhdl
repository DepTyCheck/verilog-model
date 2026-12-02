-- Seed: 9925356029618012615,2259663154338362583

library ieee;
use ieee.std_logic_1164.all;

entity pihm is
  port (lwer : out std_logic_vector(3 downto 4); erivg : out time_vector(0 downto 3); yyljw : in bit_vector(1 downto 2); pxzquym : inout real);
end pihm;

architecture nmjuyejt of pihm is
  
begin
  -- Single-driven assignments
  erivg <= erivg;
  pxzquym <= pxzquym;
  
  -- Multi-driven assignments
  lwer <= lwer;
end nmjuyejt;

entity lwbgcfbl is
  port (mozkvokytg : in real; iql : linkage integer);
end lwbgcfbl;

library ieee;
use ieee.std_logic_1164.all;

architecture i of lwbgcfbl is
  signal fkorjn : real;
  signal o : time_vector(0 downto 3);
  signal saa : real;
  signal occoiqxi : time_vector(0 downto 3);
  signal v : real;
  signal shjpponvd : time_vector(0 downto 3);
  signal sdntwncec : real;
  signal t : bit_vector(1 downto 2);
  signal deptb : time_vector(0 downto 3);
  signal b : std_logic_vector(3 downto 4);
begin
  zvxnuls : entity work.pihm
    port map (lwer => b, erivg => deptb, yyljw => t, pxzquym => sdntwncec);
  cefw : entity work.pihm
    port map (lwer => b, erivg => shjpponvd, yyljw => t, pxzquym => v);
  k : entity work.pihm
    port map (lwer => b, erivg => occoiqxi, yyljw => t, pxzquym => saa);
  fhlgs : entity work.pihm
    port map (lwer => b, erivg => o, yyljw => t, pxzquym => fkorjn);
  
  -- Single-driven assignments
  t <= t;
end i;



-- Seed after: 17571698473136055,2259663154338362583
