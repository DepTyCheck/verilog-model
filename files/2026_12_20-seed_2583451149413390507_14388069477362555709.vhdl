-- Seed: 2583451149413390507,14388069477362555709

library ieee;
use ieee.std_logic_1164.all;

entity empapw is
  port (klzbxkjrl : linkage real; hmbu : linkage std_logic);
end empapw;

architecture xfhb of empapw is
  
begin
  
end xfhb;

library ieee;
use ieee.std_logic_1164.all;

entity zkkqao is
  port (kquk : linkage boolean; jiqhdgngw : in std_logic; prb : inout std_logic);
end zkkqao;

architecture t of zkkqao is
  signal qaobkwacw : real;
begin
  x : entity work.empapw
    port map (klzbxkjrl => qaobkwacw, hmbu => prb);
  
  -- Multi-driven assignments
  prb <= prb;
  prb <= 'L';
  prb <= jiqhdgngw;
  prb <= prb;
end t;

library ieee;
use ieee.std_logic_1164.all;

entity usbtsmjwm is
  port (o : out std_logic; ufhz : inout time; mywtubrf : in time; ziwuhcl : inout std_logic_vector(1 downto 0));
end usbtsmjwm;

library ieee;
use ieee.std_logic_1164.all;

architecture koz of usbtsmjwm is
  signal t : std_logic;
  signal v : real;
  signal gsvruf : real;
begin
  jpn : entity work.empapw
    port map (klzbxkjrl => gsvruf, hmbu => o);
  kigftyyx : entity work.empapw
    port map (klzbxkjrl => v, hmbu => t);
  
  -- Single-driven assignments
  ufhz <= 2_3_3_2_4 ms;
  
  -- Multi-driven assignments
  ziwuhcl <= "1H";
  ziwuhcl <= ziwuhcl;
end koz;



-- Seed after: 10723805297419462021,14388069477362555709
