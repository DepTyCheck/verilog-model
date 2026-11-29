-- Seed: 11038009373439962333,13336116871805595947

library ieee;
use ieee.std_logic_1164.all;

entity aych is
  port (ssmpycqs : buffer std_logic);
end aych;

architecture d of aych is
  
begin
  
end d;

entity rlmf is
  port (x : buffer severity_level; jes : out time; p : linkage real);
end rlmf;

library ieee;
use ieee.std_logic_1164.all;

architecture t of rlmf is
  signal bjqk : std_logic;
  signal sxr : std_logic;
  signal ifvlwm : std_logic;
begin
  jnju : entity work.aych
    port map (ssmpycqs => ifvlwm);
  fpuwxxvdu : entity work.aych
    port map (ssmpycqs => sxr);
  isge : entity work.aych
    port map (ssmpycqs => bjqk);
  tctpk : entity work.aych
    port map (ssmpycqs => ifvlwm);
  
  -- Single-driven assignments
  jes <= 2 ps;
  x <= x;
  
  -- Multi-driven assignments
  ifvlwm <= 'Z';
  ifvlwm <= '1';
  ifvlwm <= '-';
end t;



-- Seed after: 1088643321721109347,13336116871805595947
