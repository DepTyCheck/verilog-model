-- Seed: 17700266952502693510,4483133019030050441

library ieee;
use ieee.std_logic_1164.all;

entity riuhoyuac is
  port (lpndpokmz : out std_logic; iyzhmykom : inout integer; we : in integer);
end riuhoyuac;

architecture zt of riuhoyuac is
  
begin
  -- Single-driven assignments
  iyzhmykom <= we;
  
  -- Multi-driven assignments
  lpndpokmz <= 'Z';
end zt;

library ieee;
use ieee.std_logic_1164.all;

entity ay is
  port (dkmjzp : out std_logic_vector(2 downto 1); qlauuylvrk : buffer time);
end ay;

library ieee;
use ieee.std_logic_1164.all;

architecture wrjbltdczl of ay is
  signal itfapckoq : std_logic;
  signal ighjnyj : integer;
  signal azieujiyey : integer;
  signal o : integer;
  signal fjal : integer;
  signal obdjo : std_logic;
begin
  mpwr : entity work.riuhoyuac
    port map (lpndpokmz => obdjo, iyzhmykom => fjal, we => o);
  hrvlr : entity work.riuhoyuac
    port map (lpndpokmz => obdjo, iyzhmykom => azieujiyey, we => ighjnyj);
  meangry : entity work.riuhoyuac
    port map (lpndpokmz => obdjo, iyzhmykom => o, we => fjal);
  xejaajk : entity work.riuhoyuac
    port map (lpndpokmz => itfapckoq, iyzhmykom => ighjnyj, we => fjal);
  
  -- Single-driven assignments
  qlauuylvrk <= qlauuylvrk;
  
  -- Multi-driven assignments
  itfapckoq <= 'U';
  obdjo <= obdjo;
end wrjbltdczl;



-- Seed after: 2723558307763533073,4483133019030050441
