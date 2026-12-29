-- Seed: 15464081754404085889,12666732293717370003

library ieee;
use ieee.std_logic_1164.all;

entity xorjru is
  port (puodezho : inout real; y : out std_logic; sw : buffer boolean);
end xorjru;

architecture yyfq of xorjru is
  
begin
  -- Single-driven assignments
  sw <= sw;
  
  -- Multi-driven assignments
  y <= 'U';
end yyfq;

library ieee;
use ieee.std_logic_1164.all;

entity p is
  port (bqt : inout real; k : inout real; lenm : linkage std_logic);
end p;

library ieee;
use ieee.std_logic_1164.all;

architecture pxhqgnweup of p is
  signal mmdtqcm : boolean;
  signal yex : std_logic;
  signal noxud : boolean;
  signal ibexqqru : std_logic;
begin
  selnr : entity work.xorjru
    port map (puodezho => bqt, y => ibexqqru, sw => noxud);
  pybff : entity work.xorjru
    port map (puodezho => k, y => yex, sw => mmdtqcm);
  
  -- Multi-driven assignments
  yex <= 'L';
end pxhqgnweup;



-- Seed after: 11917617506257697737,12666732293717370003
