-- Seed: 18262232508223643945,6550258720498920545

library ieee;
use ieee.std_logic_1164.all;

entity l is
  port (j : inout real; scbcyhsq : out integer_vector(0 to 4); foxvvnba : out std_logic_vector(2 to 3));
end l;

architecture qthuafoy of l is
  
begin
  -- Multi-driven assignments
  foxvvnba <= "H0";
  foxvvnba <= ('H', 'W');
  foxvvnba <= "LH";
  foxvvnba <= "ZX";
end qthuafoy;

entity jjuwb is
  port (hjwn : buffer real; f : buffer severity_level);
end jjuwb;

library ieee;
use ieee.std_logic_1164.all;

architecture yix of jjuwb is
  signal dssltmkmis : std_logic_vector(2 to 3);
  signal qozhhxi : integer_vector(0 to 4);
  signal w : std_logic_vector(2 to 3);
  signal qwjvahd : integer_vector(0 to 4);
  signal t : real;
begin
  wmf : entity work.l
    port map (j => t, scbcyhsq => qwjvahd, foxvvnba => w);
  briaipcp : entity work.l
    port map (j => hjwn, scbcyhsq => qozhhxi, foxvvnba => dssltmkmis);
  
  -- Single-driven assignments
  f <= FAILURE;
  
  -- Multi-driven assignments
  w <= ('X', 'U');
  w <= w;
  w <= w;
end yix;



-- Seed after: 2842100729054745250,6550258720498920545
