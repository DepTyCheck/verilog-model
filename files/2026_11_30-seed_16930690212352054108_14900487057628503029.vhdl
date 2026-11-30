-- Seed: 16930690212352054108,14900487057628503029

entity nsou is
  port (eeawi : buffer severity_level);
end nsou;

architecture irvbqoyoxs of nsou is
  
begin
  -- Single-driven assignments
  eeawi <= WARNING;
end irvbqoyoxs;

library ieee;
use ieee.std_logic_1164.all;

entity nsljdqv is
  port (uy : inout std_logic; whu : inout std_logic);
end nsljdqv;

architecture kst of nsljdqv is
  signal wputtiap : severity_level;
begin
  witov : entity work.nsou
    port map (eeawi => wputtiap);
  
  -- Multi-driven assignments
  whu <= '1';
  whu <= 'H';
  whu <= 'U';
  uy <= whu;
end kst;

library ieee;
use ieee.std_logic_1164.all;

entity wyewzil is
  port (pfh : in std_logic; lfy : out boolean_vector(0 downto 4); jx : linkage std_logic);
end wyewzil;

library ieee;
use ieee.std_logic_1164.all;

architecture q of wyewzil is
  signal byqhwjf : std_logic;
begin
  gxpswfqwf : entity work.nsljdqv
    port map (uy => byqhwjf, whu => byqhwjf);
  xmdmegas : entity work.nsljdqv
    port map (uy => byqhwjf, whu => byqhwjf);
  
  -- Single-driven assignments
  lfy <= lfy;
  
  -- Multi-driven assignments
  byqhwjf <= 'W';
end q;



-- Seed after: 3753368467816847562,14900487057628503029
