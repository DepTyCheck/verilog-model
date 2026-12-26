-- Seed: 11886305223733060304,4483133019030050441

entity w is
  port (aph : inout real_vector(4 to 4));
end w;

architecture xmino of w is
  
begin
  -- Single-driven assignments
  aph <= (others => 8#5617.1#);
end xmino;

library ieee;
use ieee.std_logic_1164.all;

entity uefmt is
  port (rmrolq : out character; dsweuq : in std_logic; evh : out std_logic_vector(4 to 2); pmewgs : buffer std_logic_vector(1 downto 3));
end uefmt;

architecture njbhr of uefmt is
  signal mn : real_vector(4 to 4);
  signal pqwtndtq : real_vector(4 to 4);
begin
  vomyeqhr : entity work.w
    port map (aph => pqwtndtq);
  ru : entity work.w
    port map (aph => mn);
  
  -- Single-driven assignments
  rmrolq <= 'j';
  
  -- Multi-driven assignments
  pmewgs <= (others => '0');
end njbhr;

entity igr is
  port (mhz : inout character; unvieihg : inout severity_level; nhrsrbk : inout time);
end igr;

architecture gwvvhb of igr is
  signal aqyfpbdhie : real_vector(4 to 4);
begin
  x : entity work.w
    port map (aph => aqyfpbdhie);
  
  -- Single-driven assignments
  nhrsrbk <= 4 sec;
  mhz <= 's';
  unvieihg <= ERROR;
end gwvvhb;



-- Seed after: 5376649899724663012,4483133019030050441
