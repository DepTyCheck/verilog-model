-- Seed: 7655733236591538586,14900487057628503029

entity yfrs is
  port (r : inout time_vector(4 to 3));
end yfrs;

architecture cenjreim of yfrs is
  
begin
  -- Single-driven assignments
  r <= (others => 0 ns);
end cenjreim;

library ieee;
use ieee.std_logic_1164.all;

entity n is
  port (vfhyj : inout std_logic_vector(4 downto 1); velzmy : buffer real; apbfj : in real);
end n;

architecture fry of n is
  signal oeo : time_vector(4 to 3);
begin
  bx : entity work.yfrs
    port map (r => oeo);
  
  -- Single-driven assignments
  velzmy <= velzmy;
end fry;



-- Seed after: 3106745007377088621,14900487057628503029
