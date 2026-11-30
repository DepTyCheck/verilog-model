-- Seed: 17074585759324005854,14900487057628503029

library ieee;
use ieee.std_logic_1164.all;

entity zaawrf is
  port (ylinh : in severity_level; kllfibcnbn : buffer std_logic_vector(2 to 2); wvu : inout std_logic_vector(0 downto 3));
end zaawrf;

architecture l of zaawrf is
  
begin
  -- Multi-driven assignments
  kllfibcnbn <= kllfibcnbn;
  wvu <= "";
  wvu <= (others => '0');
  wvu <= wvu;
end l;



-- Seed after: 8858360978612383764,14900487057628503029
