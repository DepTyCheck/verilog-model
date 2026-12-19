-- Seed: 4282678913916262345,1238525327552258959

library ieee;
use ieee.std_logic_1164.all;

entity qp is
  port (ryu : buffer std_logic_vector(2 to 1));
end qp;

architecture e of qp is
  
begin
  -- Multi-driven assignments
  ryu <= ryu;
  ryu <= "";
  ryu <= (others => '0');
end e;



-- Seed after: 158983531576637202,1238525327552258959
