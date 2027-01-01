-- Seed: 7542817836907025017,3863183390627224675

library ieee;
use ieee.std_logic_1164.all;

entity bbjgupcxf is
  port (ofbvixkz : linkage std_logic_vector(2 to 2));
end bbjgupcxf;

architecture jnaqdfz of bbjgupcxf is
  
begin
  
end jnaqdfz;

library ieee;
use ieee.std_logic_1164.all;

entity zazfpeq is
  port (jtdg : out std_logic_vector(2 to 0));
end zazfpeq;

library ieee;
use ieee.std_logic_1164.all;

architecture dlh of zazfpeq is
  signal sdt : std_logic_vector(2 to 2);
  signal oscbpbvhpq : std_logic_vector(2 to 2);
  signal x : std_logic_vector(2 to 2);
begin
  ouspqdrpr : entity work.bbjgupcxf
    port map (ofbvixkz => x);
  xyhbhcqzyv : entity work.bbjgupcxf
    port map (ofbvixkz => oscbpbvhpq);
  tg : entity work.bbjgupcxf
    port map (ofbvixkz => sdt);
  uhmer : entity work.bbjgupcxf
    port map (ofbvixkz => x);
  
  -- Multi-driven assignments
  jtdg <= (others => '0');
  jtdg <= (others => '0');
end dlh;



-- Seed after: 1195080531883409427,3863183390627224675
