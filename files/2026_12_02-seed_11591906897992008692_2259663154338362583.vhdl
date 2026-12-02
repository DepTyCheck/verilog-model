-- Seed: 11591906897992008692,2259663154338362583

library ieee;
use ieee.std_logic_1164.all;

entity idppf is
  port (qvz : out std_logic_vector(2 to 0); pweha : buffer severity_level);
end idppf;

architecture rv of idppf is
  
begin
  -- Single-driven assignments
  pweha <= pweha;
  
  -- Multi-driven assignments
  qvz <= qvz;
  qvz <= (others => '0');
  qvz <= qvz;
  qvz <= qvz;
end rv;

entity s is
  port (vpsafst : inout severity_level);
end s;

library ieee;
use ieee.std_logic_1164.all;

architecture ocz of s is
  signal qh : std_logic_vector(2 to 0);
begin
  qem : entity work.idppf
    port map (qvz => qh, pweha => vpsafst);
  
  -- Multi-driven assignments
  qh <= qh;
  qh <= qh;
  qh <= "";
end ocz;



-- Seed after: 17333908819596987133,2259663154338362583
