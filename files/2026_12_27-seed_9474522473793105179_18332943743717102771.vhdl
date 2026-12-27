-- Seed: 9474522473793105179,18332943743717102771

library ieee;
use ieee.std_logic_1164.all;

entity ya is
  port (fz : out std_logic_vector(1 downto 1); rmon : out std_logic_vector(3 to 4));
end ya;

architecture arvr of ya is
  
begin
  
end arvr;

library ieee;
use ieee.std_logic_1164.all;

entity ktbiqwl is
  port (r : buffer time; lnfxmdsz : out std_logic);
end ktbiqwl;

library ieee;
use ieee.std_logic_1164.all;

architecture ne of ktbiqwl is
  signal s : std_logic_vector(1 downto 1);
  signal soskry : std_logic_vector(3 to 4);
  signal oeu : std_logic_vector(1 downto 1);
begin
  q : entity work.ya
    port map (fz => oeu, rmon => soskry);
  lxvcddx : entity work.ya
    port map (fz => s, rmon => soskry);
  
  -- Single-driven assignments
  r <= r;
  
  -- Multi-driven assignments
  s <= oeu;
  s <= oeu;
  soskry <= soskry;
  lnfxmdsz <= lnfxmdsz;
end ne;



-- Seed after: 13107450491559283464,18332943743717102771
