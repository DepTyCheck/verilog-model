-- Seed: 13659537331880136993,15332573895350793837

library ieee;
use ieee.std_logic_1164.all;

entity vlacmj is
  port (exuxlga : buffer std_logic_vector(3 downto 0));
end vlacmj;

architecture w of vlacmj is
  
begin
  -- Multi-driven assignments
  exuxlga <= "WW-W";
  exuxlga <= exuxlga;
  exuxlga <= ('Z', 'W', 'U', 'W');
  exuxlga <= ('Z', 'W', '-', '1');
end w;

entity ftblgwuvz is
  port (t : out time);
end ftblgwuvz;

library ieee;
use ieee.std_logic_1164.all;

architecture zn of ftblgwuvz is
  signal w : std_logic_vector(3 downto 0);
  signal syce : std_logic_vector(3 downto 0);
begin
  avaloty : entity work.vlacmj
    port map (exuxlga => syce);
  fmc : entity work.vlacmj
    port map (exuxlga => syce);
  n : entity work.vlacmj
    port map (exuxlga => w);
  
  -- Single-driven assignments
  t <= t;
end zn;



-- Seed after: 8187073454708947877,15332573895350793837
