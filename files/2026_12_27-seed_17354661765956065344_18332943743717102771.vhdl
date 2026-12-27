-- Seed: 17354661765956065344,18332943743717102771

library ieee;
use ieee.std_logic_1164.all;

entity lmjrki is
  port (khnvwlcgpv : inout std_logic_vector(1 to 4));
end lmjrki;

architecture btaczauwzp of lmjrki is
  
begin
  
end btaczauwzp;

library ieee;
use ieee.std_logic_1164.all;

entity igxer is
  port (vagzr : in std_logic_vector(3 downto 0); ycueyb : inout severity_level);
end igxer;

library ieee;
use ieee.std_logic_1164.all;

architecture yiuxrpjgkl of igxer is
  signal gnlhaa : std_logic_vector(1 to 4);
begin
  xiccxda : entity work.lmjrki
    port map (khnvwlcgpv => gnlhaa);
  
  -- Single-driven assignments
  ycueyb <= WARNING;
  
  -- Multi-driven assignments
  gnlhaa <= vagzr;
  gnlhaa <= vagzr;
  gnlhaa <= "010H";
end yiuxrpjgkl;

library ieee;
use ieee.std_logic_1164.all;

entity tfie is
  port (kodr : buffer real; yjoqrcw : in std_logic_vector(2 downto 4));
end tfie;

library ieee;
use ieee.std_logic_1164.all;

architecture kbbyhk of tfie is
  signal ki : severity_level;
  signal s : std_logic_vector(3 downto 0);
begin
  ysecptxuw : entity work.lmjrki
    port map (khnvwlcgpv => s);
  aquxwzk : entity work.igxer
    port map (vagzr => s, ycueyb => ki);
  
  -- Single-driven assignments
  kodr <= 4023.24204;
  
  -- Multi-driven assignments
  s <= ('X', 'U', 'H', '0');
  s <= "ZX1X";
  s <= s;
  s <= s;
end kbbyhk;

entity jylpvgdq is
  port (fabumrm : linkage real);
end jylpvgdq;

library ieee;
use ieee.std_logic_1164.all;

architecture jnqftovb of jylpvgdq is
  signal vql : severity_level;
  signal aynhpjxvl : std_logic_vector(1 to 4);
begin
  uoowqiqiv : entity work.lmjrki
    port map (khnvwlcgpv => aynhpjxvl);
  eryzdnvo : entity work.igxer
    port map (vagzr => aynhpjxvl, ycueyb => vql);
  lknhv : entity work.lmjrki
    port map (khnvwlcgpv => aynhpjxvl);
  
  -- Multi-driven assignments
  aynhpjxvl <= aynhpjxvl;
  aynhpjxvl <= aynhpjxvl;
  aynhpjxvl <= aynhpjxvl;
end jnqftovb;



-- Seed after: 525711614947128981,18332943743717102771
