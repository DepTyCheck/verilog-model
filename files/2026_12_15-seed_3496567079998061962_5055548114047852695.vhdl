-- Seed: 3496567079998061962,5055548114047852695

entity mwzishib is
  port (cljkp : in time_vector(1 downto 4); gslnu : in time; ojdxd : out bit);
end mwzishib;

architecture dem of mwzishib is
  
begin
  -- Single-driven assignments
  ojdxd <= '0';
end dem;

library ieee;
use ieee.std_logic_1164.all;

entity vhdo is
  port (xjgvrewkv : linkage time; tx : in std_logic_vector(1 to 1));
end vhdo;

architecture japusarxcq of vhdo is
  signal bzwulvzat : bit;
  signal qjird : time;
  signal awwc : time_vector(1 downto 4);
  signal tlcwhvz : bit;
  signal wnt : time;
  signal l : time_vector(1 downto 4);
  signal iaa : bit;
  signal idfyxkibl : time_vector(1 downto 4);
  signal jgaqa : bit;
  signal zeeapnsh : time;
  signal swlpckafh : time_vector(1 downto 4);
begin
  uic : entity work.mwzishib
    port map (cljkp => swlpckafh, gslnu => zeeapnsh, ojdxd => jgaqa);
  s : entity work.mwzishib
    port map (cljkp => idfyxkibl, gslnu => zeeapnsh, ojdxd => iaa);
  lswlnhmgbu : entity work.mwzishib
    port map (cljkp => l, gslnu => wnt, ojdxd => tlcwhvz);
  swrebwkip : entity work.mwzishib
    port map (cljkp => awwc, gslnu => qjird, ojdxd => bzwulvzat);
  
  -- Single-driven assignments
  qjird <= zeeapnsh;
  awwc <= (others => 0 ns);
  idfyxkibl <= swlpckafh;
  l <= swlpckafh;
end japusarxcq;

entity j is
  port (gize : in character; lwhf : in character; irkyzd : out integer);
end j;

architecture jmudwa of j is
  
begin
  
end jmudwa;



-- Seed after: 2688575176275580649,5055548114047852695
