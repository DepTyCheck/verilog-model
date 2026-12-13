-- Seed: 9651446793476518712,5146137579538277371

library ieee;
use ieee.std_logic_1164.all;

entity omslb is
  port (wd : linkage std_logic_vector(2 downto 3); jogwppa : buffer integer; e : inout string(1 downto 2));
end omslb;

architecture vkzp of omslb is
  
begin
  -- Single-driven assignments
  e <= e;
  jogwppa <= 00;
end vkzp;

entity kpplw is
  port (linvslbbh : linkage time; gmp : in bit_vector(3 to 2); vroma : in boolean);
end kpplw;

library ieee;
use ieee.std_logic_1164.all;

architecture uzrtqxbvh of kpplw is
  signal xordxfs : string(1 downto 2);
  signal xqtndjqh : integer;
  signal jddg : std_logic_vector(2 downto 3);
  signal xlhvg : string(1 downto 2);
  signal vgehlgpr : integer;
  signal phkrmlp : string(1 downto 2);
  signal hbussbqxh : integer;
  signal ywuz : std_logic_vector(2 downto 3);
begin
  k : entity work.omslb
    port map (wd => ywuz, jogwppa => hbussbqxh, e => phkrmlp);
  xtach : entity work.omslb
    port map (wd => ywuz, jogwppa => vgehlgpr, e => xlhvg);
  seeehj : entity work.omslb
    port map (wd => jddg, jogwppa => xqtndjqh, e => xordxfs);
  
  -- Multi-driven assignments
  ywuz <= (others => '0');
  ywuz <= "";
  jddg <= (others => '0');
  ywuz <= (others => '0');
end uzrtqxbvh;

entity iynwqhd is
  port (bcfyyrdl : out bit_vector(2 to 0); qxfs : out time);
end iynwqhd;

library ieee;
use ieee.std_logic_1164.all;

architecture tasoqhndq of iynwqhd is
  signal osdzetx : string(1 downto 2);
  signal alloosevp : integer;
  signal wzsvssqho : std_logic_vector(2 downto 3);
  signal qibwiygej : string(1 downto 2);
  signal p : integer;
  signal zwnapky : string(1 downto 2);
  signal vea : integer;
  signal eymibw : std_logic_vector(2 downto 3);
  signal a : boolean;
  signal dauallou : bit_vector(3 to 2);
  signal cevtntrhbv : time;
begin
  nbrwoz : entity work.kpplw
    port map (linvslbbh => cevtntrhbv, gmp => dauallou, vroma => a);
  osk : entity work.omslb
    port map (wd => eymibw, jogwppa => vea, e => zwnapky);
  ymvxizhvx : entity work.omslb
    port map (wd => eymibw, jogwppa => p, e => qibwiygej);
  hpqjfjsmt : entity work.omslb
    port map (wd => wzsvssqho, jogwppa => alloosevp, e => osdzetx);
end tasoqhndq;



-- Seed after: 1521106502422093748,5146137579538277371
