-- Seed: 4446552511979751156,5146137579538277371

library ieee;
use ieee.std_logic_1164.all;

entity nli is
  port (sdu : buffer std_logic_vector(2 downto 2); lxlfa : out std_logic_vector(4 to 4); o : in std_logic_vector(4 to 1));
end nli;

architecture icqfbcjz of nli is
  
begin
  -- Multi-driven assignments
  sdu <= lxlfa;
  lxlfa <= lxlfa;
  lxlfa <= lxlfa;
end icqfbcjz;

library ieee;
use ieee.std_logic_1164.all;

entity jkghnxyyap is
  port (gv : in std_logic_vector(0 downto 2); mdubfjhv : inout bit; hvrmxu : buffer real_vector(2 to 1); ynpsidwv : out time);
end jkghnxyyap;

library ieee;
use ieee.std_logic_1164.all;

architecture varc of jkghnxyyap is
  signal eckearog : std_logic_vector(2 downto 2);
  signal fmbvc : std_logic_vector(4 to 4);
  signal kqzxdb : std_logic_vector(2 downto 2);
  signal cetyzqnxaw : std_logic_vector(4 to 4);
  signal dinbhyjem : std_logic_vector(2 downto 2);
  signal ofm : std_logic_vector(4 to 4);
begin
  rvxyy : entity work.nli
    port map (sdu => ofm, lxlfa => ofm, o => gv);
  zvcurs : entity work.nli
    port map (sdu => dinbhyjem, lxlfa => cetyzqnxaw, o => gv);
  pwopt : entity work.nli
    port map (sdu => kqzxdb, lxlfa => fmbvc, o => gv);
  dfii : entity work.nli
    port map (sdu => eckearog, lxlfa => fmbvc, o => gv);
  
  -- Single-driven assignments
  hvrmxu <= hvrmxu;
  mdubfjhv <= mdubfjhv;
  ynpsidwv <= ynpsidwv;
  
  -- Multi-driven assignments
  fmbvc <= "X";
  eckearog <= dinbhyjem;
  ofm <= ofm;
end varc;

library ieee;
use ieee.std_logic_1164.all;

entity pyge is
  port (opguw : buffer time; xexb : out severity_level; orddzds : in std_logic_vector(2 downto 3));
end pyge;

library ieee;
use ieee.std_logic_1164.all;

architecture ecwxs of pyge is
  signal nvlhffew : std_logic_vector(2 downto 2);
  signal uex : std_logic_vector(2 downto 2);
  signal st : std_logic_vector(4 to 1);
  signal umx : std_logic_vector(4 to 4);
  signal jqs : std_logic_vector(4 to 4);
  signal gcor : time;
  signal xnnkjerlkn : real_vector(2 to 1);
  signal giwtvtjre : bit;
  signal szgi : std_logic_vector(0 downto 2);
begin
  k : entity work.jkghnxyyap
    port map (gv => szgi, mdubfjhv => giwtvtjre, hvrmxu => xnnkjerlkn, ynpsidwv => gcor);
  qc : entity work.nli
    port map (sdu => jqs, lxlfa => umx, o => st);
  krkbbdsjgu : entity work.nli
    port map (sdu => uex, lxlfa => jqs, o => orddzds);
  tjz : entity work.nli
    port map (sdu => nvlhffew, lxlfa => jqs, o => st);
  
  -- Single-driven assignments
  opguw <= 4 fs;
  xexb <= ERROR;
  
  -- Multi-driven assignments
  jqs <= "0";
  umx <= uex;
  st <= st;
end ecwxs;



-- Seed after: 8757984865743211205,5146137579538277371
