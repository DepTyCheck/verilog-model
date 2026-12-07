-- Seed: 15728596639507457027,7483803100266808925

entity vtd is
  port (wrbeivnz : buffer integer);
end vtd;

architecture y of vtd is
  
begin
  -- Single-driven assignments
  wrbeivnz <= 8#73#;
end y;

library ieee;
use ieee.std_logic_1164.all;

entity rmozognc is
  port (shdczzm : buffer std_logic; xonlhuuxyn : in std_logic; oiyvsn : buffer std_logic; yp : in integer);
end rmozognc;

architecture gxcnhcqdr of rmozognc is
  signal ot : integer;
  signal vtbm : integer;
begin
  ocdkzzlmr : entity work.vtd
    port map (wrbeivnz => vtbm);
  nutldyef : entity work.vtd
    port map (wrbeivnz => ot);
  
  -- Multi-driven assignments
  shdczzm <= xonlhuuxyn;
  oiyvsn <= 'X';
  oiyvsn <= xonlhuuxyn;
  oiyvsn <= oiyvsn;
end gxcnhcqdr;



-- Seed after: 16705432005181894276,7483803100266808925
