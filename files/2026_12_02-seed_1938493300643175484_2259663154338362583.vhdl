-- Seed: 1938493300643175484,2259663154338362583

library ieee;
use ieee.std_logic_1164.all;

entity ehdoxpw is
  port (vjuqai : inout string(5 downto 5); j : out std_logic; lnvdmpn : out integer; ib : buffer integer);
end ehdoxpw;

architecture bqam of ehdoxpw is
  
begin
  -- Single-driven assignments
  ib <= 2#10#;
  vjuqai <= vjuqai;
  lnvdmpn <= 2#1_1#;
  
  -- Multi-driven assignments
  j <= 'Z';
  j <= j;
  j <= 'Z';
end bqam;

library ieee;
use ieee.std_logic_1164.all;

entity t is
  port (unlrrnbcd : buffer std_logic; byqcnqjl : out character);
end t;

library ieee;
use ieee.std_logic_1164.all;

architecture xlkw of t is
  signal tbehxoc : integer;
  signal soyvuq : integer;
  signal wyltr : std_logic;
  signal zq : string(5 downto 5);
  signal gbezxh : integer;
  signal vrhct : integer;
  signal fdt : string(5 downto 5);
  signal rdypk : integer;
  signal s : integer;
  signal plndmnqi : std_logic;
  signal fahqdqeds : string(5 downto 5);
begin
  l : entity work.ehdoxpw
    port map (vjuqai => fahqdqeds, j => plndmnqi, lnvdmpn => s, ib => rdypk);
  ekfgpsts : entity work.ehdoxpw
    port map (vjuqai => fdt, j => unlrrnbcd, lnvdmpn => vrhct, ib => gbezxh);
  npix : entity work.ehdoxpw
    port map (vjuqai => zq, j => wyltr, lnvdmpn => soyvuq, ib => tbehxoc);
  
  -- Multi-driven assignments
  unlrrnbcd <= unlrrnbcd;
  plndmnqi <= plndmnqi;
end xlkw;



-- Seed after: 16426076259082824528,2259663154338362583
