-- Seed: 12044628287696813876,5375405236294463907

library ieee;
use ieee.std_logic_1164.all;

entity nhtssc is
  port (femn : in integer; uiovjqkh : in real; xosccdhls : buffer std_logic_vector(3 to 4); aeijtaqsyd : buffer integer);
end nhtssc;

architecture sht of nhtssc is
  
begin
  -- Single-driven assignments
  aeijtaqsyd <= 2#00#;
  
  -- Multi-driven assignments
  xosccdhls <= "ZW";
end sht;

entity buk is
  port (azshna : buffer boolean);
end buk;

architecture un of buk is
  
begin
  -- Single-driven assignments
  azshna <= TRUE;
end un;

entity vzbzkx is
  port (safdkijxf : inout real);
end vzbzkx;

library ieee;
use ieee.std_logic_1164.all;

architecture xuzlf of vzbzkx is
  signal cjlpyel : std_logic_vector(3 to 4);
  signal cvvv : real;
  signal clhmy : integer;
  signal hik : integer;
  signal dzrbfx : std_logic_vector(3 to 4);
  signal vcaatestl : integer;
begin
  nj : entity work.nhtssc
    port map (femn => vcaatestl, uiovjqkh => safdkijxf, xosccdhls => dzrbfx, aeijtaqsyd => hik);
  c : entity work.nhtssc
    port map (femn => clhmy, uiovjqkh => cvvv, xosccdhls => cjlpyel, aeijtaqsyd => vcaatestl);
  
  -- Single-driven assignments
  safdkijxf <= cvvv;
  clhmy <= vcaatestl;
  
  -- Multi-driven assignments
  dzrbfx <= dzrbfx;
  dzrbfx <= ('L', 'W');
end xuzlf;



-- Seed after: 17627808105074669094,5375405236294463907
