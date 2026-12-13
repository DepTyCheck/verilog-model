-- Seed: 2875207415440468590,5146137579538277371

entity s is
  port (tkxupgg : in real; dzuqdtvco : out real; cbcvrt : linkage integer; cdbjile : out real);
end s;

architecture pqztfwg of s is
  
begin
  -- Single-driven assignments
  dzuqdtvco <= cdbjile;
  cdbjile <= 434.2011;
end pqztfwg;

library ieee;
use ieee.std_logic_1164.all;

entity qpxerryc is
  port (jzuvqfkc : buffer std_logic);
end qpxerryc;

architecture afc of qpxerryc is
  signal mhxg : integer;
  signal pz : real;
  signal a : real;
  signal bjtjdc : integer;
  signal ffyvtsjjs : real;
  signal uz : real;
  signal jojnjpo : integer;
  signal wqyzarccp : real;
  signal pycz : real;
  signal kylgvl : integer;
  signal vbdfwokwk : real;
  signal xjtwi : real;
begin
  qza : entity work.s
    port map (tkxupgg => xjtwi, dzuqdtvco => vbdfwokwk, cbcvrt => kylgvl, cdbjile => pycz);
  vel : entity work.s
    port map (tkxupgg => pycz, dzuqdtvco => wqyzarccp, cbcvrt => jojnjpo, cdbjile => uz);
  kepc : entity work.s
    port map (tkxupgg => ffyvtsjjs, dzuqdtvco => xjtwi, cbcvrt => bjtjdc, cdbjile => ffyvtsjjs);
  yzqbz : entity work.s
    port map (tkxupgg => a, dzuqdtvco => pz, cbcvrt => mhxg, cdbjile => a);
  
  -- Multi-driven assignments
  jzuvqfkc <= 'Z';
  jzuvqfkc <= jzuvqfkc;
  jzuvqfkc <= jzuvqfkc;
end afc;



-- Seed after: 17943032506358981654,5146137579538277371
