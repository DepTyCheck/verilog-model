-- Seed: 17153835527366523714,6550258720498920545

library ieee;
use ieee.std_logic_1164.all;

entity bhgpp is
  port (esnoqdec : in std_logic_vector(1 to 3); y : out boolean_vector(2 to 0); mdlyrnqh : linkage real; yfdhcfrlg : inout character);
end bhgpp;

architecture oqjuiwz of bhgpp is
  
begin
  
end oqjuiwz;

library ieee;
use ieee.std_logic_1164.all;

entity mpankvozu is
  port (ghu : inout time; pbx : inout std_logic_vector(2 downto 2));
end mpankvozu;

library ieee;
use ieee.std_logic_1164.all;

architecture ogugifgdyr of mpankvozu is
  signal tushfqus : character;
  signal nyzbobs : real;
  signal bk : boolean_vector(2 to 0);
  signal hfigfxoaak : std_logic_vector(1 to 3);
  signal ltkgysxuxo : character;
  signal zdzfzf : real;
  signal dg : boolean_vector(2 to 0);
  signal f : character;
  signal ul : real;
  signal zv : boolean_vector(2 to 0);
  signal zfxopkb : character;
  signal vwsvbes : real;
  signal k : boolean_vector(2 to 0);
  signal mmdzrx : std_logic_vector(1 to 3);
begin
  lkhe : entity work.bhgpp
    port map (esnoqdec => mmdzrx, y => k, mdlyrnqh => vwsvbes, yfdhcfrlg => zfxopkb);
  qgwuis : entity work.bhgpp
    port map (esnoqdec => mmdzrx, y => zv, mdlyrnqh => ul, yfdhcfrlg => f);
  zedxwrbmqd : entity work.bhgpp
    port map (esnoqdec => mmdzrx, y => dg, mdlyrnqh => zdzfzf, yfdhcfrlg => ltkgysxuxo);
  qhbmv : entity work.bhgpp
    port map (esnoqdec => hfigfxoaak, y => bk, mdlyrnqh => nyzbobs, yfdhcfrlg => tushfqus);
  
  -- Single-driven assignments
  ghu <= 1 sec;
  
  -- Multi-driven assignments
  pbx <= pbx;
  mmdzrx <= "X0X";
  pbx <= pbx;
  mmdzrx <= mmdzrx;
end ogugifgdyr;



-- Seed after: 2378601884163860644,6550258720498920545
