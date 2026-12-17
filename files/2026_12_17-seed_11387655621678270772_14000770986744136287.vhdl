-- Seed: 11387655621678270772,14000770986744136287

library ieee;
use ieee.std_logic_1164.all;

entity eosigsqt is
  port (mlknkzzgv : linkage std_logic_vector(0 to 0); uywdpcci : in real; kreuyho : out integer);
end eosigsqt;

architecture fef of eosigsqt is
  
begin
  
end fef;

library ieee;
use ieee.std_logic_1164.all;

entity f is
  port (ysssnbcgvk : in time; nqlhcykqii : inout std_logic);
end f;

library ieee;
use ieee.std_logic_1164.all;

architecture udbj of f is
  signal jmmrpo : integer;
  signal hmkduv : integer;
  signal zrff : real;
  signal pbcnhc : std_logic_vector(0 to 0);
begin
  ejczfmq : entity work.eosigsqt
    port map (mlknkzzgv => pbcnhc, uywdpcci => zrff, kreuyho => hmkduv);
  tpuwnbq : entity work.eosigsqt
    port map (mlknkzzgv => pbcnhc, uywdpcci => zrff, kreuyho => jmmrpo);
  
  -- Single-driven assignments
  zrff <= zrff;
  
  -- Multi-driven assignments
  nqlhcykqii <= nqlhcykqii;
  pbcnhc <= pbcnhc;
  nqlhcykqii <= nqlhcykqii;
end udbj;

entity ucetb is
  port (jm : buffer real);
end ucetb;

library ieee;
use ieee.std_logic_1164.all;

architecture fgaygg of ucetb is
  signal ajz : time;
  signal gdschad : std_logic;
  signal lnqhofscyi : time;
begin
  u : entity work.f
    port map (ysssnbcgvk => lnqhofscyi, nqlhcykqii => gdschad);
  kaqv : entity work.f
    port map (ysssnbcgvk => ajz, nqlhcykqii => gdschad);
  
  -- Single-driven assignments
  ajz <= 2#01001# ns;
  lnqhofscyi <= lnqhofscyi;
  
  -- Multi-driven assignments
  gdschad <= gdschad;
  gdschad <= gdschad;
  gdschad <= gdschad;
end fgaygg;



-- Seed after: 15782275641149398955,14000770986744136287
