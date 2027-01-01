-- Seed: 2080723068167036763,3863183390627224675

entity ib is
  port (y : buffer time_vector(4 to 0); sqtzaordw : buffer time);
end ib;

architecture w of ib is
  
begin
  -- Single-driven assignments
  sqtzaordw <= 8#1_7.017# ns;
end w;

library ieee;
use ieee.std_logic_1164.all;

entity jepvoet is
  port (kija : in std_logic; iegbj : buffer real);
end jepvoet;

architecture aj of jepvoet is
  signal rfjivo : time;
  signal kxst : time_vector(4 to 0);
  signal eyduvlcyyk : time;
  signal memsf : time_vector(4 to 0);
  signal dxmlu : time;
  signal dr : time_vector(4 to 0);
  signal ihjayob : time;
  signal jtaqaashs : time_vector(4 to 0);
begin
  yv : entity work.ib
    port map (y => jtaqaashs, sqtzaordw => ihjayob);
  mh : entity work.ib
    port map (y => dr, sqtzaordw => dxmlu);
  ongcyewoin : entity work.ib
    port map (y => memsf, sqtzaordw => eyduvlcyyk);
  twu : entity work.ib
    port map (y => kxst, sqtzaordw => rfjivo);
  
  -- Single-driven assignments
  iegbj <= 2#0_1_1_0_1.1#;
end aj;

library ieee;
use ieee.std_logic_1164.all;

entity ie is
  port (fq : out std_logic_vector(2 to 3));
end ie;

library ieee;
use ieee.std_logic_1164.all;

architecture wtzaol of ie is
  signal osmrxfytge : real;
  signal nkwvtep : std_logic;
begin
  ink : entity work.jepvoet
    port map (kija => nkwvtep, iegbj => osmrxfytge);
  
  -- Multi-driven assignments
  fq <= fq;
  fq <= fq;
  fq <= ('H', 'H');
end wtzaol;



-- Seed after: 18313137415396970198,3863183390627224675
