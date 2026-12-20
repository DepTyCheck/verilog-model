-- Seed: 14288688773516124325,14388069477362555709

library ieee;
use ieee.std_logic_1164.all;

entity o is
  port (si : linkage std_logic_vector(4 to 1); aufsdrdic : inout real);
end o;

architecture j of o is
  
begin
  -- Single-driven assignments
  aufsdrdic <= 8#4.52134#;
end j;

entity rblaup is
  port (oqk : inout integer; lqjoz : out severity_level; wg : linkage integer; aovxw : linkage real_vector(1 downto 3));
end rblaup;

library ieee;
use ieee.std_logic_1164.all;

architecture ukm of rblaup is
  signal whzhzwezi : real;
  signal doq : real;
  signal fq : std_logic_vector(4 to 1);
begin
  rgoxvdnx : entity work.o
    port map (si => fq, aufsdrdic => doq);
  swnqldlbup : entity work.o
    port map (si => fq, aufsdrdic => whzhzwezi);
  
  -- Multi-driven assignments
  fq <= "";
end ukm;



-- Seed after: 7182723130575302937,14388069477362555709
