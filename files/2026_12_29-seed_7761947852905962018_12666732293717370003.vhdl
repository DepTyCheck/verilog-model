-- Seed: 7761947852905962018,12666732293717370003

library ieee;
use ieee.std_logic_1164.all;

entity bfme is
  port (efyj : linkage std_logic_vector(3 to 0); qgbxggbd : out integer);
end bfme;

architecture iuvduq of bfme is
  
begin
  -- Single-driven assignments
  qgbxggbd <= qgbxggbd;
end iuvduq;

entity yqgunqlr is
  port (lrcy : buffer integer);
end yqgunqlr;

library ieee;
use ieee.std_logic_1164.all;

architecture itqpb of yqgunqlr is
  signal pe : integer;
  signal wmnnblshhm : integer;
  signal doepelyxlz : std_logic_vector(3 to 0);
  signal ldsz : integer;
  signal bqhdqu : std_logic_vector(3 to 0);
  signal ilduxeszy : std_logic_vector(3 to 0);
begin
  gyj : entity work.bfme
    port map (efyj => ilduxeszy, qgbxggbd => lrcy);
  ipmxy : entity work.bfme
    port map (efyj => bqhdqu, qgbxggbd => ldsz);
  cktl : entity work.bfme
    port map (efyj => doepelyxlz, qgbxggbd => wmnnblshhm);
  vn : entity work.bfme
    port map (efyj => bqhdqu, qgbxggbd => pe);
  
  -- Multi-driven assignments
  ilduxeszy <= (others => '0');
  ilduxeszy <= bqhdqu;
  bqhdqu <= "";
end itqpb;



-- Seed after: 2611043113893955635,12666732293717370003
