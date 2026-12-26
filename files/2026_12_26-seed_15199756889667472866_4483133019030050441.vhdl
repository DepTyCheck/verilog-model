-- Seed: 15199756889667472866,4483133019030050441

entity yfpab is
  port (apu : linkage real; xajbwyqhc : linkage time; gkxfzp : inout integer);
end yfpab;

architecture exw of yfpab is
  
begin
  -- Single-driven assignments
  gkxfzp <= 16#6#;
end exw;

entity xigpcqyhex is
  port (xdfspg : linkage time; fhw : buffer severity_level);
end xigpcqyhex;

architecture t of xigpcqyhex is
  signal sl : integer;
  signal r : time;
  signal piqmhe : real;
  signal eujf : integer;
  signal ytu : real;
  signal hmjoy : integer;
  signal iejd : time;
  signal kvaohli : real;
begin
  rcxdic : entity work.yfpab
    port map (apu => kvaohli, xajbwyqhc => iejd, gkxfzp => hmjoy);
  wcjsxcjmqa : entity work.yfpab
    port map (apu => ytu, xajbwyqhc => xdfspg, gkxfzp => eujf);
  yjqjy : entity work.yfpab
    port map (apu => piqmhe, xajbwyqhc => r, gkxfzp => sl);
  
  -- Single-driven assignments
  fhw <= fhw;
end t;

entity oauaa is
  port (b : out time);
end oauaa;

architecture mlegxiq of oauaa is
  signal ngojexgxj : integer;
  signal k : real;
begin
  yrewvlvsvg : entity work.yfpab
    port map (apu => k, xajbwyqhc => b, gkxfzp => ngojexgxj);
end mlegxiq;

library ieee;
use ieee.std_logic_1164.all;

entity sdfih is
  port (mw : out time; zcdmjjysq : out std_logic_vector(2 to 2); gjimyzuq : out character);
end sdfih;

architecture yfrnyvtdz of sdfih is
  
begin
  r : entity work.oauaa
    port map (b => mw);
  
  -- Single-driven assignments
  gjimyzuq <= gjimyzuq;
  
  -- Multi-driven assignments
  zcdmjjysq <= (others => 'U');
  zcdmjjysq <= (others => '0');
end yfrnyvtdz;



-- Seed after: 832800892262786221,4483133019030050441
