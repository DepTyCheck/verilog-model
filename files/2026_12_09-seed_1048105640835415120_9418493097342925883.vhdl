-- Seed: 1048105640835415120,9418493097342925883

library ieee;
use ieee.std_logic_1164.all;

entity vosihyrpp is
  port (oyhcrn : buffer integer_vector(2 to 3); zzuqtpwb : in std_logic);
end vosihyrpp;

architecture ehcyu of vosihyrpp is
  
begin
  -- Single-driven assignments
  oyhcrn <= (4, 00102);
end ehcyu;

entity fnenqlwk is
  port (z : in time_vector(0 to 0); ohsvbzfufs : buffer real; jggsasrvn : buffer time);
end fnenqlwk;

library ieee;
use ieee.std_logic_1164.all;

architecture ffcbalb of fnenqlwk is
  signal psprx : std_logic;
  signal gnml : integer_vector(2 to 3);
  signal c : std_logic;
  signal pd : integer_vector(2 to 3);
  signal eqkapbpp : std_logic;
  signal pzqv : integer_vector(2 to 3);
  signal ubxgra : std_logic;
  signal rusp : integer_vector(2 to 3);
begin
  cunktdj : entity work.vosihyrpp
    port map (oyhcrn => rusp, zzuqtpwb => ubxgra);
  jfzxknjl : entity work.vosihyrpp
    port map (oyhcrn => pzqv, zzuqtpwb => eqkapbpp);
  r : entity work.vosihyrpp
    port map (oyhcrn => pd, zzuqtpwb => c);
  zpilrnbbp : entity work.vosihyrpp
    port map (oyhcrn => gnml, zzuqtpwb => psprx);
  
  -- Single-driven assignments
  jggsasrvn <= jggsasrvn;
  ohsvbzfufs <= ohsvbzfufs;
  
  -- Multi-driven assignments
  psprx <= ubxgra;
  c <= eqkapbpp;
end ffcbalb;



-- Seed after: 7128123188293369284,9418493097342925883
