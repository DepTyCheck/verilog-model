-- Seed: 13942358050673850079,11247572906553390835

library ieee;
use ieee.std_logic_1164.all;

entity qipxdfn is
  port (jm : buffer std_logic_vector(4 to 2));
end qipxdfn;

architecture inqmkogaw of qipxdfn is
  
begin
  -- Multi-driven assignments
  jm <= jm;
  jm <= (others => '0');
  jm <= jm;
  jm <= jm;
end inqmkogaw;

entity paa is
  port (qxduskhnod : out time; qk : inout integer);
end paa;

library ieee;
use ieee.std_logic_1164.all;

architecture v of paa is
  signal cjk : std_logic_vector(4 to 2);
  signal yluoxxvoiu : std_logic_vector(4 to 2);
begin
  cuwdvklii : entity work.qipxdfn
    port map (jm => yluoxxvoiu);
  qyh : entity work.qipxdfn
    port map (jm => yluoxxvoiu);
  albvaoyq : entity work.qipxdfn
    port map (jm => cjk);
  
  -- Single-driven assignments
  qk <= qk;
  qxduskhnod <= 1 us;
  
  -- Multi-driven assignments
  yluoxxvoiu <= yluoxxvoiu;
end v;



-- Seed after: 18305840782866731878,11247572906553390835
