-- Seed: 17027426061391548007,7238686350823622105

library ieee;
use ieee.std_logic_1164.all;

entity pha is
  port (acbspfrhd : inout time_vector(0 to 2); co : linkage std_logic);
end pha;

architecture bkf of pha is
  
begin
  -- Single-driven assignments
  acbspfrhd <= acbspfrhd;
end bkf;



-- Seed after: 11972780825809287943,7238686350823622105
