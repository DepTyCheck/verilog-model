-- Seed: 7017650357808726243,1238525327552258959

library ieee;
use ieee.std_logic_1164.all;

entity axbsv is
  port (xxxrff : in std_logic_vector(4 to 3));
end axbsv;

architecture unxcwcbwvi of axbsv is
  
begin
  
end unxcwcbwvi;

library ieee;
use ieee.std_logic_1164.all;

entity b is
  port (jevh : linkage std_logic; lbqre : inout time);
end b;

library ieee;
use ieee.std_logic_1164.all;

architecture ksmiitkn of b is
  signal y : std_logic_vector(4 to 3);
begin
  cs : entity work.axbsv
    port map (xxxrff => y);
  fxua : entity work.axbsv
    port map (xxxrff => y);
  
  -- Single-driven assignments
  lbqre <= 0_1.3 us;
  
  -- Multi-driven assignments
  y <= y;
end ksmiitkn;



-- Seed after: 11038907325885537471,1238525327552258959
