-- Seed: 13381594763630748003,12666732293717370003

library ieee;
use ieee.std_logic_1164.all;

entity izov is
  port (hc : in std_logic; uhumc : inout std_logic; z : linkage std_logic_vector(2 downto 4); wnay : in std_logic);
end izov;

architecture jrjs of izov is
  
begin
  -- Multi-driven assignments
  uhumc <= wnay;
  uhumc <= hc;
  uhumc <= 'U';
  uhumc <= wnay;
end jrjs;



-- Seed after: 15063711732615938117,12666732293717370003
