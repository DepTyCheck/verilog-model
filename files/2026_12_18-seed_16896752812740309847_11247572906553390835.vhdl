-- Seed: 16896752812740309847,11247572906553390835

library ieee;
use ieee.std_logic_1164.all;

entity b is
  port (vdfvdeq : in std_logic_vector(0 downto 3));
end b;

architecture raauswvjzz of b is
  
begin
  
end raauswvjzz;

entity cjdn is
  port (smmurvm : buffer character; wbcd : out severity_level);
end cjdn;

library ieee;
use ieee.std_logic_1164.all;

architecture vpjyq of cjdn is
  signal q : std_logic_vector(0 downto 3);
  signal wbhwqo : std_logic_vector(0 downto 3);
  signal rks : std_logic_vector(0 downto 3);
begin
  ctgzpvef : entity work.b
    port map (vdfvdeq => rks);
  isugbobc : entity work.b
    port map (vdfvdeq => wbhwqo);
  ubprlqlfl : entity work.b
    port map (vdfvdeq => rks);
  qskuto : entity work.b
    port map (vdfvdeq => q);
  
  -- Single-driven assignments
  smmurvm <= smmurvm;
  wbcd <= NOTE;
  
  -- Multi-driven assignments
  rks <= (others => '0');
end vpjyq;



-- Seed after: 5278925034341586789,11247572906553390835
