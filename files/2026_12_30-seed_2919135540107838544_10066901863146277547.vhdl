-- Seed: 2919135540107838544,10066901863146277547

library ieee;
use ieee.std_logic_1164.all;

entity vkyuyzo is
  port (effvoypu : inout std_logic_vector(1 to 4); hz : out bit_vector(1 downto 2));
end vkyuyzo;

architecture yrchpzedmd of vkyuyzo is
  
begin
  
end yrchpzedmd;

entity h is
  port (ggyzvsarqi : out integer; onarb : out bit_vector(1 to 1));
end h;

library ieee;
use ieee.std_logic_1164.all;

architecture zjqonmtcm of h is
  signal wowsay : bit_vector(1 downto 2);
  signal jp : std_logic_vector(1 to 4);
begin
  nzomcu : entity work.vkyuyzo
    port map (effvoypu => jp, hz => wowsay);
  
  -- Single-driven assignments
  onarb <= onarb;
  
  -- Multi-driven assignments
  jp <= jp;
  jp <= ('-', '-', 'H', '1');
end zjqonmtcm;



-- Seed after: 14176714167511732707,10066901863146277547
