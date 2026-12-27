-- Seed: 10982598982218946826,18332943743717102771

library ieee;
use ieee.std_logic_1164.all;

entity kznba is
  port (qjeikkpi : out std_logic_vector(1 downto 2));
end kznba;

architecture eahhbkz of kznba is
  
begin
  
end eahhbkz;

library ieee;
use ieee.std_logic_1164.all;

entity ayvi is
  port (avaukz : inout bit_vector(4 to 2); n : linkage std_logic; yrb : out time);
end ayvi;

library ieee;
use ieee.std_logic_1164.all;

architecture yzig of ayvi is
  signal jrrsaox : std_logic_vector(1 downto 2);
  signal ygmy : std_logic_vector(1 downto 2);
begin
  dulpnj : entity work.kznba
    port map (qjeikkpi => ygmy);
  ksqkxbayzx : entity work.kznba
    port map (qjeikkpi => jrrsaox);
  pweayu : entity work.kznba
    port map (qjeikkpi => jrrsaox);
  rppt : entity work.kznba
    port map (qjeikkpi => ygmy);
  
  -- Single-driven assignments
  yrb <= 2#0110.0_0_0_0_0# fs;
  avaukz <= (others => '0');
end yzig;



-- Seed after: 11307120995935331465,18332943743717102771
