-- Seed: 4228623404998615951,4483133019030050441

library ieee;
use ieee.std_logic_1164.all;

entity rznmup is
  port (csk : in std_logic_vector(4 to 0); nabtrxnu : linkage std_logic_vector(4 to 2); ldzynnjfvx : linkage real_vector(1 to 4));
end rznmup;

architecture qwonhpr of rznmup is
  
begin
  
end qwonhpr;

library ieee;
use ieee.std_logic_1164.all;

entity vnpp is
  port (cdjb : buffer string(5 downto 2); mjdxfuy : inout time; q : linkage std_logic_vector(2 downto 0); jityrwqh : inout time);
end vnpp;

library ieee;
use ieee.std_logic_1164.all;

architecture mb of vnpp is
  signal sh : real_vector(1 to 4);
  signal wdimqsbx : std_logic_vector(4 to 2);
  signal vpfjmx : std_logic_vector(4 to 0);
begin
  kot : entity work.rznmup
    port map (csk => vpfjmx, nabtrxnu => wdimqsbx, ldzynnjfvx => sh);
  
  -- Single-driven assignments
  cdjb <= ('y', 'l', 'y', 'j');
  mjdxfuy <= jityrwqh;
  jityrwqh <= jityrwqh;
  
  -- Multi-driven assignments
  vpfjmx <= vpfjmx;
  vpfjmx <= wdimqsbx;
end mb;



-- Seed after: 6031137880653866058,4483133019030050441
