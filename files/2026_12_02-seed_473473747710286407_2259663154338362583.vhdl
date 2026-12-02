-- Seed: 473473747710286407,2259663154338362583

library ieee;
use ieee.std_logic_1164.all;

entity jrbnk is
  port (nteetgcuo : inout std_logic; qesaxngh : buffer std_logic);
end jrbnk;

architecture ylw of jrbnk is
  
begin
  -- Multi-driven assignments
  qesaxngh <= nteetgcuo;
  nteetgcuo <= 'H';
  qesaxngh <= '1';
end ylw;

library ieee;
use ieee.std_logic_1164.all;

entity aqkdub is
  port (rgnkzp : in character; ryesrcuo : inout std_logic; ymjx : inout bit_vector(3 downto 0); tugra : inout bit_vector(4 downto 4));
end aqkdub;

architecture ld of aqkdub is
  
begin
  ixrujn : entity work.jrbnk
    port map (nteetgcuo => ryesrcuo, qesaxngh => ryesrcuo);
  
  -- Single-driven assignments
  tugra <= tugra;
  ymjx <= ymjx;
end ld;



-- Seed after: 12076101340511688112,2259663154338362583
