-- Seed: 2148395744491729198,7238686350823622105

library ieee;
use ieee.std_logic_1164.all;

entity s is
  port (wp : out std_logic_vector(4 to 0));
end s;

architecture ftqgmtxlp of s is
  
begin
  -- Multi-driven assignments
  wp <= wp;
  wp <= wp;
end ftqgmtxlp;

library ieee;
use ieee.std_logic_1164.all;

entity a is
  port (c : inout std_logic; ezrx : in real; rp : buffer real);
end a;

library ieee;
use ieee.std_logic_1164.all;

architecture ovjlv of a is
  signal wr : std_logic_vector(4 to 0);
begin
  zo : entity work.s
    port map (wp => wr);
  ax : entity work.s
    port map (wp => wr);
  
  -- Single-driven assignments
  rp <= 2#1_1_0_1.1111#;
  
  -- Multi-driven assignments
  wr <= (others => '0');
end ovjlv;



-- Seed after: 5109209758302421667,7238686350823622105
