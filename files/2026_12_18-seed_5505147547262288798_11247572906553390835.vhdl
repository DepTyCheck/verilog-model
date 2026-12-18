-- Seed: 5505147547262288798,11247572906553390835

library ieee;
use ieee.std_logic_1164.all;

entity ued is
  port (zyytqmca : buffer std_logic_vector(3 to 2));
end ued;

architecture tvx of ued is
  
begin
  
end tvx;

entity ipyo is
  port (zjzy : in time);
end ipyo;

library ieee;
use ieee.std_logic_1164.all;

architecture bgyqyjcjmr of ipyo is
  signal vo : std_logic_vector(3 to 2);
  signal xdedsq : std_logic_vector(3 to 2);
begin
  nxhvszpxp : entity work.ued
    port map (zyytqmca => xdedsq);
  zt : entity work.ued
    port map (zyytqmca => vo);
  
  -- Multi-driven assignments
  xdedsq <= (others => '0');
  xdedsq <= vo;
end bgyqyjcjmr;



-- Seed after: 9491209873660211434,11247572906553390835
