-- Seed: 17416673893576073350,11247572906553390835

library ieee;
use ieee.std_logic_1164.all;

entity hnzefzpppz is
  port (ywzrwckhsg : in std_logic; zlj : out real; elrk : buffer std_logic);
end hnzefzpppz;

architecture isoxty of hnzefzpppz is
  
begin
  -- Single-driven assignments
  zlj <= 1.1;
end isoxty;

library ieee;
use ieee.std_logic_1164.all;

entity thuve is
  port (ow : in std_logic; d : out std_logic);
end thuve;

architecture sv of thuve is
  signal tszomlgwb : real;
begin
  cfg : entity work.hnzefzpppz
    port map (ywzrwckhsg => ow, zlj => tszomlgwb, elrk => d);
  
  -- Multi-driven assignments
  d <= d;
end sv;



-- Seed after: 10576810458165105567,11247572906553390835
