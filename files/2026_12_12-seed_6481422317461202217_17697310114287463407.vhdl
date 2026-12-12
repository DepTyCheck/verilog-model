-- Seed: 6481422317461202217,17697310114287463407

library ieee;
use ieee.std_logic_1164.all;

entity edmfdapsn is
  port (o : out std_logic_vector(0 downto 2); jzdoteym : inout integer; hh : inout time; q : inout severity_level);
end edmfdapsn;

architecture z of edmfdapsn is
  
begin
  -- Single-driven assignments
  q <= q;
  jzdoteym <= jzdoteym;
  hh <= 16#63CD6# ps;
  
  -- Multi-driven assignments
  o <= (others => '0');
  o <= (others => '0');
  o <= (others => '0');
  o <= o;
end z;



-- Seed after: 2052669260479580119,17697310114287463407
