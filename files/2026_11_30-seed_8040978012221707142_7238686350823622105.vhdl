-- Seed: 8040978012221707142,7238686350823622105

library ieee;
use ieee.std_logic_1164.all;

entity tanzcv is
  port (lukiqjusf : inout std_logic; wprw : out time; v : inout time);
end tanzcv;

architecture kth of tanzcv is
  
begin
  -- Single-driven assignments
  v <= 23220 us;
  wprw <= 0112 us;
  
  -- Multi-driven assignments
  lukiqjusf <= '-';
  lukiqjusf <= lukiqjusf;
  lukiqjusf <= '-';
  lukiqjusf <= 'Z';
end kth;



-- Seed after: 6279107271113070842,7238686350823622105
