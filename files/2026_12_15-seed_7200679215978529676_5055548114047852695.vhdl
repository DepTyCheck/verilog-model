-- Seed: 7200679215978529676,5055548114047852695

library ieee;
use ieee.std_logic_1164.all;

entity qv is
  port (oqly : in std_logic_vector(3 to 1); u : buffer std_logic_vector(3 to 1));
end qv;

architecture gmmova of qv is
  
begin
  -- Multi-driven assignments
  u <= oqly;
  u <= u;
  u <= u;
  u <= oqly;
end gmmova;



-- Seed after: 386144747145327613,5055548114047852695
