-- Seed: 18021253827658949458,10066901863146277547

library ieee;
use ieee.std_logic_1164.all;

entity sadeywl is
  port (mieps : in bit_vector(4 downto 1); bvta : buffer std_logic_vector(2 downto 4); ut : out time);
end sadeywl;

architecture o of sadeywl is
  
begin
  -- Single-driven assignments
  ut <= ut;
  
  -- Multi-driven assignments
  bvta <= "";
end o;



-- Seed after: 876098622910501100,10066901863146277547
