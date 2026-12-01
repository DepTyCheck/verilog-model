-- Seed: 7646753496736074983,11309814752796497745

library ieee;
use ieee.std_logic_1164.all;

entity vddkcync is
  port (zfj : inout integer; w : buffer std_logic_vector(4 downto 4));
end vddkcync;

architecture vlg of vddkcync is
  
begin
  -- Single-driven assignments
  zfj <= 0_4_2_3_3;
  
  -- Multi-driven assignments
  w <= (others => 'X');
  w <= (others => 'H');
  w <= "-";
  w <= (others => '0');
end vlg;

entity o is
  port (xwww : in real; kuyjdwbwck : out real; t : buffer bit);
end o;

architecture azr of o is
  
begin
  -- Single-driven assignments
  kuyjdwbwck <= xwww;
  t <= '0';
end azr;



-- Seed after: 10441064237449594569,11309814752796497745
