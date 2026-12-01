-- Seed: 12352968777225826455,11309814752796497745

entity aqljz is
  port (lkumg : inout real_vector(0 downto 3));
end aqljz;

architecture prghdtqy of aqljz is
  
begin
  -- Single-driven assignments
  lkumg <= (others => 0.0);
end prghdtqy;

library ieee;
use ieee.std_logic_1164.all;

entity zgiroyx is
  port (yatztbbjc : linkage real; pik : buffer std_logic_vector(3 downto 2); xvmfhbm : in std_logic);
end zgiroyx;

architecture mwtohne of zgiroyx is
  signal vypklsyvf : real_vector(0 downto 3);
  signal da : real_vector(0 downto 3);
  signal ztgjx : real_vector(0 downto 3);
begin
  axqksu : entity work.aqljz
    port map (lkumg => ztgjx);
  cvwkc : entity work.aqljz
    port map (lkumg => da);
  gwtjqwswsu : entity work.aqljz
    port map (lkumg => vypklsyvf);
  
  -- Multi-driven assignments
  pik <= pik;
  pik <= pik;
  pik <= pik;
end mwtohne;



-- Seed after: 42668228588189403,11309814752796497745
