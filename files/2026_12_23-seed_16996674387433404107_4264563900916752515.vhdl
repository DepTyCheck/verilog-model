-- Seed: 16996674387433404107,4264563900916752515

library ieee;
use ieee.std_logic_1164.all;

entity uqoi is
  port (ukxzaqdqw : in std_logic; kv : linkage boolean_vector(3 to 1));
end uqoi;

architecture ggzy of uqoi is
  
begin
  
end ggzy;

library ieee;
use ieee.std_logic_1164.all;

entity dmj is
  port (pmyuqcig : in std_logic; o : buffer bit_vector(4 to 3); idxnhqpj : out real; tfdydhqvh : inout real);
end dmj;

library ieee;
use ieee.std_logic_1164.all;

architecture mxnmetu of dmj is
  signal gtw : boolean_vector(3 to 1);
  signal mt : boolean_vector(3 to 1);
  signal wnpbzpiemp : std_logic;
begin
  gx : entity work.uqoi
    port map (ukxzaqdqw => wnpbzpiemp, kv => mt);
  ntzlk : entity work.uqoi
    port map (ukxzaqdqw => pmyuqcig, kv => gtw);
  
  -- Single-driven assignments
  tfdydhqvh <= 0_1_0_4.3;
  o <= (others => '0');
  idxnhqpj <= tfdydhqvh;
  
  -- Multi-driven assignments
  wnpbzpiemp <= pmyuqcig;
  wnpbzpiemp <= 'W';
  wnpbzpiemp <= 'U';
  wnpbzpiemp <= '0';
end mxnmetu;

entity yph is
  port (hfl : out time; cfi : inout integer);
end yph;

library ieee;
use ieee.std_logic_1164.all;

architecture bvpttm of yph is
  signal q : real;
  signal gg : real;
  signal kz : bit_vector(4 to 3);
  signal oqix : std_logic;
  signal adp : boolean_vector(3 to 1);
  signal hmxl : std_logic;
begin
  ufrtztk : entity work.uqoi
    port map (ukxzaqdqw => hmxl, kv => adp);
  fqhbslzg : entity work.dmj
    port map (pmyuqcig => oqix, o => kz, idxnhqpj => gg, tfdydhqvh => q);
  
  -- Single-driven assignments
  cfi <= cfi;
  hfl <= hfl;
  
  -- Multi-driven assignments
  hmxl <= 'U';
  hmxl <= 'Z';
  hmxl <= 'W';
end bvpttm;



-- Seed after: 12897019498252356346,4264563900916752515
