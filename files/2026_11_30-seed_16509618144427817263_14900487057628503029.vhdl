-- Seed: 16509618144427817263,14900487057628503029

library ieee;
use ieee.std_logic_1164.all;

entity myaosk is
  port (rw : inout std_logic_vector(4 to 4); mvodapg : linkage severity_level; shfhlhi : linkage boolean; ycrasbu : out boolean);
end myaosk;

architecture hqhy of myaosk is
  
begin
  -- Single-driven assignments
  ycrasbu <= FALSE;
  
  -- Multi-driven assignments
  rw <= "H";
  rw <= rw;
  rw <= (others => 'W');
  rw <= (others => 'Z');
end hqhy;

library ieee;
use ieee.std_logic_1164.all;

entity qjgrz is
  port (orr : linkage character; fmdnylhybj : buffer integer; mutxt : in std_logic_vector(1 to 2); sxlbn : inout real);
end qjgrz;

library ieee;
use ieee.std_logic_1164.all;

architecture fsrmtkjr of qjgrz is
  signal kdowbhbqgw : boolean;
  signal nugsinhgu : boolean;
  signal gqrgegic : severity_level;
  signal yxqjdclt : std_logic_vector(4 to 4);
  signal t : boolean;
  signal wwwtayyeqq : boolean;
  signal jbimruk : severity_level;
  signal ffyztckm : std_logic_vector(4 to 4);
begin
  vkoj : entity work.myaosk
    port map (rw => ffyztckm, mvodapg => jbimruk, shfhlhi => wwwtayyeqq, ycrasbu => t);
  rimr : entity work.myaosk
    port map (rw => yxqjdclt, mvodapg => gqrgegic, shfhlhi => nugsinhgu, ycrasbu => kdowbhbqgw);
  
  -- Multi-driven assignments
  ffyztckm <= ffyztckm;
  yxqjdclt <= (others => 'Z');
end fsrmtkjr;



-- Seed after: 4241012341549662296,14900487057628503029
