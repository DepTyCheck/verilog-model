-- Seed: 9000801352719036677,4264563900916752515

library ieee;
use ieee.std_logic_1164.all;

entity c is
  port (wkvlgxrpo : out bit; pkxgsnnjcn : linkage std_logic_vector(2 to 0));
end c;

architecture qgv of c is
  
begin
  -- Single-driven assignments
  wkvlgxrpo <= '0';
end qgv;

entity ueomzzhone is
  port (qo : linkage real; fygj : buffer boolean);
end ueomzzhone;

library ieee;
use ieee.std_logic_1164.all;

architecture pwqhsom of ueomzzhone is
  signal pwakc : std_logic_vector(2 to 0);
  signal vxe : bit;
  signal qi : std_logic_vector(2 to 0);
  signal s : bit;
  signal debogs : std_logic_vector(2 to 0);
  signal ynivgpqgd : bit;
begin
  yilkey : entity work.c
    port map (wkvlgxrpo => ynivgpqgd, pkxgsnnjcn => debogs);
  eorhtfdvz : entity work.c
    port map (wkvlgxrpo => s, pkxgsnnjcn => qi);
  tffq : entity work.c
    port map (wkvlgxrpo => vxe, pkxgsnnjcn => pwakc);
  
  -- Single-driven assignments
  fygj <= TRUE;
  
  -- Multi-driven assignments
  pwakc <= debogs;
end pwqhsom;



-- Seed after: 11855794402692965374,4264563900916752515
