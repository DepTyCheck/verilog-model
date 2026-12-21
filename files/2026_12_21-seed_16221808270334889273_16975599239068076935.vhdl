-- Seed: 16221808270334889273,16975599239068076935

entity bvusby is
  port (vbjslajnx : in time; oc : buffer real_vector(1 to 3); stnd : linkage time);
end bvusby;

architecture g of bvusby is
  
begin
  
end g;

library ieee;
use ieee.std_logic_1164.all;

entity f is
  port (rnhofrodm : linkage std_logic_vector(4 to 0); spkaneqjep : buffer std_logic);
end f;

architecture asfvqdc of f is
  signal pcijrbxe : time;
  signal k : real_vector(1 to 3);
  signal rltlrxf : time;
  signal zfvfwm : real_vector(1 to 3);
  signal byedmdc : time;
  signal fyqczkns : real_vector(1 to 3);
  signal pcajxr : time;
  signal ncuykofma : time;
  signal vfvtpw : real_vector(1 to 3);
  signal bql : time;
begin
  hbndyhrsxq : entity work.bvusby
    port map (vbjslajnx => bql, oc => vfvtpw, stnd => ncuykofma);
  mpfyzlte : entity work.bvusby
    port map (vbjslajnx => pcajxr, oc => fyqczkns, stnd => bql);
  lrhfeoboqe : entity work.bvusby
    port map (vbjslajnx => byedmdc, oc => zfvfwm, stnd => rltlrxf);
  zsv : entity work.bvusby
    port map (vbjslajnx => bql, oc => k, stnd => pcijrbxe);
  
  -- Single-driven assignments
  pcajxr <= 8#6007.21# ns;
  byedmdc <= bql;
  
  -- Multi-driven assignments
  spkaneqjep <= '-';
end asfvqdc;



-- Seed after: 16909422376059336049,16975599239068076935
