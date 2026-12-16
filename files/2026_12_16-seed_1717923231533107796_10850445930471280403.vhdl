-- Seed: 1717923231533107796,10850445930471280403

entity gxoa is
  port (iq : in real);
end gxoa;

architecture fsrodxbff of gxoa is
  
begin
  
end fsrodxbff;

entity yrbfypcvme is
  port (jnd : in real; ql : inout time);
end yrbfypcvme;

architecture kmj of yrbfypcvme is
  
begin
  sya : entity work.gxoa
    port map (iq => jnd);
  xmymbktof : entity work.gxoa
    port map (iq => jnd);
  ebsusa : entity work.gxoa
    port map (iq => jnd);
  
  -- Single-driven assignments
  ql <= 223 us;
end kmj;

library ieee;
use ieee.std_logic_1164.all;

entity hmgvzvor is
  port (dmnwrxaktx : out std_logic_vector(4 downto 4); deilfhkg : in real);
end hmgvzvor;

architecture nh of hmgvzvor is
  
begin
  n : entity work.gxoa
    port map (iq => deilfhkg);
  
  -- Multi-driven assignments
  dmnwrxaktx <= "X";
end nh;



-- Seed after: 6402133775505504011,10850445930471280403
