-- Seed: 266320678630395994,4264563900916752515

entity shopgw is
  port (zclt : buffer bit_vector(3 downto 0); vcqifqr : out boolean_vector(3 to 2));
end shopgw;

architecture fhykbyvnn of shopgw is
  
begin
  
end fhykbyvnn;

entity box is
  port (vxyec : linkage time);
end box;

architecture tbfvuq of box is
  signal r : boolean_vector(3 to 2);
  signal ainj : bit_vector(3 downto 0);
begin
  mbtx : entity work.shopgw
    port map (zclt => ainj, vcqifqr => r);
end tbfvuq;

library ieee;
use ieee.std_logic_1164.all;

entity ookcpymud is
  port (dq : out real; kfxtgoy : buffer std_logic);
end ookcpymud;

architecture hd of ookcpymud is
  signal jowlyiojh : boolean_vector(3 to 2);
  signal caewns : bit_vector(3 downto 0);
begin
  nbzc : entity work.shopgw
    port map (zclt => caewns, vcqifqr => jowlyiojh);
  
  -- Single-driven assignments
  dq <= dq;
  
  -- Multi-driven assignments
  kfxtgoy <= kfxtgoy;
  kfxtgoy <= kfxtgoy;
  kfxtgoy <= kfxtgoy;
  kfxtgoy <= '-';
end hd;



-- Seed after: 16708902956662356710,4264563900916752515
