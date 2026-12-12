-- Seed: 9888627560675607228,17697310114287463407

entity sjycgk is
  port (zlc : linkage bit; atemwmgipq : in integer_vector(3 to 0));
end sjycgk;

architecture hjd of sjycgk is
  
begin
  
end hjd;

library ieee;
use ieee.std_logic_1164.all;

entity qkqku is
  port (xv : in time; q : buffer std_logic_vector(2 to 2));
end qkqku;

architecture knwhddr of qkqku is
  signal l : integer_vector(3 to 0);
  signal esvpev : bit;
  signal tcpb : bit;
  signal rhm : integer_vector(3 to 0);
  signal td : bit;
begin
  ssvpjk : entity work.sjycgk
    port map (zlc => td, atemwmgipq => rhm);
  op : entity work.sjycgk
    port map (zlc => tcpb, atemwmgipq => rhm);
  jnvijqzb : entity work.sjycgk
    port map (zlc => esvpev, atemwmgipq => l);
  
  -- Single-driven assignments
  l <= (others => 0);
  rhm <= rhm;
  
  -- Multi-driven assignments
  q <= (others => 'X');
  q <= (others => 'Z');
end knwhddr;



-- Seed after: 7870833385442345863,17697310114287463407
