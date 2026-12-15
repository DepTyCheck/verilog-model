-- Seed: 12709619679000731612,5055548114047852695

entity xjqebkagaw is
  port (zbwfmqhvu : buffer time_vector(2 downto 4));
end xjqebkagaw;

architecture gshr of xjqebkagaw is
  
begin
  -- Single-driven assignments
  zbwfmqhvu <= (others => 0 ns);
end gshr;

entity w is
  port (ssfnecen : out time);
end w;

architecture wrcq of w is
  signal u : time_vector(2 downto 4);
  signal ivslnrsj : time_vector(2 downto 4);
  signal axkef : time_vector(2 downto 4);
  signal yxmirkgy : time_vector(2 downto 4);
begin
  zvtildsbf : entity work.xjqebkagaw
    port map (zbwfmqhvu => yxmirkgy);
  unbtqqsw : entity work.xjqebkagaw
    port map (zbwfmqhvu => axkef);
  hjqzeyzj : entity work.xjqebkagaw
    port map (zbwfmqhvu => ivslnrsj);
  rmjdgigzfz : entity work.xjqebkagaw
    port map (zbwfmqhvu => u);
end wrcq;

library ieee;
use ieee.std_logic_1164.all;

entity bpcy is
  port (lqmtdnei : buffer integer; wp : out bit; gjnd : buffer time; vgqaf : out std_logic);
end bpcy;

architecture yjisct of bpcy is
  
begin
  nziczmpf : entity work.w
    port map (ssfnecen => gjnd);
  
  -- Single-driven assignments
  wp <= '1';
  lqmtdnei <= lqmtdnei;
end yjisct;

entity ozpqhftfz is
  port (htv : in time; ffszkyit : in character; gqbvbb : out real);
end ozpqhftfz;

library ieee;
use ieee.std_logic_1164.all;

architecture kzychdu of ozpqhftfz is
  signal yuqjvolzl : time_vector(2 downto 4);
  signal yrmugbvpjd : std_logic;
  signal zmk : time;
  signal ewu : bit;
  signal se : integer;
begin
  st : entity work.bpcy
    port map (lqmtdnei => se, wp => ewu, gjnd => zmk, vgqaf => yrmugbvpjd);
  fpgbcpfl : entity work.xjqebkagaw
    port map (zbwfmqhvu => yuqjvolzl);
  
  -- Single-driven assignments
  gqbvbb <= 3_1_1.2140;
  
  -- Multi-driven assignments
  yrmugbvpjd <= yrmugbvpjd;
  yrmugbvpjd <= yrmugbvpjd;
  yrmugbvpjd <= yrmugbvpjd;
  yrmugbvpjd <= 'X';
end kzychdu;



-- Seed after: 5976638843192570185,5055548114047852695
