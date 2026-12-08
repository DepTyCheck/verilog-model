-- Seed: 13483899719421376171,5375405236294463907

entity bynwpvetfm is
  port (bvgmx : linkage integer; ipaoutq : inout integer; x : linkage bit);
end bynwpvetfm;

architecture s of bynwpvetfm is
  
begin
  -- Single-driven assignments
  ipaoutq <= ipaoutq;
end s;

library ieee;
use ieee.std_logic_1164.all;

entity qam is
  port (mubw : buffer bit_vector(2 to 0); loucbzc : inout real; nfkdrt : buffer std_logic; we : out std_logic_vector(3 downto 4));
end qam;

architecture eqwzpcyh of qam is
  
begin
  -- Single-driven assignments
  loucbzc <= 12.0_4_0_2_4;
  mubw <= mubw;
end eqwzpcyh;

library ieee;
use ieee.std_logic_1164.all;

entity lgh is
  port (i : inout std_logic_vector(0 to 2); rhlfzeavb : linkage integer; qpqng : linkage std_logic_vector(3 downto 0));
end lgh;

library ieee;
use ieee.std_logic_1164.all;

architecture yyhe of lgh is
  signal part : bit;
  signal hgdwadbyk : integer;
  signal lga : bit;
  signal mth : integer;
  signal cwodle : integer;
  signal xqad : std_logic_vector(3 downto 4);
  signal rphxzorviq : std_logic;
  signal klz : real;
  signal s : bit_vector(2 to 0);
begin
  ugocoqwgu : entity work.qam
    port map (mubw => s, loucbzc => klz, nfkdrt => rphxzorviq, we => xqad);
  oslbazkdau : entity work.bynwpvetfm
    port map (bvgmx => cwodle, ipaoutq => mth, x => lga);
  bfqjxesw : entity work.bynwpvetfm
    port map (bvgmx => rhlfzeavb, ipaoutq => hgdwadbyk, x => part);
  
  -- Multi-driven assignments
  i <= "11W";
  i <= i;
  i <= i;
  rphxzorviq <= rphxzorviq;
end yyhe;



-- Seed after: 14926374336215764232,5375405236294463907
