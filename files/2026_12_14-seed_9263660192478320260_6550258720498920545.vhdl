-- Seed: 9263660192478320260,6550258720498920545

entity qhsb is
  port (ortgbr : out real; aoag : inout time; fpth : out boolean_vector(2 to 4));
end qhsb;

architecture paitcpovr of qhsb is
  
begin
  -- Single-driven assignments
  fpth <= (FALSE, FALSE, FALSE);
  ortgbr <= ortgbr;
  aoag <= 2#011# ps;
end paitcpovr;

library ieee;
use ieee.std_logic_1164.all;

entity l is
  port (gxky : out boolean; bklcaksab : buffer real; ar : out std_logic_vector(0 downto 4));
end l;

architecture d of l is
  signal axjb : boolean_vector(2 to 4);
  signal xh : time;
begin
  gjddkkwh : entity work.qhsb
    port map (ortgbr => bklcaksab, aoag => xh, fpth => axjb);
  
  -- Single-driven assignments
  gxky <= gxky;
end d;

entity rvaln is
  port (jncqhvvx : buffer time_vector(2 downto 1));
end rvaln;

library ieee;
use ieee.std_logic_1164.all;

architecture uwh of rvaln is
  signal bpr : boolean_vector(2 to 4);
  signal pvedynsmp : time;
  signal c : real;
  signal eitqch : std_logic_vector(0 downto 4);
  signal ybtseg : real;
  signal ryohqmb : boolean;
  signal xjjqa : boolean_vector(2 to 4);
  signal qyoszojzu : time;
  signal faungk : real;
  signal kfkphmzbps : std_logic_vector(0 downto 4);
  signal lk : real;
  signal eqlf : boolean;
begin
  aiad : entity work.l
    port map (gxky => eqlf, bklcaksab => lk, ar => kfkphmzbps);
  kck : entity work.qhsb
    port map (ortgbr => faungk, aoag => qyoszojzu, fpth => xjjqa);
  f : entity work.l
    port map (gxky => ryohqmb, bklcaksab => ybtseg, ar => eitqch);
  imws : entity work.qhsb
    port map (ortgbr => c, aoag => pvedynsmp, fpth => bpr);
  
  -- Multi-driven assignments
  kfkphmzbps <= kfkphmzbps;
  kfkphmzbps <= kfkphmzbps;
  kfkphmzbps <= kfkphmzbps;
end uwh;



-- Seed after: 18030865950044536079,6550258720498920545
