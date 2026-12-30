-- Seed: 7841972612933097671,10066901863146277547

library ieee;
use ieee.std_logic_1164.all;

entity yruxftpm is
  port (qx : out std_logic; ob : in real; xzgqfddhu : linkage std_logic_vector(0 downto 0); qsqnfx : buffer std_logic_vector(2 to 2));
end yruxftpm;

architecture rkcdexb of yruxftpm is
  
begin
  -- Multi-driven assignments
  qsqnfx <= (others => '-');
  qsqnfx <= "Z";
end rkcdexb;

entity nsgio is
  port (wjvqmgkos : buffer real);
end nsgio;

library ieee;
use ieee.std_logic_1164.all;

architecture ayrgelrzz of nsgio is
  signal czjxi : std_logic_vector(2 to 2);
  signal yjyojfhzn : std_logic_vector(0 downto 0);
  signal ur : real;
  signal rtzylcra : std_logic_vector(2 to 2);
  signal wvrzsbrrwf : std_logic_vector(0 downto 0);
  signal vkzwxxibwm : real;
  signal gvcz : std_logic;
begin
  camypk : entity work.yruxftpm
    port map (qx => gvcz, ob => vkzwxxibwm, xzgqfddhu => wvrzsbrrwf, qsqnfx => rtzylcra);
  spnlujizmy : entity work.yruxftpm
    port map (qx => gvcz, ob => ur, xzgqfddhu => yjyojfhzn, qsqnfx => czjxi);
  
  -- Single-driven assignments
  ur <= vkzwxxibwm;
  vkzwxxibwm <= wjvqmgkos;
  wjvqmgkos <= 16#0_E_8.61#;
end ayrgelrzz;

entity bcnmrmymip is
  port (m : inout integer; cucwbztpp : in integer);
end bcnmrmymip;

architecture mtbmyqir of bcnmrmymip is
  
begin
  -- Single-driven assignments
  m <= m;
end mtbmyqir;

entity tr is
  port (jayfgp : out real; nmi : linkage boolean; gaufukplnk : in boolean_vector(2 downto 2));
end tr;

architecture vly of tr is
  signal gpsto : integer;
  signal lphqnghdaa : integer;
  signal n : real;
begin
  zjevjrg : entity work.nsgio
    port map (wjvqmgkos => n);
  pgmtfgc : entity work.bcnmrmymip
    port map (m => lphqnghdaa, cucwbztpp => gpsto);
  
  -- Single-driven assignments
  jayfgp <= n;
  gpsto <= lphqnghdaa;
end vly;



-- Seed after: 6130999738549963801,10066901863146277547
