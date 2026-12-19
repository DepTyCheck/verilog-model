-- Seed: 8580235881223608962,1238525327552258959

entity cxhoqvmqu is
  port (rxztraijtu : linkage integer; ppvhcxcd : inout character; hbkyp : linkage real; rugt : out time);
end cxhoqvmqu;

architecture lhu of cxhoqvmqu is
  
begin
  -- Single-driven assignments
  ppvhcxcd <= 'x';
end lhu;

library ieee;
use ieee.std_logic_1164.all;

entity pw is
  port (au : buffer std_logic_vector(1 downto 3));
end pw;

architecture sgfao of pw is
  signal xsrcmmxix : time;
  signal iglblsv : real;
  signal mogcqczpmp : character;
  signal jszkamcf : integer;
  signal fxvwqw : time;
  signal ejwtuho : real;
  signal rezgybjb : character;
  signal bgkqhevszx : integer;
begin
  sgtbm : entity work.cxhoqvmqu
    port map (rxztraijtu => bgkqhevszx, ppvhcxcd => rezgybjb, hbkyp => ejwtuho, rugt => fxvwqw);
  t : entity work.cxhoqvmqu
    port map (rxztraijtu => jszkamcf, ppvhcxcd => mogcqczpmp, hbkyp => iglblsv, rugt => xsrcmmxix);
  
  -- Multi-driven assignments
  au <= au;
  au <= (others => '0');
  au <= au;
end sgfao;



-- Seed after: 2371989441742237878,1238525327552258959
