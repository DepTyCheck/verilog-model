-- Seed: 2038623270597671235,11247572906553390835

entity ekarwdjuy is
  port (ayskthe : linkage time; gwwcpbhgq : linkage time; bmloxk : out real; qyquxxat : inout bit_vector(1 downto 3));
end ekarwdjuy;

architecture ymqp of ekarwdjuy is
  
begin
  -- Single-driven assignments
  qyquxxat <= (others => '0');
  bmloxk <= 13.0322;
end ymqp;

entity rbmjlin is
  port (hmdm : out boolean);
end rbmjlin;

architecture cdhdsrs of rbmjlin is
  signal hwuosrcut : bit_vector(1 downto 3);
  signal bcoykrrkfj : real;
  signal iyb : time;
  signal iqglf : time;
  signal qoumw : bit_vector(1 downto 3);
  signal ejhm : real;
  signal zc : time;
  signal dvlzirwihj : time;
  signal atfri : bit_vector(1 downto 3);
  signal rebbj : real;
  signal txbi : time;
  signal r : time;
begin
  amwc : entity work.ekarwdjuy
    port map (ayskthe => r, gwwcpbhgq => txbi, bmloxk => rebbj, qyquxxat => atfri);
  moxx : entity work.ekarwdjuy
    port map (ayskthe => dvlzirwihj, gwwcpbhgq => zc, bmloxk => ejhm, qyquxxat => qoumw);
  ss : entity work.ekarwdjuy
    port map (ayskthe => iqglf, gwwcpbhgq => iyb, bmloxk => bcoykrrkfj, qyquxxat => hwuosrcut);
end cdhdsrs;

library ieee;
use ieee.std_logic_1164.all;

entity yvuo is
  port (haee : out std_logic; xryzonvyr : linkage integer);
end yvuo;

architecture jgllm of yvuo is
  signal ngalq : bit_vector(1 downto 3);
  signal qkhmnohj : real;
  signal eyljmdts : time;
  signal j : time;
  signal quugssd : bit_vector(1 downto 3);
  signal jhhyy : real;
  signal q : time;
  signal zxsv : time;
begin
  bfjzggrxv : entity work.ekarwdjuy
    port map (ayskthe => zxsv, gwwcpbhgq => q, bmloxk => jhhyy, qyquxxat => quugssd);
  gdpgskqa : entity work.ekarwdjuy
    port map (ayskthe => j, gwwcpbhgq => eyljmdts, bmloxk => qkhmnohj, qyquxxat => ngalq);
  
  -- Multi-driven assignments
  haee <= 'W';
  haee <= haee;
end jgllm;



-- Seed after: 1711759280801498282,11247572906553390835
