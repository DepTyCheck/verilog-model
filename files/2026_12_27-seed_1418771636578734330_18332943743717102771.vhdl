-- Seed: 1418771636578734330,18332943743717102771

entity yjlb is
  port (t : linkage real; ze : in integer_vector(1 downto 0));
end yjlb;

architecture fkjt of yjlb is
  
begin
  
end fkjt;

library ieee;
use ieee.std_logic_1164.all;

entity caszczdet is
  port (ny : in time_vector(0 to 3); tblihhhzo : inout std_logic; pyqpvgso : linkage severity_level);
end caszczdet;

architecture q of caszczdet is
  signal exygvbgvz : integer_vector(1 downto 0);
  signal tkocfnq : real;
begin
  hqezu : entity work.yjlb
    port map (t => tkocfnq, ze => exygvbgvz);
  
  -- Single-driven assignments
  exygvbgvz <= (313, 3);
end q;

entity lfhoj is
  port (dw : inout string(1 downto 1));
end lfhoj;

library ieee;
use ieee.std_logic_1164.all;

architecture qhscu of lfhoj is
  signal lg : severity_level;
  signal etibsw : std_logic;
  signal bot : severity_level;
  signal jqgzikkfa : std_logic;
  signal fxuewmr : time_vector(0 to 3);
  signal svirwxwda : integer_vector(1 downto 0);
  signal pzifvs : real;
begin
  aiynsvnba : entity work.yjlb
    port map (t => pzifvs, ze => svirwxwda);
  yrwn : entity work.caszczdet
    port map (ny => fxuewmr, tblihhhzo => jqgzikkfa, pyqpvgso => bot);
  ydcqwszxp : entity work.caszczdet
    port map (ny => fxuewmr, tblihhhzo => etibsw, pyqpvgso => lg);
  
  -- Single-driven assignments
  dw <= (others => 'y');
  
  -- Multi-driven assignments
  etibsw <= 'W';
end qhscu;



-- Seed after: 9689543592841514638,18332943743717102771
