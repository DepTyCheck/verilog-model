-- Seed: 6027643846138666708,12666732293717370003

library ieee;
use ieee.std_logic_1164.all;

entity ptdd is
  port (qgt : in integer_vector(2 downto 0); awqkopuiz : buffer std_logic; ghqyciy : linkage std_logic_vector(1 to 3));
end ptdd;

architecture jkfigp of ptdd is
  
begin
  
end jkfigp;

library ieee;
use ieee.std_logic_1164.all;

entity zqzkzvb is
  port (nr : buffer std_logic_vector(4 to 4); pbwgcldyyh : linkage std_logic; ywyrvvmcy : buffer time);
end zqzkzvb;

library ieee;
use ieee.std_logic_1164.all;

architecture ha of zqzkzvb is
  signal ipftbnp : std_logic;
  signal mn : std_logic_vector(1 to 3);
  signal jcscinbn : std_logic;
  signal asyr : integer_vector(2 downto 0);
begin
  aapjmkv : entity work.ptdd
    port map (qgt => asyr, awqkopuiz => jcscinbn, ghqyciy => mn);
  t : entity work.ptdd
    port map (qgt => asyr, awqkopuiz => jcscinbn, ghqyciy => mn);
  il : entity work.ptdd
    port map (qgt => asyr, awqkopuiz => ipftbnp, ghqyciy => mn);
end ha;

entity beieo is
  port (oheynbl : linkage integer; imjx : linkage boolean_vector(1 downto 0));
end beieo;

library ieee;
use ieee.std_logic_1164.all;

architecture ogkm of beieo is
  signal yygl : time;
  signal m : std_logic_vector(4 to 4);
  signal eeouvlcar : integer_vector(2 downto 0);
  signal afmbxt : std_logic_vector(1 to 3);
  signal zemhik : std_logic;
  signal mxmevdpur : integer_vector(2 downto 0);
begin
  evq : entity work.ptdd
    port map (qgt => mxmevdpur, awqkopuiz => zemhik, ghqyciy => afmbxt);
  whgiohfi : entity work.ptdd
    port map (qgt => eeouvlcar, awqkopuiz => zemhik, ghqyciy => afmbxt);
  olktcsuf : entity work.zqzkzvb
    port map (nr => m, pbwgcldyyh => zemhik, ywyrvvmcy => yygl);
  
  -- Single-driven assignments
  mxmevdpur <= (8#5450#, 16#D_C_A#, 1_1);
  eeouvlcar <= (16#4_7_5_F_A#, 1_2, 8#60#);
  
  -- Multi-driven assignments
  zemhik <= zemhik;
  zemhik <= zemhik;
  m <= "W";
  zemhik <= 'Z';
end ogkm;



-- Seed after: 8532585088169703802,12666732293717370003
