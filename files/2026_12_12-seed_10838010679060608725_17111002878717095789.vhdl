-- Seed: 10838010679060608725,17111002878717095789

library ieee;
use ieee.std_logic_1164.all;

entity xexdvwhvo is
  port (t : inout time; nemlmyovbg : linkage time; el : inout integer_vector(3 downto 1); jvcd : in std_logic);
end xexdvwhvo;

architecture dsunfacha of xexdvwhvo is
  
begin
  -- Single-driven assignments
  el <= (8#5475#, 0_3_3, 4_1_3);
  t <= 2#1.11011# ns;
end dsunfacha;

entity qgyefg is
  port (qptoz : buffer string(1 to 5));
end qgyefg;

library ieee;
use ieee.std_logic_1164.all;

architecture pxhqyiiyvt of qgyefg is
  signal mioztkqlcf : std_logic;
  signal qsf : integer_vector(3 downto 1);
  signal vwzsvypac : time;
  signal dczqi : time;
begin
  cz : entity work.xexdvwhvo
    port map (t => dczqi, nemlmyovbg => vwzsvypac, el => qsf, jvcd => mioztkqlcf);
  
  -- Single-driven assignments
  qptoz <= qptoz;
  
  -- Multi-driven assignments
  mioztkqlcf <= '1';
  mioztkqlcf <= mioztkqlcf;
  mioztkqlcf <= '0';
  mioztkqlcf <= mioztkqlcf;
end pxhqyiiyvt;

library ieee;
use ieee.std_logic_1164.all;

entity ilnxsreh is
  port (t : in std_logic; c : out integer; diou : out time);
end ilnxsreh;

architecture rcjqn of ilnxsreh is
  signal ctpjhmcu : integer_vector(3 downto 1);
  signal ffugr : time;
  signal fgkuzx : string(1 to 5);
  signal cihtcxxse : string(1 to 5);
  signal qocdfmq : integer_vector(3 downto 1);
  signal sxqgh : time;
  signal dvtwkzea : time;
begin
  wrevwtab : entity work.xexdvwhvo
    port map (t => dvtwkzea, nemlmyovbg => sxqgh, el => qocdfmq, jvcd => t);
  vamgfv : entity work.qgyefg
    port map (qptoz => cihtcxxse);
  imphxbxogm : entity work.qgyefg
    port map (qptoz => fgkuzx);
  afdwzlkha : entity work.xexdvwhvo
    port map (t => ffugr, nemlmyovbg => diou, el => ctpjhmcu, jvcd => t);
  
  -- Single-driven assignments
  c <= c;
end rcjqn;



-- Seed after: 1598541918729069527,17111002878717095789
