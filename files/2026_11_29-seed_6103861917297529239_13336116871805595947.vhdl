-- Seed: 6103861917297529239,13336116871805595947

entity dy is
  port (xwyxe : in time; j : in integer);
end dy;

architecture zibs of dy is
  
begin
  
end zibs;

entity tfcx is
  port (jxd : out severity_level);
end tfcx;

architecture yyeldlm of tfcx is
  signal vljaphf : time;
  signal zexkp : integer;
  signal fxb : time;
  signal hzjqmyyzbn : integer;
  signal yxm : time;
begin
  xd : entity work.dy
    port map (xwyxe => yxm, j => hzjqmyyzbn);
  pzxeq : entity work.dy
    port map (xwyxe => fxb, j => zexkp);
  z : entity work.dy
    port map (xwyxe => yxm, j => hzjqmyyzbn);
  lnusbnaqfh : entity work.dy
    port map (xwyxe => vljaphf, j => hzjqmyyzbn);
end yyeldlm;

entity dwai is
  port (fladnr : out integer; zsuyxrbrg : in severity_level; fbbhgxke : in integer);
end dwai;

architecture xvuisvk of dwai is
  signal duj : time;
  signal dhgodfi : time;
  signal cfm : integer;
  signal wjd : time;
begin
  vuaupls : entity work.dy
    port map (xwyxe => wjd, j => cfm);
  mpliax : entity work.dy
    port map (xwyxe => dhgodfi, j => cfm);
  ddqak : entity work.dy
    port map (xwyxe => duj, j => fbbhgxke);
  
  -- Single-driven assignments
  fladnr <= cfm;
end xvuisvk;

library ieee;
use ieee.std_logic_1164.all;

entity inqachbsch is
  port (jqnbjth : linkage std_logic_vector(0 to 4); inbmbopx : out std_logic_vector(1 downto 2));
end inqachbsch;

architecture kydjmsm of inqachbsch is
  signal nruxnm : integer;
  signal gxksafna : severity_level;
  signal dzwenqtk : integer;
  signal fg : severity_level;
  signal unqsud : integer;
begin
  zznxyqs : entity work.dwai
    port map (fladnr => unqsud, zsuyxrbrg => fg, fbbhgxke => dzwenqtk);
  ymosvb : entity work.dwai
    port map (fladnr => dzwenqtk, zsuyxrbrg => gxksafna, fbbhgxke => nruxnm);
  
  -- Single-driven assignments
  gxksafna <= NOTE;
  fg <= WARNING;
  nruxnm <= 16#F16#;
  
  -- Multi-driven assignments
  inbmbopx <= "";
  inbmbopx <= inbmbopx;
end kydjmsm;



-- Seed after: 7698285062898167451,13336116871805595947
