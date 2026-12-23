-- Seed: 9233971258069036303,4264563900916752515

entity vo is
  port (hedqpoewq : inout real);
end vo;

architecture k of vo is
  
begin
  -- Single-driven assignments
  hedqpoewq <= 4133.1112;
end k;

entity lew is
  port (imfw : in real; nhrpk : linkage time; kzs : in time_vector(2 downto 2); toimwvbnj : buffer real);
end lew;

architecture e of lew is
  signal dejp : real;
begin
  nh : entity work.vo
    port map (hedqpoewq => toimwvbnj);
  eqbaduuv : entity work.vo
    port map (hedqpoewq => dejp);
end e;

library ieee;
use ieee.std_logic_1164.all;

entity bosanwg is
  port (tjd : linkage std_logic; x : linkage real; xt : buffer std_logic_vector(1 to 4); xjyf : inout real);
end bosanwg;

architecture ipqbvij of bosanwg is
  signal z : time_vector(2 downto 2);
  signal zul : time;
  signal sbb : real;
  signal lvjbow : real;
  signal xnkaux : real;
begin
  edjbqytwh : entity work.vo
    port map (hedqpoewq => xnkaux);
  kharvjb : entity work.vo
    port map (hedqpoewq => lvjbow);
  za : entity work.vo
    port map (hedqpoewq => sbb);
  zdecbfyy : entity work.lew
    port map (imfw => xjyf, nhrpk => zul, kzs => z, toimwvbnj => xjyf);
  
  -- Multi-driven assignments
  xt <= ('1', 'X', 'X', 'Z');
  xt <= ('0', '1', 'W', 'Z');
  xt <= xt;
end ipqbvij;

entity gtdgzcmzkg is
  port (tzu : linkage real; wnjdcgb : out time);
end gtdgzcmzkg;

architecture ygif of gtdgzcmzkg is
  signal wd : real;
  signal sevhl : time_vector(2 downto 2);
  signal o : real;
begin
  gvvqochwe : entity work.lew
    port map (imfw => o, nhrpk => wnjdcgb, kzs => sevhl, toimwvbnj => wd);
  
  -- Single-driven assignments
  sevhl <= sevhl;
end ygif;



-- Seed after: 5819129012453869887,4264563900916752515
