-- Seed: 38577097977227198,9418493097342925883

entity od is
  port (ffmruslcna : buffer time; hhovaq : linkage time);
end od;

architecture qnom of od is
  
begin
  
end qnom;

entity rmkoes is
  port (ob : buffer time_vector(2 to 0); gwqxtxpgu : linkage time);
end rmkoes;

architecture prko of rmkoes is
  signal ybxabbninf : time;
  signal siieenjrv : time;
  signal a : time;
begin
  fuo : entity work.od
    port map (ffmruslcna => a, hhovaq => gwqxtxpgu);
  mxxc : entity work.od
    port map (ffmruslcna => siieenjrv, hhovaq => ybxabbninf);
end prko;

library ieee;
use ieee.std_logic_1164.all;

entity puhybxnsz is
  port (rdwewcyi : linkage time; gxdowqv : in std_logic; gswjomztc : inout bit);
end puhybxnsz;

architecture ryyqi of puhybxnsz is
  signal jhdomhxiz : time;
  signal iagdm : time;
  signal de : time_vector(2 to 0);
begin
  tzxwzvobbw : entity work.rmkoes
    port map (ob => de, gwqxtxpgu => rdwewcyi);
  zkjiwkxs : entity work.od
    port map (ffmruslcna => iagdm, hhovaq => jhdomhxiz);
  
  -- Single-driven assignments
  gswjomztc <= '1';
end ryyqi;



-- Seed after: 8143954207822648564,9418493097342925883
