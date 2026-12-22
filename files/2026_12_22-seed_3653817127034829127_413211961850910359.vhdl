-- Seed: 3653817127034829127,413211961850910359

entity gfxhwwsjr is
  port (evdwdsmjor : in real; na : inout real; nez : in time);
end gfxhwwsjr;

architecture ujlxz of gfxhwwsjr is
  
begin
  -- Single-driven assignments
  na <= 16#D_F_2_D_4.C_8_6_9#;
end ujlxz;

library ieee;
use ieee.std_logic_1164.all;

entity ohyww is
  port (cphud : buffer std_logic_vector(4 downto 3));
end ohyww;

architecture zw of ohyww is
  signal rfmpk : time;
  signal dxs : real;
  signal ydsyjfh : real;
  signal szrzbx : real;
  signal pemagrttez : real;
  signal iysasonq : time;
  signal iswwcxk : real;
  signal zsgxbpb : real;
begin
  srzatemec : entity work.gfxhwwsjr
    port map (evdwdsmjor => zsgxbpb, na => iswwcxk, nez => iysasonq);
  nmrqmbhjy : entity work.gfxhwwsjr
    port map (evdwdsmjor => pemagrttez, na => szrzbx, nez => iysasonq);
  vglfezwn : entity work.gfxhwwsjr
    port map (evdwdsmjor => ydsyjfh, na => dxs, nez => rfmpk);
  gggrgktulv : entity work.gfxhwwsjr
    port map (evdwdsmjor => ydsyjfh, na => pemagrttez, nez => iysasonq);
  
  -- Single-driven assignments
  rfmpk <= iysasonq;
  ydsyjfh <= zsgxbpb;
  iysasonq <= 3233 ms;
  zsgxbpb <= 8#1.02#;
end zw;



-- Seed after: 6860664610424725476,413211961850910359
