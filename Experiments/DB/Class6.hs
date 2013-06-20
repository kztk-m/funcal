{-# LANGUAGE NoMonomorphismRestriction #-}
module DB.Class6 where 

import Language.FUnCAL

import Data.List
import Control.Monad 
import Util

db = 
    (\ t237 ->
       (return . (!! 21)) =<< (gfixG 22 (\ t236 ->
                                           sequence
                                             [unionsG [(LConst "name") >: ((LConst "String") >: ((LString "address") >: end)),
                                                       (LConst "src") >: ((LConst "Class") >: (return (t236 !! 8))),
                                                       (LConst "dest") >: ((LConst "Class") >: (return (t236 !! 9)))],
                                              unionsG [(LConst "name") >: ((LConst "String") >: ((LString "phone") >: end)),
                                                       (LConst "src") >: ((LConst "Class") >: (return (t236 !! 9))),
                                                       (LConst "dest") >: ((LConst "Class") >: (return (t236 !! 10)))],
                                              unionsG [(LConst "name") >: ((LConst "String") >: ((LString "name") >: end)),
                                                       (LConst "is_primary") >: (return (t236 !! 13)),
                                                       (LConst "type") >: (return (t236 !! 11))],
                                              unionsG [(LConst "name") >: ((LConst "String") >: ((LString "addr") >: end)),
                                                       (LConst "is_primary") >: (return (t236 !! 14)),
                                                       (LConst "type") >: (return (t236 !! 11))],
                                              unionsG [(LConst "name") >: ((LConst "String") >: ((LString "number") >: end)),
                                                       (LConst "is_primary") >: (return (t236 !! 15)),
                                                       (LConst "type") >: (return (t236 !! 12))],
                                              (LConst "Attribute") >: (return (t236 !! 2)),
                                              (LConst "Attribute") >: (return (t236 !! 3)),
                                              (LConst "Attribute") >: (return (t236 !! 4)),
                                              unionsG [(LConst "name") >: ((LConst "String") >: ((LString "Person") >: end)),
                                                       (LConst "is_persistent") >: (return (t236 !! 16)),
                                                       (LConst "attrs") >: (return (t236 !! 5)),
                                                       (LConst "src_of") >: ((LConst "Association") >: (return (t236 !! 0)))],
                                              unionsG [(LConst "name") >: ((LConst "String") >: ((LString "Address") >: end)),
                                                       (LConst "is_persistent") >: (return (t236 !! 17)),
                                                       (LConst "attrs") >: (return (t236 !! 6)),
                                                       (LConst "src_of") >: ((LConst "Association") >: (return (t236 !! 1)))],
                                              unionsG [(LConst "name") >: ((LConst "String") >: ((LString "Phone") >: end)),
                                                       (LConst "is_persistent") >: (return (t236 !! 18)),
                                                       (LConst "attrs") >: (return (t236 !! 7))],
                                              (LConst "PrimitiveDataType") >: (return (t236 !! 19)),
                                              (LConst "PrimitiveDataType") >: (return (t236 !! 20)),
                                              (LConst "Boolean") >: ((LBool True) >: end),
                                              (LConst "Boolean") >: ((LBool True) >: end),
                                              (LConst "Boolean") >: ((LBool True) >: end),
                                              (LConst "Boolean") >: ((LBool True) >: end),
                                              (LConst "Boolean") >: ((LBool False) >: end),
                                              (LConst "Boolean") >: ((LBool True) >: end),
                                              (LConst "name") >: ((LConst "String") >: ((LString "String") >: end)),
                                              (LConst "name") >: ((LConst "String") >: ((LString "Integer") >: end)),
                                              unionsG [(LConst "Association") >: (return (t236 !! 0)),
                                                       (LConst "Association") >: (return (t236 !! 1))]])))




query xdb = 
    (\ xtables t946 ->
       (paraG (\ xL10 t943 ->
                 (\ xfv6 t945 ->
                    if xL10 == (LConst "Table") then
                      xL10 >: ((paraG (\ xL12 t933 ->
                                         (\ xfv7 t935 ->
                                            if xL12 == (LConst "fkeys") then
                                              xL12 >: ((paraG (\ xL14 t923 ->
                                                                 (\ xfv8 t925 ->
                                                                    if xL14 == (LConst "Fkey") then
                                                                      xL14 >: ((paraG (\ xL16 t913 ->
                                                                                         (\ xref t915 ->
                                                                                            if xL16 == (LConst "ref") then
                                                                                              (\b t f -> b >>= (\x -> if x then t else f))
                                                                                              (isEmptyG =<< ((paraG (\ xL t848 t850 ->
                                                                                                                       if xL == (LConst "Table") then
                                                                                                                         (paraG (\ xL t839 t841 ->
                                                                                                                                   if xL == (LConst "String") then
                                                                                                                                     (paraG (\ xrname t830 t832 ->
                                                                                                                                               (paraG (\ xL t823 t825 ->
                                                                                                                                                         if xL == (LConst "name") then
                                                                                                                                                           (paraG (\ xL t814 t816 ->
                                                                                                                                                                     if xL == (LConst "String") then
                                                                                                                                                                       (paraG (\ xtname t805 t807 ->
                                                                                                                                                                                 if xtname == xrname then
                                                                                                                                                                                   (LConst "ref") >: end
                                                                                                                                                                                 else
                                                                                                                                                                                   end)) t814
                                                                                                                                                                     else
                                                                                                                                                                       end)) t823
                                                                                                                                                         else
                                                                                                                                                           end)) t848)) t839
                                                                                                                                   else
                                                                                                                                     end)) =<<
                                                                                                                           (xref [])
                                                                                                                       else
                                                                                                                         end)) =<<
                                                                                                               (xtables [])))
                                                                                              (xL16 >: (xref []))
                                                                                              (xL16 >: ((paraG (\ xL t901 ->
                                                                                                                  (\ xtable t903 ->
                                                                                                                     if xL == (LConst "Table") then
                                                                                                                       (paraG (\ xL t892 t894 ->
                                                                                                                                 if xL == (LConst "String") then
                                                                                                                                   (paraG (\ xrname t883 t885 ->
                                                                                                                                             (paraG (\ xL t876 t878 ->
                                                                                                                                                       if xL == (LConst "name") then
                                                                                                                                                         (paraG (\ xL t867 t869 ->
                                                                                                                                                                   if xL == (LConst "String") then
                                                                                                                                                                     (paraG (\ xtname t858 t860 ->
                                                                                                                                                                               if xtname == xrname then
                                                                                                                                                                                 (LConst "Table") >: (xtable [])
                                                                                                                                                                               else
                                                                                                                                                                                 end)) t867
                                                                                                                                                                   else
                                                                                                                                                                     end)) t876
                                                                                                                                                       else
                                                                                                                                                         end)) =<<
                                                                                                                                               (xtable []))) t892
                                                                                                                                 else
                                                                                                                                   end)) =<<
                                                                                                                         (xref [])
                                                                                                                     else
                                                                                                                       end) (\ t902 ->
                                                                                                                               return t901))) =<<
                                                                                                          (xtables [])))
                                                                                            else
                                                                                              xL16 >: (xref [])) (\ t914 ->
                                                                                                                    return t913))) =<<
                                                                                 (xfv8 []))
                                                                    else
                                                                      xL14 >: (xfv8 [])) (\ t924 ->
                                                                                            return t923))) =<<
                                                         (xfv7 []))
                                            else
                                              xL12 >: (xfv7 [])) (\ t934 -> return t933))) =<<
                                 (xfv6 []))
                    else
                      xL10 >: (xfv6 [])) (\ t944 -> return t943))) =<<
         (xtables t946)) (\ t797 ->
                            (paraG (\ xL t794 ->
                                      (\ xclass t796 ->
                                         if xL == (LConst "Class") then
                                           (paraG (\ xL t730 t732 ->
                                                     if xL == (LConst "is_persistent") then
                                                       (paraG (\ xL t721 t723 ->
                                                                 if xL == (LConst "Boolean") then
                                                                   (paraG (\ xL t712 t714 ->
                                                                             if xL == (LBool True) then
                                                                               ((\ xdests t706 ->
                                                                                   (paraG (\ xL41 t703 ->
                                                                                             (\ xtable t705 ->
                                                                                                if xL41 == (LConst "Table") then
                                                                                                  (\b t f -> b >>= (\x -> if x then t else f))
                                                                                                  (isEmptyG =<< ((paraG (\ xL t472 t474 ->
                                                                                                                           if xL == (LConst "cols") then
                                                                                                                             (paraG (\ xL t463 t465 ->
                                                                                                                                       if xL == (LConst "Column") then
                                                                                                                                         (paraG (\ xL t454 t456 ->
                                                                                                                                                   if xL == (LConst "name") then
                                                                                                                                                     (paraG (\ xL t445 t447 ->
                                                                                                                                                               if xL == (LConst "String") then
                                                                                                                                                                 (paraG (\ xcname t436 t438 ->
                                                                                                                                                                           (LConst "Table") >: end)) t445
                                                                                                                                                               else
                                                                                                                                                                 end)) t454
                                                                                                                                                   else
                                                                                                                                                     end)) t463
                                                                                                                                       else
                                                                                                                                         end)) t472
                                                                                                                           else
                                                                                                                             end)) =<<
                                                                                                                   (xtable [])))
                                                                                                  (xL41 >: (xtable []))
                                                                                                  (xL41 >: ((paraG (\ xL t691 ->
                                                                                                                      (\ xcols t693 ->
                                                                                                                         if xL == (LConst "cols") then
                                                                                                                           (paraG (\ xL t682 t684 ->
                                                                                                                                     if xL == (LConst "Column") then
                                                                                                                                       (paraG (\ xL t673 t675 ->
                                                                                                                                                 if xL == (LConst "name") then
                                                                                                                                                   (paraG (\ xL t664 t666 ->
                                                                                                                                                             if xL == (LConst "String") then
                                                                                                                                                               (paraG (\ xcname t655 t657 ->
                                                                                                                                                                         unionsG [xtable [],
                                                                                                                                                                                  (paraG (\ xL t545 t547 ->
                                                                                                                                                                                            if xL == (LConst "attrs") then
                                                                                                                                                                                              (paraG (\ xL t536 ->
                                                                                                                                                                                                        (\ xfv29 t538 ->
                                                                                                                                                                                                           if xL == (LConst "Attribute") then
                                                                                                                                                                                                             (paraG (\ xL t527 t529 ->
                                                                                                                                                                                                                       if xL == (LConst "is_primary") then
                                                                                                                                                                                                                         (paraG (\ xL t518 t520 ->
                                                                                                                                                                                                                                   if xL == (LConst "Boolean") then
                                                                                                                                                                                                                                     (paraG (\ xL t509 t511 ->
                                                                                                                                                                                                                                               if xL == (LBool True) then
                                                                                                                                                                                                                                                 (paraG (\ xL t500 t502 ->
                                                                                                                                                                                                                                                           if xL == (LConst "name") then
                                                                                                                                                                                                                                                             (paraG (\ xL t491 t493 ->
                                                                                                                                                                                                                                                                       if xL == (LConst "String") then
                                                                                                                                                                                                                                                                         (paraG (\ xpname t482 t484 ->
                                                                                                                                                                                                                                                                                   if xcname == xpname then
                                                                                                                                                                                                                                                                                     (LConst "pkey") >: (xcols [])
                                                                                                                                                                                                                                                                                   else
                                                                                                                                                                                                                                                                                     end)) t491
                                                                                                                                                                                                                                                                       else
                                                                                                                                                                                                                                                                         end)) t500
                                                                                                                                                                                                                                                           else
                                                                                                                                                                                                                                                             end)) =<<
                                                                                                                                                                                                                                                   (xfv29 [])
                                                                                                                                                                                                                                               else
                                                                                                                                                                                                                                                 end)) t518
                                                                                                                                                                                                                                   else
                                                                                                                                                                                                                                     end)) t527
                                                                                                                                                                                                                       else
                                                                                                                                                                                                                         end)) =<<
                                                                                                                                                                                                               (xfv29 [])
                                                                                                                                                                                                           else
                                                                                                                                                                                                             end) (\ t537 ->
                                                                                                                                                                                                                     return t536))) t545
                                                                                                                                                                                            else
                                                                                                                                                                                              end)) =<<
                                                                                                                                                                                    (xclass []),
                                                                                                                                                                                  (paraG (\ xL t642 ->
                                                                                                                                                                                            (\ xfv19 t644 ->
                                                                                                                                                                                               if xL == (LConst "Class") then
                                                                                                                                                                                                 (paraG (\ xL t633 t635 ->
                                                                                                                                                                                                           if xL == (LConst "is_persistent") then
                                                                                                                                                                                                             (paraG (\ xL t624 t626 ->
                                                                                                                                                                                                                       if xL == (LConst "Boolean") then
                                                                                                                                                                                                                         (paraG (\ xL t615 t617 ->
                                                                                                                                                                                                                                   if xL == (LBool True) then
                                                                                                                                                                                                                                     (paraG (\ xL t606 t608 ->
                                                                                                                                                                                                                                               if xL == (LConst "attrs") then
                                                                                                                                                                                                                                                 (paraG (\ xL t597 t599 ->
                                                                                                                                                                                                                                                           if xL == (LConst "Attribute") then
                                                                                                                                                                                                                                                             (paraG (\ xL t588 t590 ->
                                                                                                                                                                                                                                                                       if xL == (LConst "name") then
                                                                                                                                                                                                                                                                         (paraG (\ xL t579 t581 ->
                                                                                                                                                                                                                                                                                   if xL == (LConst "String") then
                                                                                                                                                                                                                                                                                     (paraG (\ xaname t570 t572 ->
                                                                                                                                                                                                                                                                                               (paraG (\ xL t563 t565 ->
                                                                                                                                                                                                                                                                                                         if xL == (LConst "name") then
                                                                                                                                                                                                                                                                                                           if xcname == xaname then
                                                                                                                                                                                                                                                                                                             (LConst "fkeys") >: (LConst "Fkey") >: (unionsG [(LConst "cols") >: (xcols []),
                                                                                                                                                                                                                                                                                                                                                              (LConst "ref") >: (return t563)])
                                                                                                                                                                                                                                                                                                           else
                                                                                                                                                                                                                                                                                                             end
                                                                                                                                                                                                                                                                                                         else
                                                                                                                                                                                                                                                                                                           end)) =<<
                                                                                                                                                                                                                                                                                                 (xfv19 []))) t579
                                                                                                                                                                                                                                                                                   else
                                                                                                                                                                                                                                                                                     end)) t588
                                                                                                                                                                                                                                                                       else
                                                                                                                                                                                                                                                                         end)) t597
                                                                                                                                                                                                                                                           else
                                                                                                                                                                                                                                                             end)) t606
                                                                                                                                                                                                                                               else
                                                                                                                                                                                                                                                 end)) =<<
                                                                                                                                                                                                                                       (xfv19 [])
                                                                                                                                                                                                                                   else
                                                                                                                                                                                                                                     end)) t624
                                                                                                                                                                                                                       else
                                                                                                                                                                                                                         end)) t633
                                                                                                                                                                                                           else
                                                                                                                                                                                                             end)) =<<
                                                                                                                                                                                                   (xfv19 [])
                                                                                                                                                                                               else
                                                                                                                                                                                                 end) (\ t643 ->
                                                                                                                                                                                                         return t642))) =<<
                                                                                                                                                                                    (xdests [])])) t664
                                                                                                                                                             else
                                                                                                                                                               end)) t673
                                                                                                                                                 else
                                                                                                                                                   end)) t682
                                                                                                                                     else
                                                                                                                                       end)) =<<
                                                                                                                             (xcols [])
                                                                                                                         else
                                                                                                                           end) (\ t692 ->
                                                                                                                                   return t691))) =<<
                                                                                                              (xtable [])))
                                                                                                else
                                                                                                  xL41 >: (xtable [])) (\ t704 ->
                                                                                                                          return t703))) =<<
                                                                                     ((paraG (\ xL t257 t259 ->
                                                                                                if xL == (LConst "name") then
                                                                                                  (LConst "Table") >: (unionsG [(LConst "name") >: (return t257),
                                                                                                                                (paraG (\ xL t243 t245 ->
                                                                                                                                          if xL == (LConst "Class") then
                                                                                                                                            (paraG (\ xL t234 t236 ->
                                                                                                                                                      if xL == (LConst "attrs") then
                                                                                                                                                        (paraG (\ xL t225 ->
                                                                                                                                                                  (\ xfv46 t227 ->
                                                                                                                                                                     if xL == (LConst "Attribute") then
                                                                                                                                                                       (paraG (\ xL t216 t218 ->
                                                                                                                                                                                 if xL == (LConst "name") then
                                                                                                                                                                                   (paraG (\ xL t207 t209 ->
                                                                                                                                                                                             if xL == (LConst "type") then
                                                                                                                                                                                               (LConst "cols") >: (LConst "Column") >: (unionsG [(LConst "name") >: (return t216),
                                                                                                                                                                                                                                                 (LConst "type") >: (return t207)])
                                                                                                                                                                                             else
                                                                                                                                                                                               end)) =<<
                                                                                                                                                                                     (xfv46 [])
                                                                                                                                                                                 else
                                                                                                                                                                                   end)) =<<
                                                                                                                                                                         (xfv46 [])
                                                                                                                                                                     else
                                                                                                                                                                       end) (\ t226 ->
                                                                                                                                                                               return t225))) t234
                                                                                                                                                      else
                                                                                                                                                        end)) t243
                                                                                                                                          else
                                                                                                                                            end)) =<<
                                                                                                                                  (unionsG [(LConst "Class") >: (xclass []),
                                                                                                                                            xdests []])])
                                                                                                else
                                                                                                  end)) =<<
                                                                                        (xclass t706))) (\ t185 ->
                                                                                                           ((\ [xt186_1, xt186_2, xt186_3, xt186_4, xt186_5, xt186_6, xt186_7, xt186_8, xt186_9] ->
                                                                                                               return xt186_1)) =<<
                                                                                                             ((gparaG 9 (\ xL146 t181 ->
                                                                                                                           (\ xdest ->
                                                                                                                              (\ [xt183_1, xt183_2, xt183_3, xt183_4, xt183_5, xt183_6, xt183_7, xt183_8, xt183_9] ->
                                                                                                                                 if xL146 == (LConst "Association") then
                                                                                                                                   sequence
                                                                                                                                     [end,
                                                                                                                                      end,
                                                                                                                                      end,
                                                                                                                                      end,
                                                                                                                                      end,
                                                                                                                                      return xt183_5,
                                                                                                                                      end,
                                                                                                                                      end,
                                                                                                                                      return xt183_8]
                                                                                                                                 else
                                                                                                                                   if xL146 == (LConst "Class") then
                                                                                                                                     sequence
                                                                                                                                       [end,
                                                                                                                                        end,
                                                                                                                                        end,
                                                                                                                                        unionsG [return xt183_2,
                                                                                                                                                 (LConst "Class") >: (xdest [])],
                                                                                                                                        end,
                                                                                                                                        end,
                                                                                                                                        unionsG [return xt183_3,
                                                                                                                                                 (LConst "Class") >: (xdest [])],
                                                                                                                                        end,
                                                                                                                                        end]
                                                                                                                                   else
                                                                                                                                     if xL146 == (LConst "dest") then
                                                                                                                                       sequence
                                                                                                                                         [end,
                                                                                                                                          end,
                                                                                                                                          end,
                                                                                                                                          end,
                                                                                                                                          return xt183_4,
                                                                                                                                          end,
                                                                                                                                          end,
                                                                                                                                          return xt183_7,
                                                                                                                                          end]
                                                                                                                                     else
                                                                                                                                       if xL146 == (LConst "src_of") then
                                                                                                                                         sequence
                                                                                                                                           [return xt183_6,
                                                                                                                                            return xt183_9,
                                                                                                                                            return xt183_9,
                                                                                                                                            end,
                                                                                                                                            end,
                                                                                                                                            end,
                                                                                                                                            end,
                                                                                                                                            end,
                                                                                                                                            end]
                                                                                                                                       else
                                                                                                                                         sequence
                                                                                                                                           [end,
                                                                                                                                            end,
                                                                                                                                            end,
                                                                                                                                            end,
                                                                                                                                            end,
                                                                                                                                            end,
                                                                                                                                            end,
                                                                                                                                            end,
                                                                                                                                            end])) (\ t182 ->
                                                                                                                                                      return t181))) =<<
                                                                                                                (xclass t185)))) []
                                                                             else
                                                                               end)) t721
                                                                 else
                                                                   end)) t730
                                                     else
                                                       end)) =<<
                                             (xclass [])
                                         else
                                           end) (\ t795 -> return t794))) =<<
                              (((\ [xt791_1, xt791_2, xt791_3] -> return xt791_1)) =<<
                                 ((gparaG 3 (\ xL70 t786 ->
                                               (\ xasc ->
                                                  (\ [xt788_1, xt788_2, xt788_3] ->
                                                     if xL70 == (LConst "Association") then
                                                       sequence [return xt788_3, end, end]
                                                     else
                                                       if xL70 == (LConst "dest") then
                                                         sequence
                                                           [end,
                                                            end,
                                                            unionsG [return xt788_2, xasc []]]
                                                       else
                                                         if xL70 == (LConst "src") then
                                                           sequence
                                                             [end,
                                                              end,
                                                              unionsG [return xt788_2, xasc []]]
                                                         else
                                                           sequence [end, end, end])) (\ t787 ->
                                                                                         return t786))) =<<
                                    (xdb t797))))

query2 xdb = 
    (\ xtables t946 ->
       (paraG (\ xL10 t943 ->
                 (\ xfv6 t945 ->
                    if (xL10 == (LConst "Table")) && True then
                      xL10 >: ((paraG (\ xL12 t933 ->
                                         (\ xfv7 t935 ->
                                            if (xL12 == (LConst "fkeys")) && True then
                                              xL12 >: ((paraG (\ xL14 t923 ->
                                                                 (\ xfv8 t925 ->
                                                                    if (xL14 == (LConst "Fkey")) && True then
                                                                      xL14 >: ((paraG (\ xL16 t913 ->
                                                                                         (\ xref t915 ->
                                                                                            if (xL16 == (LConst "ref")) && True then
                                                                                              (\b t f -> b >>= (\x -> if x then t else f))
                                                                                              (isEmptyG =<< ((paraG (\ xL t848 t850 ->
                                                                                                                       if xL == (LConst "Table") then
                                                                                                                         (paraG (\ xL t839 t841 ->
                                                                                                                                   if xL == (LConst "String") then
                                                                                                                                     (paraG (\ xrname t830 t832 ->
                                                                                                                                               (paraG (\ xL t823 t825 ->
                                                                                                                                                         if xL == (LConst "name") then
                                                                                                                                                           (paraG (\ xL t814 t816 ->
                                                                                                                                                                     if xL == (LConst "String") then
                                                                                                                                                                       (paraG (\ xtname t805 t807 ->
                                                                                                                                                                                 if xtname == xrname then
                                                                                                                                                                                   (LConst "ref") >: end
                                                                                                                                                                                 else
                                                                                                                                                                                   end)) t814
                                                                                                                                                                     else
                                                                                                                                                                       end)) t823
                                                                                                                                                         else
                                                                                                                                                           end)) t848)) t839
                                                                                                                                   else
                                                                                                                                     end)) =<<
                                                                                                                           (xref =<<
                                                                                                                              (return []))
                                                                                                                       else
                                                                                                                         end)) =<<
                                                                                                               (xtables =<<
                                                                                                                  (return []))))
                                                                                              (xL16 >: (xref =<<
                                                                                                          (return [])))
                                                                                              (xL16 >: ((paraG (\ xL t901 ->
                                                                                                                  (\ xtable t903 ->
                                                                                                                     if xL == (LConst "Table") then
                                                                                                                       (paraG (\ xL t892 t894 ->
                                                                                                                                 if xL == (LConst "String") then
                                                                                                                                   (paraG (\ xrname t883 t885 ->
                                                                                                                                             (paraG (\ xL t876 t878 ->
                                                                                                                                                       if xL == (LConst "name") then
                                                                                                                                                         (paraG (\ xL t867 t869 ->
                                                                                                                                                                   if xL == (LConst "String") then
                                                                                                                                                                     (paraG (\ xtname t858 t860 ->
                                                                                                                                                                               if xtname == xrname then
                                                                                                                                                                                 (LConst "Table") >: (xtable =<<
                                                                                                                                                                                                        (return []))
                                                                                                                                                                               else
                                                                                                                                                                                 end)) t867
                                                                                                                                                                   else
                                                                                                                                                                     end)) t876
                                                                                                                                                       else
                                                                                                                                                         end)) =<<
                                                                                                                                               (xtable =<<
                                                                                                                                                  (return [])))) t892
                                                                                                                                 else
                                                                                                                                   end)) =<<
                                                                                                                         (xref =<<
                                                                                                                            (return []))
                                                                                                                     else
                                                                                                                       end) (\ t902 ->
                                                                                                                               return t901))) =<<
                                                                                                          (xtables =<<
                                                                                                             (return []))))
                                                                                            else
                                                                                              xL16 >: (xref =<<
                                                                                                         (return []))) (\ t914 ->
                                                                                                                          return t913))) =<<
                                                                                 (xfv8 =<<
                                                                                    (return [])))
                                                                    else
                                                                      xL14 >: (xfv8 =<<
                                                                                 (return []))) (\ t924 ->
                                                                                                  return t923))) =<<
                                                         (xfv7 =<< (return [])))
                                            else
                                              xL12 >: (xfv7 =<< (return []))) (\ t934 ->
                                                                                 return t933))) =<<
                                 (xfv6 =<< (return [])))
                    else
                      xL10 >: (xfv6 =<< (return []))) (\ t944 -> return t943))) =<<
         (xtables t946)) (\ t797 ->
                            (paraG (\ xL t794 ->
                                      (\ xclass t796 ->
                                         if xL == (LConst "Class") then
                                           (paraG (\ xL t730 t732 ->
                                                     if xL == (LConst "is_persistent") then
                                                       (paraG (\ xL t721 t723 ->
                                                                 if xL == (LConst "Boolean") then
                                                                   (paraG (\ xL t712 t714 ->
                                                                             if xL == (LBool True) then
                                                                               ((\ xdests t706 ->
                                                                                   (paraG (\ xL41 t703 ->
                                                                                             (\ xtable t705 ->
                                                                                                if (xL41 == (LConst "Table")) && True then
                                                                                                  (\b t f -> b >>= (\x -> if x then t else f))
                                                                                                  (isEmptyG =<< ((paraG (\ xL t472 t474 ->
                                                                                                                           if xL == (LConst "cols") then
                                                                                                                             (paraG (\ xL t463 t465 ->
                                                                                                                                       if xL == (LConst "Column") then
                                                                                                                                         (paraG (\ xL t454 t456 ->
                                                                                                                                                   if xL == (LConst "name") then
                                                                                                                                                     (paraG (\ xL t445 t447 ->
                                                                                                                                                               if xL == (LConst "String") then
                                                                                                                                                                 (paraG (\ xcname t436 t438 ->
                                                                                                                                                                           (LConst "Table") >: end)) t445
                                                                                                                                                               else
                                                                                                                                                                 end)) t454
                                                                                                                                                   else
                                                                                                                                                     end)) t463
                                                                                                                                       else
                                                                                                                                         end)) t472
                                                                                                                           else
                                                                                                                             end)) =<<
                                                                                                                   (xtable =<<
                                                                                                                      (return []))))
                                                                                                  (xL41 >: (xtable =<<
                                                                                                              (return [])))
                                                                                                  (xL41 >: ((paraG (\ xL t691 ->
                                                                                                                      (\ xcols t693 ->
                                                                                                                         if xL == (LConst "cols") then
                                                                                                                           (paraG (\ xL t682 t684 ->
                                                                                                                                     if xL == (LConst "Column") then
                                                                                                                                       (paraG (\ xL t673 t675 ->
                                                                                                                                                 if xL == (LConst "name") then
                                                                                                                                                   (paraG (\ xL t664 t666 ->
                                                                                                                                                             if xL == (LConst "String") then
                                                                                                                                                               (paraG (\ xcname t655 t657 ->
                                                                                                                                                                         unionsG [xtable =<<
                                                                                                                                                                                    (return []),
                                                                                                                                                                                  (paraG (\ xL t545 t547 ->
                                                                                                                                                                                            if xL == (LConst "attrs") then
                                                                                                                                                                                              (paraG (\ xL t536 ->
                                                                                                                                                                                                        (\ xfv29 t538 ->
                                                                                                                                                                                                           if xL == (LConst "Attribute") then
                                                                                                                                                                                                             (paraG (\ xL t527 t529 ->
                                                                                                                                                                                                                       if xL == (LConst "is_primary") then
                                                                                                                                                                                                                         (paraG (\ xL t518 t520 ->
                                                                                                                                                                                                                                   if xL == (LConst "Boolean") then
                                                                                                                                                                                                                                     (paraG (\ xL t509 t511 ->
                                                                                                                                                                                                                                               if xL == (LBool True) then
                                                                                                                                                                                                                                                 (paraG (\ xL t500 t502 ->
                                                                                                                                                                                                                                                           if xL == (LConst "name") then
                                                                                                                                                                                                                                                             (paraG (\ xL t491 t493 ->
                                                                                                                                                                                                                                                                       if xL == (LConst "String") then
                                                                                                                                                                                                                                                                         (paraG (\ xpname t482 t484 ->
                                                                                                                                                                                                                                                                                   if xcname == xpname then
                                                                                                                                                                                                                                                                                     (LConst "pkey") >: (xcols =<<
                                                                                                                                                                                                                                                                                                           (return []))
                                                                                                                                                                                                                                                                                   else
                                                                                                                                                                                                                                                                                     end)) t491
                                                                                                                                                                                                                                                                       else
                                                                                                                                                                                                                                                                         end)) t500
                                                                                                                                                                                                                                                           else
                                                                                                                                                                                                                                                             end)) =<<
                                                                                                                                                                                                                                                   (xfv29 =<<
                                                                                                                                                                                                                                                      (return []))
                                                                                                                                                                                                                                               else
                                                                                                                                                                                                                                                 end)) t518
                                                                                                                                                                                                                                   else
                                                                                                                                                                                                                                     end)) t527
                                                                                                                                                                                                                       else
                                                                                                                                                                                                                         end)) =<<
                                                                                                                                                                                                               (xfv29 =<<
                                                                                                                                                                                                                  (return []))
                                                                                                                                                                                                           else
                                                                                                                                                                                                             end) (\ t537 ->
                                                                                                                                                                                                                     return t536))) t545
                                                                                                                                                                                            else
                                                                                                                                                                                              end)) =<<
                                                                                                                                                                                    (xclass =<<
                                                                                                                                                                                       (return [])),
                                                                                                                                                                                  (paraG (\ xL t642 ->
                                                                                                                                                                                            (\ xfv19 t644 ->
                                                                                                                                                                                               if xL == (LConst "Class") then
                                                                                                                                                                                                 (paraG (\ xL t633 t635 ->
                                                                                                                                                                                                           if xL == (LConst "is_persistent") then
                                                                                                                                                                                                             (paraG (\ xL t624 t626 ->
                                                                                                                                                                                                                       if xL == (LConst "Boolean") then
                                                                                                                                                                                                                         (paraG (\ xL t615 t617 ->
                                                                                                                                                                                                                                   if xL == (LBool True) then
                                                                                                                                                                                                                                     (paraG (\ xL t606 t608 ->
                                                                                                                                                                                                                                               if xL == (LConst "attrs") then
                                                                                                                                                                                                                                                 (paraG (\ xL t597 t599 ->
                                                                                                                                                                                                                                                           if xL == (LConst "Attribute") then
                                                                                                                                                                                                                                                             (paraG (\ xL t588 t590 ->
                                                                                                                                                                                                                                                                       if xL == (LConst "name") then
                                                                                                                                                                                                                                                                         (paraG (\ xL t579 t581 ->
                                                                                                                                                                                                                                                                                   if xL == (LConst "String") then
                                                                                                                                                                                                                                                                                     (paraG (\ xaname t570 t572 ->
                                                                                                                                                                                                                                                                                               (paraG (\ xL t563 t565 ->
                                                                                                                                                                                                                                                                                                         if xL == (LConst "name") then
                                                                                                                                                                                                                                                                                                           if xcname == xaname then
                                                                                                                                                                                                                                                                                                             (LConst "fkeys") >: (LConst "Fkey") >: (unionsG [(LConst "cols") >: (xcols =<<
                                                                                                                                                                                                                                                                                                                                                                                    (return [])),
                                                                                                                                                                                                                                                                                                                                                              (LConst "ref") >: (return t563)])
                                                                                                                                                                                                                                                                                                           else
                                                                                                                                                                                                                                                                                                             end
                                                                                                                                                                                                                                                                                                         else
                                                                                                                                                                                                                                                                                                           end)) =<<
                                                                                                                                                                                                                                                                                                 (xfv19 =<<
                                                                                                                                                                                                                                                                                                    (return [])))) t579
                                                                                                                                                                                                                                                                                   else
                                                                                                                                                                                                                                                                                     end)) t588
                                                                                                                                                                                                                                                                       else
                                                                                                                                                                                                                                                                         end)) t597
                                                                                                                                                                                                                                                           else
                                                                                                                                                                                                                                                             end)) t606
                                                                                                                                                                                                                                               else
                                                                                                                                                                                                                                                 end)) =<<
                                                                                                                                                                                                                                       (xfv19 =<<
                                                                                                                                                                                                                                          (return []))
                                                                                                                                                                                                                                   else
                                                                                                                                                                                                                                     end)) t624
                                                                                                                                                                                                                       else
                                                                                                                                                                                                                         end)) t633
                                                                                                                                                                                                           else
                                                                                                                                                                                                             end)) =<<
                                                                                                                                                                                                   (xfv19 =<<
                                                                                                                                                                                                      (return []))
                                                                                                                                                                                               else
                                                                                                                                                                                                 end) (\ t643 ->
                                                                                                                                                                                                         return t642))) =<<
                                                                                                                                                                                    (xdests =<<
                                                                                                                                                                                       (return []))])) t664
                                                                                                                                                             else
                                                                                                                                                               end)) t673
                                                                                                                                                 else
                                                                                                                                                   end)) t682
                                                                                                                                     else
                                                                                                                                       end)) =<<
                                                                                                                             (xcols =<<
                                                                                                                                (return []))
                                                                                                                         else
                                                                                                                           end) (\ t692 ->
                                                                                                                                   return t691))) =<<
                                                                                                              (xtable =<<
                                                                                                                 (return []))))
                                                                                                else
                                                                                                  xL41 >: (xtable =<<
                                                                                                             (return []))) (\ t704 ->
                                                                                                                              return t703))) =<<
                                                                                     ((paraG (\ xL t257 t259 ->
                                                                                                if xL == (LConst "name") then
                                                                                                  (LConst "Table") >: (unionsG [(LConst "name") >: (return t257),
                                                                                                                                (paraG (\ xL t243 t245 ->
                                                                                                                                          if xL == (LConst "Class") then
                                                                                                                                            (paraG (\ xL t234 t236 ->
                                                                                                                                                      if xL == (LConst "attrs") then
                                                                                                                                                        (paraG (\ xL t225 ->
                                                                                                                                                                  (\ xfv46 t227 ->
                                                                                                                                                                     if xL == (LConst "Attribute") then
                                                                                                                                                                       (paraG (\ xL t216 t218 ->
                                                                                                                                                                                 if xL == (LConst "name") then
                                                                                                                                                                                   (paraG (\ xL t207 t209 ->
                                                                                                                                                                                             if xL == (LConst "type") then
                                                                                                                                                                                               (LConst "cols") >: (LConst "Column") >: (unionsG [(LConst "name") >: (return t216),
                                                                                                                                                                                                                                                 (LConst "type") >: (return t207)])
                                                                                                                                                                                             else
                                                                                                                                                                                               end)) =<<
                                                                                                                                                                                     (xfv46 =<<
                                                                                                                                                                                        (return []))
                                                                                                                                                                                 else
                                                                                                                                                                                   end)) =<<
                                                                                                                                                                         (xfv46 =<<
                                                                                                                                                                            (return []))
                                                                                                                                                                     else
                                                                                                                                                                       end) (\ t226 ->
                                                                                                                                                                               return t225))) t234
                                                                                                                                                      else
                                                                                                                                                        end)) t243
                                                                                                                                          else
                                                                                                                                            end)) =<<
                                                                                                                                  (unionsG [(LConst "Class") >: (xclass =<<
                                                                                                                                                                   (return [])),
                                                                                                                                            xdests =<<
                                                                                                                                              (return [])])])
                                                                                                else
                                                                                                  end)) =<<
                                                                                        (xclass t706))) (\ t185 ->
                                                                                                           (return . (!! 0)) =<<
                                                                                                             ((gparaG 9 (\ xL146 t181 ->
                                                                                                                           (\ xdest t183 ->
                                                                                                                              if xL146 == (LConst "Association") then
                                                                                                                                sequence
                                                                                                                                  [end,
                                                                                                                                   end,
                                                                                                                                   end,
                                                                                                                                   end,
                                                                                                                                   end,
                                                                                                                                   return (t183 !! 4),
                                                                                                                                   end,
                                                                                                                                   end,
                                                                                                                                   return (t183 !! 7)]
                                                                                                                              else
                                                                                                                                if xL146 == (LConst "Class") then
                                                                                                                                  sequence
                                                                                                                                    [end,
                                                                                                                                     end,
                                                                                                                                     end,
                                                                                                                                     unionsG [return (t183 !! 1),
                                                                                                                                              (LConst "Class") >: (xdest =<<
                                                                                                                                                                     (return []))],
                                                                                                                                     end,
                                                                                                                                     end,
                                                                                                                                     unionsG [return (t183 !! 2),
                                                                                                                                              (LConst "Class") >: (xdest =<<
                                                                                                                                                                     (return []))],
                                                                                                                                     end,
                                                                                                                                     end]
                                                                                                                                else
                                                                                                                                  if xL146 == (LConst "dest") then
                                                                                                                                    sequence
                                                                                                                                      [end,
                                                                                                                                       end,
                                                                                                                                       end,
                                                                                                                                       end,
                                                                                                                                       return (t183 !! 3),
                                                                                                                                       end,
                                                                                                                                       end,
                                                                                                                                       return (t183 !! 6),
                                                                                                                                       end]
                                                                                                                                  else
                                                                                                                                    if xL146 == (LConst "src_of") then
                                                                                                                                      sequence
                                                                                                                                        [return (t183 !! 5),
                                                                                                                                         return (t183 !! 8),
                                                                                                                                         return (t183 !! 8),
                                                                                                                                         end,
                                                                                                                                         end,
                                                                                                                                         end,
                                                                                                                                         end,
                                                                                                                                         end,
                                                                                                                                         end]
                                                                                                                                    else
                                                                                                                                      sequence
                                                                                                                                        [end,
                                                                                                                                         end,
                                                                                                                                         end,
                                                                                                                                         end,
                                                                                                                                         end,
                                                                                                                                         end,
                                                                                                                                         end,
                                                                                                                                         end,
                                                                                                                                         end]) (\ t182 ->
                                                                                                                                                  return t181))) =<<
                                                                                                                (xclass t185)))) =<<
                                                                                 (return [])
                                                                             else
                                                                               end)) t721
                                                                 else
                                                                   end)) t730
                                                     else
                                                       end)) =<<
                                             (xclass =<< (return []))
                                         else
                                           end) (\ t795 -> return t794))) =<<
                              ((return . (!! 0)) =<<
                                 ((gparaG 3 (\ xL70 t786 ->
                                               (\ xasc t788 ->
                                                  if xL70 == (LConst "Association") then
                                                    sequence [return (t788 !! 2), end, end]
                                                  else
                                                    if xL70 == (LConst "dest") then
                                                      sequence
                                                        [end,
                                                         end,
                                                         unionsG [return (t788 !! 1),
                                                                  xasc =<< (return [])]]
                                                    else
                                                      if xL70 == (LConst "src") then
                                                        sequence
                                                          [end,
                                                           end,
                                                           unionsG [return (t788 !! 1),
                                                                    xasc =<< (return [])]]
                                                      else
                                                        sequence [end, end, end]) (\ t787 ->
                                                                                     return t786))) =<<
                                    (xdb t797))))

    