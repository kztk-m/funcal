{-# LANGUAGE NoMonomorphismRestriction #-}
module DB.Class6 where 

import Language.FUnCAL

import Data.List
import Control.Monad 
import Util

db :: a -> LazyG Memo Label
db = 
    (\ t237 ->
       (nthM 21) (gfixG 22 (\ t236 ->
                              return
                                [unionsG [(LConst "name") >: (LConst "String") >: (LString "address") >: end,
                                          (LConst "src") >: (LConst "Class") >: ((nthM 8) t236),
                                          (LConst "dest") >: (LConst "Class") >: ((nthM 9) t236)],
                                 unionsG [(LConst "name") >: (LConst "String") >: (LString "phone") >: end,
                                          (LConst "src") >: (LConst "Class") >: ((nthM 9) t236),
                                          (LConst "dest") >: (LConst "Class") >: ((nthM 10) t236)],
                                 unionsG [(LConst "name") >: (LConst "String") >: (LString "name") >: end,
                                          (LConst "is_primary") >: ((nthM 13) t236),
                                          (LConst "type") >: ((nthM 11) t236)],
                                 unionsG [(LConst "name") >: (LConst "String") >: (LString "addr") >: end,
                                          (LConst "is_primary") >: ((nthM 14) t236),
                                          (LConst "type") >: ((nthM 11) t236)],
                                 unionsG [(LConst "name") >: (LConst "String") >: (LString "number") >: end,
                                          (LConst "is_primary") >: ((nthM 15) t236),
                                          (LConst "type") >: ((nthM 12) t236)],
                                 (LConst "Attribute") >: ((nthM 2) t236),
                                 (LConst "Attribute") >: ((nthM 3) t236),
                                 (LConst "Attribute") >: ((nthM 4) t236),
                                 unionsG [(LConst "name") >: (LConst "String") >: (LString "Person") >: end,
                                          (LConst "is_persistent") >: ((nthM 16) t236),
                                          (LConst "attrs") >: ((nthM 5) t236),
                                          (LConst "src_of") >: (LConst "Association") >: ((nthM 0) t236)],
                                 unionsG [(LConst "name") >: (LConst "String") >: (LString "Address") >: end,
                                          (LConst "is_persistent") >: ((nthM 17) t236),
                                          (LConst "attrs") >: ((nthM 6) t236),
                                          (LConst "src_of") >: (LConst "Association") >: ((nthM 1) t236)],
                                 unionsG [(LConst "name") >: (LConst "String") >: (LString "Phone") >: end,
                                          (LConst "is_persistent") >: ((nthM 18) t236),
                                          (LConst "attrs") >: ((nthM 7) t236)],
                                 (LConst "PrimitiveDataType") >: ((nthM 19) t236),
                                 (LConst "PrimitiveDataType") >: ((nthM 20) t236),
                                 (LConst "Boolean") >: (LBool True) >: end,
                                 (LConst "Boolean") >: (LBool True) >: end,
                                 (LConst "Boolean") >: (LBool True) >: end,
                                 (LConst "Boolean") >: (LBool True) >: end,
                                 (LConst "Boolean") >: (LBool False) >: end,
                                 (LConst "Boolean") >: (LBool True) >: end,
                                 (LConst "name") >: (LConst "String") >: (LString "String") >: end,
                                 (LConst "name") >: (LConst "String") >: (LString "Integer") >: end,
                                 unionsG [(LConst "Association") >: ((nthM 0) t236),
                                          (LConst "Association") >: ((nthM 1) t236)]])))


query :: ([t] -> LazyG Memo Label) -> [t] -> LazyG Memo Label 
query xdb = 
    (\ xtables t946 ->
       paraG (\ xL10 t943 ->
                (\ xfv6 t945 ->
                   if xL10 == (LConst "Table") then
                     xL10 >: (paraG (\ xL12 t933 ->
                                       (\ xfv7 t935 ->
                                          if xL12 == (LConst "fkeys") then
                                            xL12 >: (paraG (\ xL14 t923 ->
                                                              (\ xfv8 t925 ->
                                                                 if xL14 == (LConst "Fkey") then
                                                                   xL14 >: (paraG (\ xL16 t913 ->
                                                                                     (\ xref t915 ->
                                                                                        if xL16 == (LConst "ref") then
                                                                                          ifM
                                                                                          (isEmptyG (paraG (\ xL t848 t850 ->
                                                                                                              if xL == (LConst "Table") then
                                                                                                                paraG (\ xL t839 t841 ->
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
                                                                                                                           end) (xref [])
                                                                                                              else
                                                                                                                end) (xtables [])))
                                                                                          (xL16 >: (xref []))
                                                                                          (xL16 >: (paraG (\ xL t901 ->
                                                                                                             (\ xtable t903 ->
                                                                                                                if xL == (LConst "Table") then
                                                                                                                  paraG (\ xL t892 t894 ->
                                                                                                                           if xL == (LConst "String") then
                                                                                                                             (paraG (\ xrname t883 t885 ->
                                                                                                                                       paraG (\ xL t876 t878 ->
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
                                                                                                                                                  end) (xtable []))) t892
                                                                                                                           else
                                                                                                                             end) (xref [])
                                                                                                                else
                                                                                                                  end) (\ t902 ->
                                                                                                                          t901)) (xtables [])))
                                                                                        else
                                                                                          xL16 >: (xref [])) (\ t914 ->
                                                                                                                t913)) (xfv8 []))
                                                                 else
                                                                   xL14 >: (xfv8 [])) (\ t924 ->
                                                                                         t923)) (xfv7 []))
                                          else
                                            xL12 >: (xfv7 [])) (\ t934 -> t933)) (xfv6 []))
                   else
                     xL10 >: (xfv6 [])) (\ t944 -> t943)) (xtables t946)) (\ t797 ->
                                                                             paraG (\ xL t794 ->
                                                                                      (\ xclass t796 ->
                                                                                         if xL == (LConst "Class") then
                                                                                           paraG (\ xL t730 t732 ->
                                                                                                    if xL == (LConst "is_persistent") then
                                                                                                      (paraG (\ xL t721 t723 ->
                                                                                                                if xL == (LConst "Boolean") then
                                                                                                                  (paraG (\ xL t712 t714 ->
                                                                                                                            if xL == (LBool True) then
                                                                                                                              ((\ xdests t706 ->
                                                                                                                                  paraG (\ xL41 t703 ->
                                                                                                                                           (\ xtable t705 ->
                                                                                                                                              if xL41 == (LConst "Table") then
                                                                                                                                                ifM
                                                                                                                                                (isEmptyG (paraG (\ xL t472 t474 ->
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
                                                                                                                                                                      end) (xtable [])))
                                                                                                                                                (xL41 >: (xtable []))
                                                                                                                                                (xL41 >: (paraG (\ xL t691 ->
                                                                                                                                                                   (\ xcols t693 ->
                                                                                                                                                                      if xL == (LConst "cols") then
                                                                                                                                                                        paraG (\ xL t682 t684 ->
                                                                                                                                                                                 if xL == (LConst "Column") then
                                                                                                                                                                                   (paraG (\ xL t673 t675 ->
                                                                                                                                                                                             if xL == (LConst "name") then
                                                                                                                                                                                               (paraG (\ xL t664 t666 ->
                                                                                                                                                                                                         if xL == (LConst "String") then
                                                                                                                                                                                                           (paraG (\ xcname t655 t657 ->
                                                                                                                                                                                                                     unionsG [xtable [],
                                                                                                                                                                                                                              paraG (\ xL t545 t547 ->
                                                                                                                                                                                                                                       if xL == (LConst "attrs") then
                                                                                                                                                                                                                                         (paraG (\ xL t536 ->
                                                                                                                                                                                                                                                   (\ xfv29 t538 ->
                                                                                                                                                                                                                                                      if xL == (LConst "Attribute") then
                                                                                                                                                                                                                                                        paraG (\ xL t527 t529 ->
                                                                                                                                                                                                                                                                 if xL == (LConst "is_primary") then
                                                                                                                                                                                                                                                                   (paraG (\ xL t518 t520 ->
                                                                                                                                                                                                                                                                             if xL == (LConst "Boolean") then
                                                                                                                                                                                                                                                                               (paraG (\ xL t509 t511 ->
                                                                                                                                                                                                                                                                                         if xL == (LBool True) then
                                                                                                                                                                                                                                                                                           paraG (\ xL t500 t502 ->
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
                                                                                                                                                                                                                                                                                                      end) (xfv29 [])
                                                                                                                                                                                                                                                                                         else
                                                                                                                                                                                                                                                                                           end)) t518
                                                                                                                                                                                                                                                                             else
                                                                                                                                                                                                                                                                               end)) t527
                                                                                                                                                                                                                                                                 else
                                                                                                                                                                                                                                                                   end) (xfv29 [])
                                                                                                                                                                                                                                                      else
                                                                                                                                                                                                                                                        end) (\ t537 ->
                                                                                                                                                                                                                                                                t536))) t545
                                                                                                                                                                                                                                       else
                                                                                                                                                                                                                                         end) (xclass []),
                                                                                                                                                                                                                              paraG (\ xL t642 ->
                                                                                                                                                                                                                                       (\ xfv19 t644 ->
                                                                                                                                                                                                                                          if xL == (LConst "Class") then
                                                                                                                                                                                                                                            paraG (\ xL t633 t635 ->
                                                                                                                                                                                                                                                     if xL == (LConst "is_persistent") then
                                                                                                                                                                                                                                                       (paraG (\ xL t624 t626 ->
                                                                                                                                                                                                                                                                 if xL == (LConst "Boolean") then
                                                                                                                                                                                                                                                                   (paraG (\ xL t615 t617 ->
                                                                                                                                                                                                                                                                             if xL == (LBool True) then
                                                                                                                                                                                                                                                                               paraG (\ xL t606 t608 ->
                                                                                                                                                                                                                                                                                        if xL == (LConst "attrs") then
                                                                                                                                                                                                                                                                                          (paraG (\ xL t597 t599 ->
                                                                                                                                                                                                                                                                                                    if xL == (LConst "Attribute") then
                                                                                                                                                                                                                                                                                                      (paraG (\ xL t588 t590 ->
                                                                                                                                                                                                                                                                                                                if xL == (LConst "name") then
                                                                                                                                                                                                                                                                                                                  (paraG (\ xL t579 t581 ->
                                                                                                                                                                                                                                                                                                                            if xL == (LConst "String") then
                                                                                                                                                                                                                                                                                                                              (paraG (\ xaname t570 t572 ->
                                                                                                                                                                                                                                                                                                                                        paraG (\ xL t563 t565 ->
                                                                                                                                                                                                                                                                                                                                                 if xL == (LConst "name") then
                                                                                                                                                                                                                                                                                                                                                   if xcname == xaname then
                                                                                                                                                                                                                                                                                                                                                     (LConst "fkeys") >: (LConst "Fkey") >: (unionsG [(LConst "cols") >: (xcols []),
                                                                                                                                                                                                                                                                                                                                                                                                      (LConst "ref") >: t563])
                                                                                                                                                                                                                                                                                                                                                   else
                                                                                                                                                                                                                                                                                                                                                     end
                                                                                                                                                                                                                                                                                                                                                 else
                                                                                                                                                                                                                                                                                                                                                   end) (xfv19 []))) t579
                                                                                                                                                                                                                                                                                                                            else
                                                                                                                                                                                                                                                                                                                              end)) t588
                                                                                                                                                                                                                                                                                                                else
                                                                                                                                                                                                                                                                                                                  end)) t597
                                                                                                                                                                                                                                                                                                    else
                                                                                                                                                                                                                                                                                                      end)) t606
                                                                                                                                                                                                                                                                                        else
                                                                                                                                                                                                                                                                                          end) (xfv19 [])
                                                                                                                                                                                                                                                                             else
                                                                                                                                                                                                                                                                               end)) t624
                                                                                                                                                                                                                                                                 else
                                                                                                                                                                                                                                                                   end)) t633
                                                                                                                                                                                                                                                     else
                                                                                                                                                                                                                                                       end) (xfv19 [])
                                                                                                                                                                                                                                          else
                                                                                                                                                                                                                                            end) (\ t643 ->
                                                                                                                                                                                                                                                    t642)) (xdests [])])) t664
                                                                                                                                                                                                         else
                                                                                                                                                                                                           end)) t673
                                                                                                                                                                                             else
                                                                                                                                                                                               end)) t682
                                                                                                                                                                                 else
                                                                                                                                                                                   end) (xcols [])
                                                                                                                                                                      else
                                                                                                                                                                        end) (\ t692 ->
                                                                                                                                                                                t691)) (xtable [])))
                                                                                                                                              else
                                                                                                                                                xL41 >: (xtable [])) (\ t704 ->
                                                                                                                                                                        t703)) (paraG (\ xL t257 t259 ->
                                                                                                                                                                                         if xL == (LConst "name") then
                                                                                                                                                                                           (LConst "Table") >: (unionsG [(LConst "name") >: t257,
                                                                                                                                                                                                                         paraG (\ xL t243 t245 ->
                                                                                                                                                                                                                                  if xL == (LConst "Class") then
                                                                                                                                                                                                                                    (paraG (\ xL t234 t236 ->
                                                                                                                                                                                                                                              if xL == (LConst "attrs") then
                                                                                                                                                                                                                                                (paraG (\ xL t225 ->
                                                                                                                                                                                                                                                          (\ xfv46 t227 ->
                                                                                                                                                                                                                                                             if xL == (LConst "Attribute") then
                                                                                                                                                                                                                                                               paraG (\ xL t216 t218 ->
                                                                                                                                                                                                                                                                        if xL == (LConst "name") then
                                                                                                                                                                                                                                                                          paraG (\ xL t207 t209 ->
                                                                                                                                                                                                                                                                                   if xL == (LConst "type") then
                                                                                                                                                                                                                                                                                     (LConst "cols") >: (LConst "Column") >: (unionsG [(LConst "name") >: t216,
                                                                                                                                                                                                                                                                                                                                       (LConst "type") >: t207])
                                                                                                                                                                                                                                                                                   else
                                                                                                                                                                                                                                                                                     end) (xfv46 [])
                                                                                                                                                                                                                                                                        else
                                                                                                                                                                                                                                                                          end) (xfv46 [])
                                                                                                                                                                                                                                                             else
                                                                                                                                                                                                                                                               end) (\ t226 ->
                                                                                                                                                                                                                                                                       t225))) t234
                                                                                                                                                                                                                                              else
                                                                                                                                                                                                                                                end)) t243
                                                                                                                                                                                                                                  else
                                                                                                                                                                                                                                    end) (unionsG [(LConst "Class") >: (xclass []),
                                                                                                                                                                                                                                                   xdests []])])
                                                                                                                                                                                         else
                                                                                                                                                                                           end) (xclass t706))) (\ t185 ->
                                                                                                                                                                                                                   (nthM 0) (gparaG 9 (\ xL146 t181 ->
                                                                                                                                                                                                                                         (\ xdest t183 ->
                                                                                                                                                                                                                                            if xL146 == (LConst "Association") then
                                                                                                                                                                                                                                              return
                                                                                                                                                                                                                                                [end,
                                                                                                                                                                                                                                                 end,
                                                                                                                                                                                                                                                 end,
                                                                                                                                                                                                                                                 end,
                                                                                                                                                                                                                                                 end,
                                                                                                                                                                                                                                                 (nthM 4) t183,
                                                                                                                                                                                                                                                 end,
                                                                                                                                                                                                                                                 end,
                                                                                                                                                                                                                                                 (nthM 7) t183]
                                                                                                                                                                                                                                            else
                                                                                                                                                                                                                                              if xL146 == (LConst "Class") then
                                                                                                                                                                                                                                                return
                                                                                                                                                                                                                                                  [end,
                                                                                                                                                                                                                                                   end,
                                                                                                                                                                                                                                                   end,
                                                                                                                                                                                                                                                   unionsG [(nthM 1) t183,
                                                                                                                                                                                                                                                            (LConst "Class") >: (xdest [])],
                                                                                                                                                                                                                                                   end,
                                                                                                                                                                                                                                                   end,
                                                                                                                                                                                                                                                   unionsG [(nthM 2) t183,
                                                                                                                                                                                                                                                            (LConst "Class") >: (xdest [])],
                                                                                                                                                                                                                                                   end,
                                                                                                                                                                                                                                                   end]
                                                                                                                                                                                                                                              else
                                                                                                                                                                                                                                                if xL146 == (LConst "dest") then
                                                                                                                                                                                                                                                  return
                                                                                                                                                                                                                                                    [end,
                                                                                                                                                                                                                                                     end,
                                                                                                                                                                                                                                                     end,
                                                                                                                                                                                                                                                     end,
                                                                                                                                                                                                                                                     (nthM 3) t183,
                                                                                                                                                                                                                                                     end,
                                                                                                                                                                                                                                                     end,
                                                                                                                                                                                                                                                     (nthM 6) t183,
                                                                                                                                                                                                                                                     end]
                                                                                                                                                                                                                                                else
                                                                                                                                                                                                                                                  if xL146 == (LConst "src_of") then
                                                                                                                                                                                                                                                    return
                                                                                                                                                                                                                                                      [(nthM 5) t183,
                                                                                                                                                                                                                                                       (nthM 8) t183,
                                                                                                                                                                                                                                                       (nthM 8) t183,
                                                                                                                                                                                                                                                       end,
                                                                                                                                                                                                                                                       end,
                                                                                                                                                                                                                                                       end,
                                                                                                                                                                                                                                                       end,
                                                                                                                                                                                                                                                       end,
                                                                                                                                                                                                                                                       end]
                                                                                                                                                                                                                                                  else
                                                                                                                                                                                                                                                    return
                                                                                                                                                                                                                                                      [end,
                                                                                                                                                                                                                                                       end,
                                                                                                                                                                                                                                                       end,
                                                                                                                                                                                                                                                       end,
                                                                                                                                                                                                                                                       end,
                                                                                                                                                                                                                                                       end,
                                                                                                                                                                                                                                                       end,
                                                                                                                                                                                                                                                       end,
                                                                                                                                                                                                                                                       end]) (\ t182 ->
                                                                                                                                                                                                                                                                t181)) (xclass t185)))) []
                                                                                                                            else
                                                                                                                              end)) t721
                                                                                                                else
                                                                                                                  end)) t730
                                                                                                    else
                                                                                                      end) (xclass [])
                                                                                         else
                                                                                           end) (\ t795 ->
                                                                                                   t794)) ((nthM 0) (gparaG 3 (\ xL70 t786 ->
                                                                                                                                 (\ xasc t788 ->
                                                                                                                                    if xL70 == (LConst "Association") then
                                                                                                                                      return
                                                                                                                                        [(nthM 2) t788,
                                                                                                                                         end,
                                                                                                                                         end]
                                                                                                                                    else
                                                                                                                                      if xL70 == (LConst "dest") then
                                                                                                                                        return
                                                                                                                                          [end,
                                                                                                                                           end,
                                                                                                                                           unionsG [(nthM 1) t788,
                                                                                                                                                    xasc []]]
                                                                                                                                      else
                                                                                                                                        if xL70 == (LConst "src") then
                                                                                                                                          return
                                                                                                                                            [end,
                                                                                                                                             end,
                                                                                                                                             unionsG [(nthM 1) t788,
                                                                                                                                                      xasc []]]
                                                                                                                                        else
                                                                                                                                          return
                                                                                                                                            [end,
                                                                                                                                             end,
                                                                                                                                             end]) (\ t787 ->
                                                                                                                                                      t786)) (xdb t797))))
